package marcel.test

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.effects.CommandPortRegistry
import marcel.policy.*
import marcel.runtime.*
import marcel.runtime.store.*
import marcel.server.*
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import scala.concurrent.duration.*

class DatabaseCopySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val uuid = "copied-app"
  private val pointerKey = s"$uuid/COPY"
  private val member = EntityName("member")
  private val memberDef =
    EntityDef[Json](name = member, fields = Map("name" -> FieldDef.Str(required = true)))

  private val oftenCopied = DatabaseCopySchedule(4L, 10.millis, 10.millis)
  private val neverCopied = DatabaseCopySchedule(firstCheck = 1.hour)

  private val freshPath: Resource[IO, Path] =
    Resource
      .make(IO.blocking(JFiles.createTempDirectory("database-copy-")))(directory =>
        IO.blocking(fs2.io.file.Path.fromNioPath(directory))
          .flatMap(fs2.io.file.Files[IO].deleteRecursively(_))
      )
      .map(_.resolve("app.db"))

  private def booted(path: Path, log: S3EventLog, schedule: DatabaseCopySchedule) =
    Runtime.create(
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        dbPath = path,
        entities = List(memberDef),
        ports = (),
        appId = Some(uuid),
        s3EventLog = Some(log),
        s3LeaseConfig = Some(S3EventLogConfig(copySchedule = schedule))
      )
    )

  private def added(name: String): EventDraft =
    EventDraft.EntityCreated(member, Map("name" -> Json.fromString(name)))

  private def neverShipped(like: Event): Event = like match
    case created: Event.EntityCreated =>
      val id = EventId("ffffffff-0000-7000-8000-000000000000")
      created.copy(eventEnvelope = created.envelope.copy(id = id))
    case other => fail(s"unexpected event $other")

  private def namesIn(runtime: Runtime[IO, Unit, Unit, Unit]): IO[Set[String]] =
    runtime.state.map(
      _.getOrElse(member, Map.empty).values.flatMap(_.get("name").flatMap(_.asString)).toSet
    )

  private def eventually[A](read: IO[Option[A]]): IO[A] =
    read.flatMap(_.fold(IO.sleep(10.millis) >> eventually(read))(IO.pure))

  /** An app of five members, `a` to `e`, whose copy holds them all. */
  private def copiedApp: IO[(S3EventLog, InMemoryS3Ops, DatabaseCopy)] =
    for
      (log, s3) <- InMemoryS3Ops.fresh
      copy <- freshPath.flatMap(booted(_, log, oftenCopied)).use { runtime =>
        List("a", "b", "c", "d", "e").traverse_(name => runtime.append(added(name))) *>
          eventually(log.databaseCopies(uuid).latest.map(_.flatMap(_.copy)))
      }
    yield (log, s3, copy)

  private def readsOf(s3: InMemoryS3Ops): IO[(S3EventLog, IO[List[String]])] =
    Ref.of[IO, List[String]](Nil).map { keys =>
      val recording = FaultyS3Ops(
        s3,
        {
          case FaultyS3Ops.Call.Get(key) => keys.update(key :: _).as(FaultyS3Ops.Fault.Pass)
          case FaultyS3Ops.Call.Put(_) => IO.pure(FaultyS3Ops.Fault.Pass)
        }
      )
      (S3EventLog.over(recording), keys.get)
    }

  private val firstNames = Set("a", "b", "c", "d", "e")

  test("a machine with an empty disk starts from the copy and reads only the end of the log"):
    for
      (log, s3, copy) <- copiedApp
      _ <- freshPath
        .flatMap(booted(_, log, neverCopied))
        .use(_.append(added("later")).void)
      (recorded, readKeys) <- readsOf(s3)
      (names, count) <- freshPath
        .flatMap(booted(_, recorded, neverCopied))
        .use(runtime =>
          (namesIn(runtime), runtime.append(added("last")) *> log.readContiguousTail(uuid))
            .mapN((names, tail) => (names, tail.size))
        )
      keys <- readKeys
      all <- freshPath.flatMap(booted(_, log, neverCopied)).use(namesIn)
    yield
      assertEquals(names, firstNames + "later")
      assertEquals(all, firstNames + "later" + "last")
      assertEquals(count, 7)
      val firstSeqs = keys.flatMap(S3EventLog.parseSegKey).map(_.firstSeq)
      assert(firstSeqs.nonEmpty && firstSeqs.forall(_ >= copy.anchor.seq), firstSeqs.toString)

  test("a copy with an altered part is not used"):
    for
      (log, s3, _) <- copiedApp
      parts <- s3.list(s"$uuid/copies/")
      _ <- parts.traverse_(s3.put(_, Array[Byte](1, 2, 3), Precondition.Always))
      names <- freshPath.flatMap(booted(_, log, neverCopied)).use(namesIn)
    yield assertEquals(names, firstNames)

  test("a copy of a log that was wiped is not used, and is replaced"):
    for
      (log, s3, stale) <- copiedApp
      pointer <- s3.stored(pointerKey)
      _ <- log.wipePrefix(uuid)
      _ <- s3.put(pointerKey, pointer.get._1, Precondition.Always)
      names <- freshPath.flatMap(booted(_, log, oftenCopied)).use { runtime =>
        List("v", "w", "x", "y", "z").traverse_(name => runtime.append(added(name))) *>
          eventually(
            log.databaseCopies(uuid).latest.map(_.flatMap(_.copy).filter(_.id != stale.id))
          ) *> namesIn(runtime)
      }
    yield assertEquals(names, Set("v", "w", "x", "y", "z"))

  test("a copy that this framework cannot read is not used, and is replaced"):
    for
      (log, s3, _) <- copiedApp
      _ <- s3.put(pointerKey, "{\"storeFormat\":99}".getBytes("UTF-8"), Precondition.Always)
      names <- freshPath
        .flatMap(booted(_, log, oftenCopied))
        .use(runtime =>
          eventually(log.databaseCopies(uuid).latest.map(_.flatMap(_.copy))) *> namesIn(runtime)
        )
    yield assertEquals(names, firstNames)

  test("a local file is followed from its tables, without the events S3 never confirmed"):
    freshPath.use { path =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(runtime =>
          List("a", "b").traverse_(name => runtime.append(added(name)))
        )
        stored <- EventStore.readAll(path)
        unconfirmed = neverShipped(stored.last)
        _ <- EventStore.appendTo(path)(List(unconfirmed))
        (recorded, readKeys) <- readsOf(s3)
        names <- booted(path, recorded, neverCopied).use(namesIn)
        keys <- readKeys
        after <- EventStore.readAll(path)
      yield
        assertEquals(names, Set("a", "b"))
        assertEquals(after.map(_.envelope.id), stored.map(_.envelope.id))
        assertEquals(keys.flatMap(S3EventLog.parseSegKey).map(_.firstSeq), List(2L))
    }

  test("a copy ends where the tables stand"):
    (freshPath, freshPath).tupled.use { (path, target) =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(_.append(added("a")).void)
        stored <- EventStore.readAll(path)
        ahead = neverShipped(stored.last)
        _ <- EventStore.appendTo(path)(List(ahead))
        anchor <- DatabaseFile.copy(path, target)
        copied <- EventStore.readAll(target)
        source <- EventStore.readAll(path)
      yield
        assertEquals(anchor, Some(LogAnchor(stored.size.toLong, stored.last.envelope.id)))
        assertEquals(copied, stored)
        assertEquals(source.size, stored.size + 1)
    }

  private def smallFile: Resource[IO, Path] =
    freshPath.evalTap(path => IO.blocking(JFiles.write(path, Array.fill[Byte](100)(7))))

  private val anchor = LogAnchor(1L, EventId("an-event"))

  test("a writer that is behind another one leaves its copy in place"):
    smallFile.use { file =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        copies = log.databaseCopies(uuid)
        newer <- copies.publish(file, anchor, writerEpoch = 2L, previous = None)
        refused <- copies.publish(file, anchor, writerEpoch = 1L, previous = None).attempt
        latest <- copies.latest
        restored <- freshPath.use(target =>
          copies.download(newer.copy.get, target) *> IO.blocking(JFiles.readAllBytes(target).toList)
        )
      yield
        assert(refused.isLeft)
        assertEquals(latest, Some(newer))
        assertEquals(restored, List.fill(100)(7.toByte))
    }

  test("publishing deletes earlier parts, but not those of a later epoch"):
    smallFile.use { file =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        copies = log.databaseCopies(uuid)
        later = s"$uuid/copies/3/uploading/part-000000.gz"
        _ <- s3.put(later, Array[Byte](1), Precondition.Always)
        first <- copies.publish(file, anchor, writerEpoch = 1L, previous = None)
        second <- copies.publish(file, anchor, writerEpoch = 2L, previous = Some(first))
        parts <- s3.list(s"$uuid/copies/")
      yield assertEquals(
        parts,
        List(s"$uuid/copies/2/${second.copy.get.id.name}/part-000000.gz", later)
      )
    }

  test("a file of several parts comes back whole"):
    val bytes = Array.tabulate(9 * 1024 * 1024 + 5)(index => (index * 31 >>> 7).toByte)
    (freshPath, freshPath).tupled.use { (source, target) =>
      for
        _ <- IO.blocking(JFiles.write(source, bytes))
        (log, _) <- InMemoryS3Ops.fresh
        copies = log.databaseCopies(uuid)
        published <- copies.publish(source, anchor, writerEpoch = 1L, previous = None)
        _ <- copies.download(published.copy.get, target)
        restored <- IO.blocking(JFiles.readAllBytes(target))
      yield
        assertEquals(published.copy.get.partDigests.size, 3)
        assert(java.util.Arrays.equals(restored, bytes))
    }

  test("a copy is due once the events after it are many and a 20th of what it holds"):
    val schedule = DatabaseCopySchedule(minEvents = 100L)
    assert(!schedule.isDue(99L, None))
    assert(schedule.isDue(100L, None))
    assert(!schedule.isDue(1_099L, Some(1_000L)))
    assert(schedule.isDue(1_100L, Some(1_000L)))
    assert(!schedule.isDue(10_499L, Some(10_000L)))
    assert(schedule.isDue(10_500L, Some(10_000L)))
    assert(schedule.isDue(100L, Some(10_000L)), "the copy is of a wiped log")
