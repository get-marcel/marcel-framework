package marcel.test

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import fs2.Stream
import io.circe.parser.parse
import io.circe.syntax.*
import io.circe.{Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry, Random, ReadEffect}
import marcel.evolution.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.db.{BuildFingerprint, EntityTableRepo, EntityTables, TablesStamp}
import marcel.runtime.store.*
import marcel.runtime.store.DatabaseFile.Unusable
import marcel.server.*
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import java.sql.DriverManager
import java.time.LocalDate
import scala.concurrent.duration.*
import scala.util.Using

class DatabaseCopySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val uuid = "copied-app"
  private val pointerKey = s"$uuid/COPY"
  private val member = EntityName("member")
  private val memberDef =
    EntityDef[Json](name = member, fields = Map("name" -> FieldDef.Str(required = true)))

  private val unpaced = 1_000_000_000L
  private val oftenCopied = DatabaseCopySchedule(4L, 10.millis, 10.millis, unpaced)
  private val neverCopied = DatabaseCopySchedule(minEvents = 4L, firstCheck = 1.hour)

  private val freshPath: Resource[IO, Path] =
    Resource
      .make(IO.blocking(JFiles.createTempDirectory("database-copy-")))(directory =>
        IO.blocking(fs2.io.file.Path.fromNioPath(directory))
          .flatMap(fs2.io.file.Files[IO].deleteRecursively(_))
      )
      .map(_.resolve("app.db"))

  private def options(
      path: Path,
      log: S3EventLog,
      schedule: DatabaseCopySchedule
  ): RuntimeOptions[Unit, Unit, Unit] =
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
      s3LeaseConfig =
        Some(S3EventLogConfig(headCapacity = NoHeadCapacity, copySchedule = schedule)),
      buildFingerprint = build("a")
    )

  private def build(
      name: String
  ): Set[Class[?]] => IO[Either[BuildFingerprint.Unavailable, BuildFingerprint]] =
    _ => IO.pure(Right(TestBuild(name, stored = name)))

  private def booted(path: Path, log: S3EventLog, schedule: DatabaseCopySchedule) =
    Runtime.create(options(path, log, schedule))

  private object AddMigratedMember extends Migration[Any]:
    override val slug: String = "add_migrated_member"
    def date: LocalDate = LocalDate.of(2026, 12, 29)
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] = List(added("migrated"))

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

  private val firstNames = Set("a", "b", "c", "d", "e")

  private def latestCopy(log: S3EventLog): IO[Option[DatabaseCopy]] =
    log.databaseCopies(uuid).latest.map(_.flatMap(_.copy.toOption))

  private def writeAndCopy(path: Path, log: S3EventLog): IO[DatabaseCopy] =
    // Made after the last write, so that the copy always holds every name.
    booted(path, log, neverCopied).use(runtime =>
      firstNames.toList.sorted.traverse_(name => runtime.append(added(name)))
    ) *> booted(path, log, oftenCopied).use(_ => eventually(latestCopy(log)))

  private def copiedApp: IO[(S3EventLog, InMemoryS3Ops, DatabaseCopy)] =
    for
      (log, s3) <- InMemoryS3Ops.fresh
      copy <- freshPath.use(writeAndCopy(_, log))
    yield (log, s3, copy)

  private def segmentStarts(keys: List[String]): List[Long] =
    keys.flatMap(S3EventLog.parseSegKey).map(_.firstSeq)

  private def readsOf(s3: S3Ops): IO[(S3EventLog, IO[List[String]])] =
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
      val firstSeqs = segmentStarts(keys)
      assert(firstSeqs.nonEmpty && firstSeqs.forall(_ >= copy.anchor.seq), firstSeqs.toString)

  test("a copy is restored into a directory that does not exist yet"):
    copiedApp.flatMap((_, s3, copy) =>
      freshPath.use { root =>
        val missing =
          root.resolveSibling(s"${root.getFileName}-new").resolve("data").resolve("app.db")
        for
          (recorded, reads) <- readsOf(s3)
          names <- booted(missing, recorded, neverCopied).use(namesIn)
          keys <- reads
        yield
          assertEquals(names, firstNames)
          assert(segmentStarts(keys).forall(_ >= copy.anchor.seq), keys.toString)
      }
    )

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
          eventually(latestCopy(log).map(_.filter(_.id != stale.id))) *> namesIn(runtime)
      }
    yield assertEquals(names, Set("v", "w", "x", "y", "z"))

  test("a copy that this framework cannot read is not used, and is replaced"):
    for
      (log, s3, _) <- copiedApp
      _ <- s3.put(pointerKey, "{\"storeFormat\":99}".getBytes("UTF-8"), Precondition.Always)
      found <- log.databaseCopies(uuid).latest.map(_.map(_.copy))
      names <- freshPath
        .flatMap(booted(_, log, oftenCopied))
        .use(runtime => eventually(latestCopy(log)) *> namesIn(runtime))
    yield
      assertEquals(found, Some(Left(Unusable.OtherFormat(99))))
      assertEquals(names, firstNames)

  test("a copy whose stamp another framework wrote still brings its events"):
    for
      (log, s3, copied) <- copiedApp
      pointer <- s3.stored(pointerKey)
      otherForm = parse(String(pointer.get._1, "UTF-8"))
        .map(_.mapObject(_.add("stamp", Json.obj("text" -> "build=a;".asJson))))
        .fold(throw _, _.noSpaces)
      _ <- s3.put(pointerKey, otherForm.getBytes("UTF-8"), Precondition.Always)
      found <- latestCopy(log)
      (counted, reads) <- readsOf(s3)
      names <- freshPath.flatMap(booted(_, counted, neverCopied)).use(namesIn)
      keys <- reads
    yield
      assertEquals(found, Some(copied.copy(stamp = None)))
      assertEquals(names, firstNames)
      assert(segmentStarts(keys).forall(_ >= copied.anchor.seq), keys.toString)

  test("a build with other tables replaces the copy of the build before it"):
    for
      (log, _, earlier) <- copiedApp
      later <- freshPath
        .flatMap(path =>
          Runtime.create(options(path, log, oftenCopied).copy(buildFingerprint = build("b")))
        )
        .use(_ => eventually(latestCopy(log).map(_.filter(_.id != earlier.id))))
    yield
      assertEquals(later.anchor, earlier.anchor)
      assertEquals(earlier.stamp.map(_.storedSamples), Some(TestBuild.samplesStoredAs("a")))
      assertEquals(later.stamp.map(_.storedSamples), Some(TestBuild.samplesStoredAs("b")))

  test("a copy that is replaced during its download gives way to the newer one"):
    (freshPath, freshPath, freshPath).tupled.use { (source, file, restored) =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        first <- writeAndCopy(source, log)
        copies = log.databaseCopies(uuid)
        replaceCopy = (DatabaseFile.copy(source, file, unpaced), copies.latest).flatMapN(
          (position, latest) =>
            copies.publish(
              file,
              position.get,
              first.id.writerEpoch,
              latest,
              isWriter = IO.pure(true),
              unpaced
            )
        )
        isReplaced <- Ref.of[IO, Boolean](false)
        keys <- Ref.of[IO, List[String]](Nil)
        racing = FaultyS3Ops.over(s3) { call =>
          val isPart = call.key.contains(s"/${first.id.name}/")
          keys.update(call.key :: _) *>
            isReplaced
              .getAndUpdate(_ || isPart)
              .flatMap(wasReplaced => IO.whenA(isPart && !wasReplaced)(replaceCopy.void))
              .as(FaultyS3Ops.Fault.Pass)
        }
        names <- booted(restored, racing, neverCopied).use(namesIn)
        read <- keys.get
        parts <- s3.list(s"$uuid/copies/")
      yield
        assertEquals(names, firstNames)
        assert(!parts.exists(_.contains(first.id.name)), parts)
        assertEquals(segmentStarts(read).filter(_ < first.anchor.seq), Nil)
    }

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
        assertEquals(segmentStarts(keys), List(2L))
    }

  /** Also keeps the keys that are written or deleted through it. */
  private final class WritesOf(s3: S3Ops, keys: Ref[IO, List[String]]) extends S3Ops:
    export s3.{get, list, location}
    def put(key: String, bytes: Array[Byte], pre: Precondition): IO[Either[S3Failure, String]] =
      keys.update(key :: _) *> s3.put(key, bytes, pre)
    def deleteAll(deleted: List[String]): IO[Unit] =
      keys.update(deleted ++ _) *> s3.deleteAll(deleted)
    def until(deadline: RetryDeadline): S3Ops = WritesOf(s3.until(deadline), keys)

  // An open store has this file. An earlier look can get in the way of opening.
  private def lastSeqIn(path: Path): IO[Option[Long]] =
    IO.blocking(JFiles.exists(path.resolveSibling("app.db-wal")))
      .ifM(DatabaseFile.anchorOf(path).map(_.toOption.map(_.seq)), IO.none)

  test("a machine that waits for the writer prepares its own tables and writes nothing to S3"):
    (freshPath, freshPath, freshPath).tupled.use { (oldPath, newPath, inspected) =>
      for
        (log, s3, copy) <- copiedApp
        (old, stop) <- booted(oldPath, log, neverCopied).allocated
        written <- Ref.of[IO, List[String]](Nil)
        (recorded, readKeys) <- readsOf(WritesOf(s3, written))
        next <- Runtime
          .create(options(newPath, recorded, neverCopied).copy(buildFingerprint = build("b")))
          .use(namesIn)
          .start
        _ <- eventually(lastSeqIn(newPath).map(_.filter(_ == 5L)))
        _ <- old.append(added("later"))
        _ <- eventually(lastSeqIn(newPath).map(_.filter(_ == 6L)))
        position <- DatabaseFile.copy(newPath, inspected, unpaced)
        keysBefore <- readKeys
        writtenBefore <- written.get
        _ <- stop
        names <- next.joinWithNever
        keys <- readKeys
        writtenAfter <- written.get
      yield
        assert(keysBefore.exists(_.contains(s"/${copy.id.name}/")), keysBefore)
        assert(segmentStarts(keysBefore).forall(_ >= copy.anchor.seq), keysBefore)
        assertEquals(
          position.flatMap(_.stamp).map(_.storedSamples),
          Some(TestBuild.samplesStoredAs("b"))
        )
        assertEquals(writtenBefore, Nil)
        assert(writtenAfter.nonEmpty)
        assertEquals(names, firstNames + "later")
        assertEquals(segmentStarts(keys.dropRight(keysBefore.size)), List(6L))
    }

  test("a machine that waits for the writer keeps what it prepared when S3 fails"):
    (freshPath, freshPath).tupled.use { (oldPath, newPath) =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        (old, stop) <- booted(oldPath, log, neverCopied).allocated
        _ <- old.append(added("a"))
        segments <- Ref.of[IO, List[Long]](Nil)
        failuresLeft <- Ref.of[IO, Int](0)
        // Each segment fails once, and so does whatever comes while failures are left.
        failing = FaultyS3Ops.over(s3) { call =>
          val firstSeqs = segmentStarts(List(call.key))
          (
            failuresLeft.getAndUpdate(left => (left - 1).max(0)).map(_ > 0),
            segments.getAndUpdate(firstSeqs ++ _).map(seen => firstSeqs.exists(!seen.contains(_)))
          ).mapN((isDown, isNewSegment) =>
            if isDown || isNewSegment then FaultyS3Ops.Fault.Fail(FaultyS3Ops.down)
            else FaultyS3Ops.Fault.Pass
          )
        }
        next <- booted(newPath, failing, neverCopied).use(namesIn).start
        _ <- eventually(lastSeqIn(newPath).map(_.filter(_ == 1L)))
        _ <- failuresLeft.set(10)
        _ <- old.append(added("b"))
        _ <- eventually(lastSeqIn(newPath).map(_.filter(_ == 2L)))
        readWhilePreparing <- segments.get
        _ <- stop
        names <- next.joinWithNever
      yield
        assertEquals(readWhilePreparing, List(2L, 2L, 1L, 1L))
        assertEquals(names, Set("a", "b"))
    }

  test("a replacement brings what still stands beside its main file"):
    (freshPath, freshPath, freshPath).tupled.use { (source, replacement, path) =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        _ <- booted(source, log, neverCopied).use(
          _.append(added("a")) *> IO.blocking(
            List("app.db", "app.db-wal").foreach(name =>
              JFiles.copy(source.resolveSibling(name), replacement.resolveSibling(name))
            )
          )
        )
        _ <- DatabaseFile.replace(path, replacement)
        stored <- EventStore.readAll(path)
      yield assertEquals(stored.size, 1)
    }

  test("a machine whose disk has a copy of the file follows the log from there"):
    (freshPath, freshPath).tupled.use { (oldPath, newPath) =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        (old, stop) <- booted(oldPath, log, neverCopied).allocated
        _ <- List("a", "b").traverse_(name => old.append(added(name)))
        _ <- IO.blocking(
          List("app.db", "app.db-wal").foreach(name =>
            JFiles.copy(oldPath.resolveSibling(name), newPath.resolveSibling(name))
          )
        )
        _ <- old.append(added("later"))
        (recorded, readKeys) <- readsOf(s3)
        next <- booted(newPath, recorded, neverCopied).use(namesIn).start
        // The machine reads what the copied file lacks once it has opened its store.
        _ <- eventually(readKeys.map(keys => segmentStarts(keys).find(_ == 3L)))
        _ <- eventually(lastSeqIn(newPath).map(_.filter(_ == 3L)))
        keysBefore <- readKeys
        _ <- stop
        names <- next.joinWithNever
      yield
        assertEquals(segmentStarts(keysBefore).toSet, Set(2L, 3L))
        assertEquals(names, Set("a", "b", "later"))
    }

  test("a machine prepares while the lease is held, once nobody here has the file open"):
    freshPath.use { path =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        asked <- Ref.of[IO, Int](0)
        prepare = DatabaseLock
          .hold(path, appName = None)
          .use(lock =>
            StandbyDatabase(
              appName = None,
              uuid,
              lock,
              log,
              prepareFile = asked.update(_ + 1) *>
                IO.raiseError(RuntimeException("no database today")),
              replay = _ => IO.raiseError(IllegalStateException("nothing to replay")),
              leaseRequest = None,
              CpuCredit(appName = None)
            ).prepareWhileLeaseHeld
          )
        now <- IO.realTime
        holdLease = log.acquireOrFail(uuid, "another machine", now.toMillis, ttlMs = 600_000L)
        _ <- prepare
        askedWhileFree <- asked.get
        held <- holdLease
        (waiting, askedWhileOpen) <- EventStore
          .open(path)
          .surround(
            prepare.start.flatMap(waiting => IO.sleep(500.millis) *> asked.get.map(waiting -> _))
          )
        _ <- waiting.joinWithNever
        askedOnceClosed <- asked.get
        _ <- EventStore
          .open(path)
          .surround(
            prepare.start.flatMap(waiting =>
              IO.sleep(500.millis) *> releaseLease(log, held) *> waiting.joinWithNever
            )
          )
        askedAfterRelease <- asked.get
      yield
        assertEquals(askedWhileFree, 0)
        assertEquals(askedWhileOpen, 0)
        assertEquals(askedOnceClosed, 1)
        assertEquals(askedAfterRelease, 1)
    }

  test("two processes on one disk serve one after the other when a lease expires"):
    (freshPath, freshPath, freshPath).tupled.use { (oldPath, path, emptyPath) =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        _ <- booted(oldPath, log, neverCopied).use(old =>
          List("a", "b").traverse_(name => old.append(added(name)))
        )
        now <- IO.realTime
        _ <- log.acquireOrFail(uuid, "a killed process", now.toMillis, ttlMs = 1_000L)
        isPreparing <- Deferred[IO, Unit]
        slowToRead = FaultyS3Ops.over(s3) {
          case call @ FaultyS3Ops.Call.Get(_) if call.isSegment =>
            isPreparing.complete(()).as(FaultyS3Ops.Fault.Slow(1500.millis))
          case _ => IO.pure(FaultyS3Ops.Fault.Pass)
        }
        starting <- booted(path, slowToRead, neverCopied).allocated.start
        _ <- isPreparing.get
        waiting <- booted(path, log, neverCopied).allocated.start
        (first, stopFirst) <- starting.joinWithNever
        _ <- List("c", "d").traverse_(name => first.append(added(name)))
        _ <- stopFirst
        (second, stopSecond) <- waiting.joinWithNever
        _ <- second.append(added("e"))
        names <- namesIn(second)
        _ <- stopSecond
        canonicalNames <- booted(emptyPath, log, neverCopied).use(namesIn)
      yield
        assertEquals(names, firstNames)
        assertEquals(canonicalNames, firstNames)
    }

  test("a process that gave its lease up but keeps its store open lets the next one start"):
    freshPath.use { path =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        names <- booted(path, log, neverCopied).use(old =>
          old.append(added("a")) *> old.quiesce *>
            booted(path, log, neverCopied).use(next => next.append(added("b")) *> namesIn(next))
        )
      yield assertEquals(names, Set("a", "b"))
    }

  private def releaseLease(log: S3EventLog, held: AcquireOutcome): IO[Unit] = held match
    case AcquireOutcome.Acquired(lease) => log.releaseLease(uuid, lease)
    case other => fail(s"unexpected outcome $other")

  private val refreshedOften = neverCopied.copy(minEvents = 2L)

  test("a local file that is far behind the copy is replaced by it"):
    freshPath.use { path =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(_.append(added("first")).void)
        copy <- freshPath.use(writeAndCopy(_, log))
        (recorded, readKeys) <- readsOf(s3)
        names <- booted(path, recorded, refreshedOften).use(namesIn)
        keys <- readKeys
      yield
        assertEquals(names, firstNames + "first")
        val firstSeqs = segmentStarts(keys)
        assert(firstSeqs.nonEmpty && firstSeqs.forall(_ >= copy.anchor.seq), firstSeqs.toString)
    }

  test("a far-behind local file is used when the copy cannot be"):
    freshPath.use { path =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(runtime =>
          List("first", "second").traverse_(name => runtime.append(added(name)))
        )
        _ <- freshPath.use(writeAndCopy(_, log))
        parts <- s3.list(s"$uuid/copies/")
        _ <- s3.deleteAll(parts)
        (recorded, readKeys) <- readsOf(s3)
        names <- booted(path, recorded, refreshedOften).use(namesIn)
        keys <- readKeys
      yield
        assertEquals(names, firstNames ++ Set("first", "second"))
        assert(keys.contains(pointerKey) && keys.exists(_.contains("/part-")), keys)
        assert(!segmentStarts(keys).contains(1L), keys)
    }

  private def execute(path: Path, sql: String): IO[Unit] = IO.blocking {
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path"))(connection =>
      Using.resource(connection.createStatement())(_.execute(sql): Unit)
    )
  }

  test("boot reads the whole log when the local file is of another format or damaged"):
    val spoilers = List[(Path => IO[Unit], Unusable => Boolean)](
      (execute(_, "PRAGMA user_version=99"), _ == Unusable.OtherFormat(99)),
      (
        path => IO.blocking(JFiles.write(path, Array.fill[Byte](8_192)(7))).void,
        {
          case Unusable.Unreadable(_) => true
          case _ => false
        }
      )
    )
    spoilers.traverse_ { (spoil, isExpected) =>
      freshPath.use { path =>
        for
          (log, _) <- InMemoryS3Ops.fresh
          _ <- booted(path, log, neverCopied).use(_.append(added("a")).void)
          _ <- spoil(path)
          found <- DatabaseFile.anchorOf(path)
          names <- booted(path, log, neverCopied).use(namesIn)
        yield
          assert(found.left.exists(isExpected), found)
          assertEquals(names, Set("a"))
      }
    }

  test("a file without a store or without tables has no anchor"):
    freshPath.use { path =>
      for
        missing <- DatabaseFile.anchorOf(path)
        _ <- EventStore.appendTo(path)(Nil)
        withoutTables <- DatabaseFile.anchorOf(path)
      yield
        assertEquals(missing, Left(Unusable.Missing))
        assertEquals(withoutTables, Left(Unusable.WithoutPosition))
    }

  test("a copy ends where the tables stand"):
    (freshPath, freshPath).tupled.use { (path, target) =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(_.append(added("a")).void)
        stored <- EventStore.readAll(path)
        ahead = neverShipped(stored.last)
        _ <- EventStore.appendTo(path)(List(ahead))
        position <- DatabaseFile.copy(path, target, unpaced)
        copied <- EventStore.readAll(target)
        source <- EventStore.readAll(path)
      yield
        assertEquals(
          position.map(_.anchor),
          Some(LogAnchor(stored.size.toLong, stored.last.envelope.id))
        )
        assertEquals(copied, stored)
        assertEquals(source.size, stored.size + 1)
    }

  test("a copy made while writes go on has the tables of exactly its events"):
    freshPath.use { path =>
      for
        (_, s3) <- InMemoryS3Ops.fresh
        // Keeps the local log ahead of the tables for most of the time.
        log = FaultyS3Ops.over(s3)(call =>
          IO.pure(
            if call.isHead then FaultyS3Ops.Fault.Slow(5.millis) else FaultyS3Ops.Fault.Pass
          )
        )
        opts = options(path, log, neverCopied)
        fingerprint <- opts.buildFingerprint(Set.empty)
        entities = Runtime.mergedRuntimeEntities(opts.entities)
        tables = EntityTables.of(entities, opts.migrations, opts.invariants, fingerprint)
        copied <- Runtime.create(opts).use { runtime =>
          val writes = Stream
            .iterate(0)(_ + 1)
            .covary[IO]
            .parEvalMapUnordered(4)(index => runtime.append(added(s"member $index")))
            .compile
            .drain
          // Until the first write is acknowledged, the tables stand at no event.
          runtime.append(added("first")) *> writes.background.surround(
            List.range(0, 8).traverse { index =>
              val file = path.resolveSibling(s"copy-$index.db")
              IO.sleep(25.millis) *> DatabaseFile.copy(path, file, unpaced).map(file -> _)
            }
          )
        }
        checked <- copied.traverse((file, position) =>
          EventStore.open(file).use { store =>
            for
              events <- store.readAll
              state <- ReplayedLog.inMemoryAt(
                events.last.envelope.id,
                Runtime.entityDefsByName(opts.entities),
                MigrationRegistry.fromMigrations(opts.migrations),
                store
              )
              compared <- store.entityTables(tables).compare(state)
            yield
              assertEquals(
                position.map(_.anchor),
                Some(LogAnchor(events.size.toLong, events.last.envelope.id))
              )
              assertEquals(compared, EntityTableRepo.Comparison.Equal)
              events.size
          }
        )
      yield assert(checked.distinct.sizeIs > 1, s"no write between the copies: $checked")
    }

  test("boot events are copied only after promotion"):
    freshPath.use { path =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(runtime =>
          firstNames.toList.traverse_(name => runtime.append(added(name)))
        )
        migrating = options(path, log, oftenCopied).copy(migrations = List(AddMigratedMember))
        (before, copy, shipped) <- Runtime
          .create(migrating, Promotion.OnRequest)
          .use(candidate =>
            for
              before <- IO.sleep(200.millis) *> s3.list(s"$uuid/COPY")
              promoted <- candidate.promote
              _ = assertEquals(promoted, Right(()))
              copy <- eventually(latestCopy(log))
              shipped <- log.readContiguousTail(uuid)
            yield (before, copy, shipped)
          )
      yield
        assertEquals(before, Nil)
        assert(shipped.size > firstNames.size, shipped.size)
        assertEquals(copy.anchor, LogAnchor(shipped.size.toLong, shipped.last.envelope.id))
    }

  private def bytesIn(directory: Path): IO[Long] = IO.blocking(
    Using.resource(JFiles.list(directory))(_.mapToLong(JFiles.size(_)).sum)
  )

  test("a copy file that a crash left does not take the room of the next copy"):
    freshPath.use { path =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(_.append(added("a")).void)
        fileBytes <- IO.blocking(JFiles.size(path))
        diskBytes <- bytesIn(path.getParent).map(_ + 3 * fileBytes)
        leftover = path.resolveSibling("app.db.copy")
        _ <- IO.blocking(JFiles.write(leftover, new Array[Byte](2 * fileBytes.toInt)))
        copies = DatabaseCopies(
          None,
          uuid,
          path,
          oftenCopied,
          usableBytes = bytesIn(path.getParent).map(diskBytes - _),
          log
        )
        copy <- copies
          .keepRecent(
            stamp = None,
            isWriter = IO.pure(true),
            writerEpoch = IO.pure(1L),
            eventCount = IO.pure(4L),
            seqOf = _ => IO.pure(None)
          )
          .background
          .surround(eventually(latestCopy(log)))
        isLeft <- IO.blocking(JFiles.exists(leftover))
      yield
        assertEquals(copy.anchor.seq, 1L)
        assertEquals(isLeft, false)
    }

  private def smallFile: Resource[IO, Path] =
    freshPath.evalTap(path => IO.blocking(JFiles.write(path, Array.fill[Byte](100)(7))))

  private val position = TablesPosition(LogAnchor(1L, EventId("an-event")), stamp = None)

  private def published(
      log: S3EventLog,
      file: Path,
      writerEpoch: Long = 1L,
      previous: Option[DatabaseCopyStore.Published] = None,
      isWriter: IO[Boolean] = IO.pure(true)
  ): IO[DatabaseCopy] =
    log.databaseCopies(uuid).publish(file, position, writerEpoch, previous, isWriter, unpaced)

  private def partOf(copy: DatabaseCopy): String =
    s"$uuid/copies/${copy.id.writerEpoch}/${copy.id.name}/part-000000.gz"

  test("a writer that is behind another one leaves its copy in place, and no parts"):
    smallFile.use { file =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        newer <- published(log, file, writerEpoch = 2L)
        refused <- published(log, file, writerEpoch = 1L).attempt
        latest <- latestCopy(log)
        parts <- s3.list(s"$uuid/copies/")
        restored <- freshPath.use(target =>
          log.databaseCopies(uuid).download(newer, target) *>
            IO.blocking(JFiles.readAllBytes(target).toList)
        )
      yield
        assert(refused.isLeft)
        assertEquals(latest, Some(newer))
        assertEquals(parts, List(partOf(newer)))
        assertEquals(restored, List.fill(100)(7.toByte))
    }

  test("publishing deletes earlier parts, but not those of a later epoch"):
    smallFile.use { file =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        later = s"$uuid/copies/3/uploading/part-000000.gz"
        _ <- s3.put(later, Array[Byte](1), Precondition.Always)
        _ <- published(log, file, writerEpoch = 1L)
        first <- log.databaseCopies(uuid).latest
        second <- published(log, file, writerEpoch = 2L, previous = first)
        parts <- s3.list(s"$uuid/copies/")
      yield assertEquals(parts, List(partOf(second), later))
    }

  test("a copy is published when the answer to its last write is lost"):
    smallFile.use { file =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        answers = List(S3Failure.PreconditionFailed, FaultyS3Ops.down)
        copies <- answers.traverse(answer =>
          val losing = FaultyS3Ops.over(s3) {
            case FaultyS3Ops.Call.Put(`pointerKey`) =>
              IO.pure(FaultyS3Ops.Fault.ApplyThenFail(answer))
            case _ => IO.pure(FaultyS3Ops.Fault.Pass)
          }
          (
            log
              .databaseCopies(uuid)
              .latest
              .flatMap(previous => published(losing, file, previous = previous)),
            latestCopy(log),
            s3.list(s"$uuid/copies/")
          ).tupled
        )
      yield copies.foreach { (copy, latest, parts) =>
        assertEquals(latest, Some(copy))
        assertEquals(parts, List(partOf(copy)))
      }
    }

  test("an attempt that fails keeps its parts only if its last write can still land"):
    smallFile.use { file =>
      val refused = S3Failure.Rejected(403, "AccessDenied")
      List(refused -> 0, FaultyS3Ops.down -> 1).traverse_ { (failure, keptParts) =>
        for
          (log, s3) <- InMemoryS3Ops.fresh
          failing = FaultyS3Ops.over(s3) {
            case FaultyS3Ops.Call.Put(`pointerKey`) => IO.pure(FaultyS3Ops.Fault.Fail(failure))
            case _ => IO.pure(FaultyS3Ops.Fault.Pass)
          }
          outcome <- published(failing, file).attempt
          latest <- latestCopy(log)
          parts <- s3.list(s"$uuid/copies/")
        yield
          assert(outcome.isLeft, failure)
          assertEquals(latest, None)
          assertEquals(parts.size, keptParts, failure)
      }
    }

  test("an attempt that is canceled, or whose runtime stops writing, leaves nothing"):
    smallFile.use { file =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        stopped <- published(log, file, isWriter = IO.pure(false)).attempt
        afterStop <- s3.list("")
        partsAtCheck <- Deferred[IO, List[String]]
        waiting = s3.list("").flatMap(partsAtCheck.complete) *> IO.never[Boolean]
        attempt <- published(log, file, isWriter = waiting).start
        uploaded <- partsAtCheck.get
        _ <- attempt.cancel
        afterCancel <- s3.list("")
      yield
        assert(stopped.left.exists(_.getMessage.contains("stopped writing")), stopped)
        assertEquals(afterStop, Nil)
        assertEquals(uploaded.size, 1)
        assertEquals(afterCancel, Nil)
    }

  test("a part is sent again when S3 did not answer"):
    smallFile.use { file =>
      for
        (log, s3) <- InMemoryS3Ops.fresh
        hasFailed <- Ref.of[IO, Boolean](false)
        flaky = FaultyS3Ops.over(s3) {
          case FaultyS3Ops.Call.Put(key) if key != pointerKey =>
            hasFailed
              .getAndSet(true)
              .map(
                if _ then FaultyS3Ops.Fault.Pass
                else FaultyS3Ops.Fault.Fail(FaultyS3Ops.down)
              )
          case _ => IO.pure(FaultyS3Ops.Fault.Pass)
        }
        copy <- published(flaky, file)
        latest <- latestCopy(log)
      yield assertEquals(latest, Some(copy))
    }

  test("a copy is published even when old parts cannot be deleted"):
    smallFile.use { file =>
      for
        (_, s3) <- InMemoryS3Ops.fresh
        keeping = new S3Ops:
          export s3.{get, list, location, put, until}
          def deleteAll(keys: List[String]): IO[Unit] =
            IO.raiseError(RuntimeException("S3 is down"))
        log = InMemoryS3Ops.logOver(keeping)
        first <- published(log, file)
        previous <- log.databaseCopies(uuid).latest
        second <- published(log, file, previous = previous)
        latest <- latestCopy(log)
        parts <- s3.list(s"$uuid/copies/")
      yield
        assertEquals(latest, Some(second))
        assertEquals(parts.toSet, Set(partOf(first), partOf(second)))
    }

  test("a file of several parts comes back whole"):
    val bytes = Array.tabulate(9 * 1024 * 1024 + 5)(index => (index * 31 >>> 7).toByte)
    (freshPath, freshPath).tupled.use { (source, target) =>
      for
        _ <- IO.blocking(JFiles.write(source, bytes))
        (log, _) <- InMemoryS3Ops.fresh
        copy <- published(log, source)
        _ <- log.databaseCopies(uuid).download(copy, target)
        restored <- IO.blocking(JFiles.readAllBytes(target))
      yield
        assertEquals(copy.partDigests.size, 3)
        assert(java.util.Arrays.equals(restored, bytes))
    }

  test("a file is written and sent no faster than the schedule allows"):
    (freshPath, freshPath).tupled.use { (path, target) =>
      for
        (log, _) <- InMemoryS3Ops.fresh
        _ <- booted(path, log, neverCopied).use(runtime =>
          runtime.append(added("a")) *>
            List.fill(4)(List.fill(500)(added("x" * 2048))).traverse_(runtime.appendBatch(_))
        )
        (written, _) <- DatabaseFile.copy(path, target, bytesPerSecond = 16L * 1024 * 1024).timed
        size <- IO.blocking(JFiles.size(target))
        position = TablesPosition(LogAnchor(1L, EventId("a")), None)
        (sent, _) <- log
          .databaseCopies(uuid)
          .publish(target, position, 1L, None, IO.pure(true), bytesPerSecond = 16L * 1024 * 1024)
          .timed
      yield
        assert(size > 8L * 1024 * 1024, size)
        assert(written > 400.millis, written)
        assert(sent > 400.millis, sent)
    }

  test("a copy is due for a long log without one, for other code, and for many new events"):
    val schedule = DatabaseCopySchedule(minEvents = 100L)
    val current = Some(TablesStamp(TestBuild.samplesStoredAs("b"), Map.empty, Map.empty))
    def isDue(
        eventCount: Long,
        copiedSeq: Option[Long],
        stamp: Option[TablesStamp] = current,
        copiedStamp: Option[TablesStamp] = current
    ): Boolean =
      schedule.isDue(
        eventCount,
        stamp,
        copiedSeq.map(seq =>
          DatabaseCopy(
            DatabaseCopy.Id(1L, "copy"),
            EventStoreFormat.Version,
            LogAnchor(seq, EventId("an-event")),
            copiedStamp,
            fileBytes = 0L,
            partBytes = 1,
            partDigests = Nil
          )
        )
      )
    assert(!isDue(99L, None))
    assert(isDue(100L, None))
    assert(!isDue(1_099L, Some(1_000L)))
    assert(isDue(1_100L, Some(1_000L)))
    assert(!isDue(10_499L, Some(10_000L)))
    assert(isDue(10_500L, Some(10_000L)))
    val other = Some(TablesStamp(TestBuild.samplesStoredAs("a"), Map.empty, Map.empty))
    assert(isDue(1_000L, Some(1_000L), copiedStamp = other))
    assert(isDue(1_000L, Some(1_000L), copiedStamp = None))
    assert(!isDue(99L, Some(50L), copiedStamp = other), "the log is too short for a copy")
    assert(!isDue(1_000L, Some(1_000L), stamp = None, copiedStamp = other), "code without a stamp")
