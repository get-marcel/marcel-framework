package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import com.github.f4b6a3.uuid.UuidCreator
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.files.StoredFileSweep
import marcel.runtime.store.{S3EventLog, S3EventLogConfig, Shipper}
import marcel.server.*
import marcel.runtime.files.StoredFileSweep.{Disabled, Outcome, Schedule, Sweeper}
import marcel.runtime.files.StoredFileUploads.UploadKey
import marcel.effects.*
import marcel.effects.FileStorageBackend.{WriteError, WriteMode}
import marcel.effects.TestOnlyEffectCapabilities.given
import marcel.jobs.*
import munit.CatsEffectSuite
import org.http4s.MediaType

import java.nio.file.{Files as JFiles, Path}
import java.time.Instant
import java.util.UUID
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import scala.concurrent.duration.*

class StoredFileSweepSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val appId = "22222222-2222-2222-2222-222222222222"
  private val profileName = EntityName("profile")
  private val profileDef = EntityDef[Json](
    name = profileName,
    fields = Map(
      "name" -> FieldDef.Str(required = true),
      "avatar" -> FieldDef.File(required = false),
      "note" -> FieldDef.Str(required = false)
    )
  )
  private val documentName = EntityName("document")
  private val documentDef = EntityDef[Json](
    name = documentName,
    fields = Map("file" -> FieldDef.File(required = true))
  )

  private val picture = FileContent("ana.png", Some("image/png"), Vector[Byte](1, 2, 3))

  final case class AvatarArgs(name: String, picture: FileContent) derives MarcelCodec

  private object AvatarSpec extends CommandSpec[Any, Unit, AvatarArgs, Unit]:
    override val name: CommandName = CommandName("set_avatar")
    def access: AccessRule[Any, Unit, AvatarArgs, Unit] = AccessRule.public[Any, AvatarArgs]
    def validate(args: AvatarArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: AvatarArgs, db: TypedDb[Any]) = Nil

  private object AvatarHandler
      extends CommandHandler[Any, Unit, Unit, AvatarArgs, Unit](AvatarSpec):
    def handle(args: AvatarArgs, proof: Unit, ports: Unit)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val avatar = StoredFileRef.upload(args.picture)
      val existing = db.rawDb
        .getOrElse(profileName, Map.empty)
        .collectFirst { case (ref, row) if row.get("name").contains(args.name.asJson) => ref }
      val change = existing.fold(profileDraft(args.name, avatar.file))(ref =>
        EventDraft.FieldUpdated(profileName, ref, Map("avatar" -> avatar.file.asJson), None)
      )
      Right(List(avatar.draft, change))

  final case class AvatarJob(name: String, picture: FileContent) derives MarcelCodec

  private object AvatarJobHandler extends SingleStepJobHandler[Any, Unit, AvatarJob]("AvatarJob"):
    def handle(job: AvatarJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      val avatar = StoredFileRef.upload(job.picture)
      Right(List(avatar.draft, profileDraft(job.name, avatar.file)))

  private def profileDraft(name: String, avatar: StoredFileRef): EventDraft =
    EventDraft.EntityCreated(profileName, Map("name" -> name.asJson, "avatar" -> avatar.asJson))

  private def noteDraft(name: String, note: String): EventDraft =
    EventDraft.EntityCreated(profileName, Map("name" -> name.asJson, "note" -> note.asJson))

  private def documentDraft(file: StoredFileRef): EventDraft =
    EventDraft.EntityCreated(documentName, Map("file" -> file.asJson))

  private def freshPath: IO[Path] =
    IO(JFiles.createTempDirectory("stored-file-sweep-spec-").resolve("app.db"))

  private def optsAt(path: Path, storage: FileStorageBackend): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      dbPath = path,
      entities = List(profileDef, documentDef),
      ports = (),
      handlers = List(AvatarHandler),
      startJobWorker = false,
      fileStorage = Some(storage)
    )

  private def onS3(
      opts: RuntimeOptions[Unit, Unit, Unit],
      log: S3EventLog
  ): RuntimeOptions[Unit, Unit, Unit] =
    opts.copy(appId = Some(appId), s3EventLog = Some(log))

  private final class Stand(
      val runtime: Runtime[IO, Unit, Unit, Unit],
      storage: FileStorageBackend
  ):
    private val clock = AtomicReference(Instant.now())
    def advance(by: FiniteDuration): IO[Unit] =
      IO(clock.updateAndGet(_.plusMillis(by.toMillis))).void
    val sweeper: Sweeper = Sweeper(1.hour, storage, runtime, IO(clock.get))

    def sweepLater: IO[Outcome] = advance(2.hours) *> sweeper.sweep

    def setAvatar(name: String): IO[List[Event]] =
      runtime.invoke(
        AvatarHandler,
        AvatarArgs(name, picture),
        clientReqId = ClientReqId(UUID.randomUUID().toString)
      )

    def avatarOf(name: String): IO[UploadKey] =
      runtime.state.map(rows =>
        rows
          .getOrElse(profileName, Map.empty)
          .values
          .collectFirst {
            case row if row.get("name").contains(name.asJson) =>
              row.get("avatar").flatMap(_.asString).flatMap(UploadKey.parse)
          }
          .flatten
          .getOrElse(fail(s"no avatar for $name"))
      )

  private def withStand[A](storage: FileStorageBackend, shipper: Shipper = Shipper.noop)(
      body: Stand => IO[A]
  ): IO[A] =
    freshPath.flatMap(path =>
      Runtime
        .create(optsAt(path, storage).copy(shipperOverride = Some(shipper)))
        .use(runtime => body(Stand(runtime, storage)))
    )

  private def mintedKey(): UploadKey =
    UploadKey.minted(UploadKey.Name.of(FileContent("photo.png", None, Vector.empty)))

  private def store(storage: FileStorageBackend, path: String): Unit =
    storage.put_!(fileAt(path), Array[Byte](7), Some(MediaType.image.png), WriteMode.Replace): Unit

  private def storedOrphan(storage: FileStorageBackend): UploadKey =
    val key = mintedKey()
    store(storage, key.path)
    key

  private def awaitAbsent(storage: InMemoryFileStorage, path: String): IO[Unit] =
    IO(storage.storedKeys.contains(path))
      .ifM(IO.sleep(20.millis) *> awaitAbsent(storage, path), IO.unit)

  private def awaitListings(storage: FlakyStorage, count: Int): IO[Unit] =
    IO(storage.listings.get >= count)
      .ifM(IO.unit, IO.sleep(10.millis) *> awaitListings(storage, count))

  test("replacing an entity's file deletes the previous upload and keeps the current one"):
    val storage = new InMemoryFileStorage
    withStand(storage) { stand =>
      for
        _ <- stand.setAvatar("ana")
        previous <- stand.avatarOf("ana")
        _ <- stand.setAvatar("ana")
        current <- stand.avatarOf("ana")
        outcome <- stand.sweepLater
      yield
        assertEquals(outcome, Outcome.Swept(considered = 2, deleted = List(previous)))
        assertEquals(storage.storedKeys, List(current.path))
    }

  test("a replaced upload is kept until its replacement is confirmed"):
    val storage = new InMemoryFileStorage
    HeldShipper.create.flatMap { shipper =>
      withStand(storage, shipper) { stand =>
        for
          _ <- stand.setAvatar("ana")
          previous <- stand.avatarOf("ana")
          (_, storedWhilePending) <- shipper.during(stand.setAvatar("ana"))(
            stand.sweepLater *> IO(storage.storedKeys)
          )
          current <- stand.avatarOf("ana")
          confirmed <- stand.sweepLater
        yield
          assertEquals(storedWhilePending, List(previous.path, current.path).sorted)
          assertEquals(confirmed, Outcome.Swept(considered = 2, deleted = List(previous)))
          assertEquals(storage.storedKeys, List(current.path))
      }
    }

  test("a key held by a required or an optional file field is kept"):
    val storage = new InMemoryFileStorage
    val (document, avatar) = (storedOrphan(storage), storedOrphan(storage))
    val orphan = storedOrphan(storage)
    withStand(storage) { stand =>
      for
        _ <- stand.runtime.append(documentDraft(document.file))
        _ <- stand.runtime.append(profileDraft("ana", avatar.file))
        outcome <- stand.sweepLater
      yield
        assertEquals(outcome, Outcome.Swept(considered = 3, deleted = List(orphan)))
        assertEquals(storage.storedKeys, List(document.path, avatar.path).sorted)
    }

  test("a key held only by a field that is not a file field does not keep its upload"):
    val storage = new InMemoryFileStorage
    val noted = storedOrphan(storage)
    withStand(storage) { stand =>
      for
        _ <- stand.runtime.append(noteDraft("ana", noted.path))
        outcome <- stand.sweepLater
      yield
        assertEquals(outcome, Outcome.Swept(considered = 1, deleted = List(noted)))
        assertEquals(storage.storedKeys, Nil)
    }

  test("an upload younger than the grace period is kept"):
    val storage = new InMemoryFileStorage
    val key = storedOrphan(storage)
    withStand(storage) { stand =>
      for
        _ <- stand.advance(59.minutes)
        young <- stand.sweeper.sweep
        _ <- stand.advance(2.minutes)
        old <- stand.sweeper.sweep
      yield
        assertEquals(young, Outcome.Swept(considered = 0, deleted = Nil))
        assertEquals(old, Outcome.Swept(considered = 1, deleted = List(key)))
    }

  private final class HeldStorage extends ForwardingFileStorage:
    val written = CountDownLatch(1)
    val release = CountDownLatch(1)
    override private[marcel] def put_!(
        file: StoredFileRef,
        bytes: Array[Byte],
        contentType: Option[MediaType],
        mode: WriteMode
    )(using IdempotentWriteEffect): Either[PortFailure[WriteError], Unit] =
      val stored = files.put_!(file, bytes, contentType, mode)
      written.countDown()
      release.await()
      stored

  test("an upload whose batch is still in flight past the grace period is kept"):
    val storage = HeldStorage()
    withStand(storage) { stand =>
      for
        uploading <- stand.setAvatar("ana").start
        _ <- IO.blocking(storage.written.await())
        whileInFlight <- stand.sweepLater
        _ <- IO(storage.release.countDown())
        _ <- uploading.joinWithNever
        afterCommit <- stand.sweepLater
        avatar <- stand.avatarOf("ana")
      yield
        assertEquals(whileInFlight, Outcome.Swept(considered = 0, deleted = Nil))
        assertEquals(afterCommit, Outcome.Swept(considered = 1, deleted = Nil))
        assertEquals(storage.storedKeys, List(avatar.path))
    }

  test("a job's upload still in flight past the grace period is kept"):
    val storage = HeldStorage()
    withStand(storage) { stand =>
      val worker = new JobWorker[Unit](
        runtime = stand.runtime,
        handlers = Map(AvatarJobHandler.jobType -> AvatarJobHandler),
        ports = (),
        clock = IO.pure(Instant.EPOCH)
      )
      val request = EventDraft.JobRequested(
        jobType = AvatarJobHandler.jobType,
        payload = AvatarJob("ana", picture).asJson,
        context = Nil,
        runAt = Instant.EPOCH,
        groupKey = "avatar"
      )
      for
        _ <- stand.runtime.append(request)
        ticking <- worker.tick.start
        _ <- IO.blocking(storage.written.await())
        whileInFlight <- stand.sweepLater
        _ <- IO(storage.release.countDown())
        _ <- ticking.joinWithNever
        afterCommit <- stand.sweepLater
        avatar <- stand.avatarOf("ana")
      yield
        assertEquals(whileInFlight, Outcome.Swept(considered = 0, deleted = Nil))
        assertEquals(afterCommit, Outcome.Swept(considered = 1, deleted = Nil))
        assertEquals(storage.storedKeys, List(avatar.path))
    }

  test("nothing outside the keys the framework mints is deleted"):
    val storage = new InMemoryFileStorage
    val id = UuidCreator.getTimeOrderedEpoch()
    val untouched = List(
      "legacy/photo.png",
      s"reports/$id.pdf",
      s"marcel-uploads/${UUID.randomUUID()}/photo.png",
      "marcel-uploads/photo.png",
      s"marcel-uploads/$id.png",
      s"marcel-uploads/$id/nested/photo.png",
      s"marcel-uploads/${id.toString.toUpperCase}/photo.png",
      s"marcel-uploads/$id/.photo.png.123.tmp",
      s"marcel-uploads/$id/photo #1.png",
      s"marcel-uploads-old/$id/photo.png"
    )
    untouched.foreach(store(storage, _))
    val orphan = storedOrphan(storage)
    withStand(storage) { stand =>
      stand.sweepLater.map { outcome =>
        assertEquals(outcome, Outcome.Swept(considered = 1, deleted = List(orphan)))
        assertEquals(storage.storedKeys, untouched.sorted)
      }
    }

  private final class FlakyStorage extends ForwardingFileStorage:
    val listings = new AtomicInteger(0)
    val isListingDown = new AtomicBoolean(false)
    val isDeleteRefused = new AtomicBoolean(false)
    override private[marcel] def delete_!(file: StoredFileRef)(using
        IdempotentWriteEffect
    ): Either[PortFailure[FileStorageBackend.CleanupError], Unit] =
      if isDeleteRefused.get then
        Left(
          PortFailure.Known(
            FileStorageBackend.CleanupError.Other("AccessDenied", "no delete permission")
          )
        )
      else files.delete_!(file)
    override private[marcel] def listUploads_!(using
        ReadEffect
    ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]] =
      listings.incrementAndGet(): Unit
      if isListingDown.get then Left(PortFailure.NotSent("offline")) else files.listUploads_!

  test("a listing failure deletes nothing, and a later pass deletes the upload"):
    val storage = FlakyStorage()
    val key = storedOrphan(storage)
    withStand(storage) { stand =>
      for
        _ <- IO(storage.isListingDown.set(true))
        failed <- stand.sweepLater
        kept = storage.storedKeys
        _ <- IO(storage.isListingDown.set(false))
        recovered <- stand.sweeper.sweep
      yield
        assertEquals(failed, Outcome.ListingFailed(PortFailure.NotSent("offline")))
        assertEquals(kept, List(key.path))
        assertEquals(recovered, Outcome.Swept(considered = 1, deleted = List(key)))
    }

  test("a delete the storage refuses is reported and keeps the file"):
    val storage = FlakyStorage()
    val key = storedOrphan(storage)
    val refusal =
      PortFailure.Known(
        FileStorageBackend.CleanupError.Other("AccessDenied", "no delete permission")
      )
    withStand(storage) { stand =>
      for
        _ <- IO(storage.isDeleteRefused.set(true))
        outcome <- stand.sweepLater
      yield
        assertEquals(outcome, Outcome.Swept(1, deleted = Nil, failed = List(key -> refusal)))
        assertEquals(storage.storedKeys, List(key.path))
    }

  test("a quiesced runtime deletes nothing"):
    val storage = new InMemoryFileStorage
    val key = storedOrphan(storage)
    withStand(storage) { stand =>
      for
        _ <- stand.runtime.quiesce
        outcome <- stand.sweepLater
      yield
        assertEquals(outcome, Outcome.NotWriter)
        assertEquals(storage.storedKeys, List(key.path))
    }

  test("a runtime whose writes are poisoned deletes nothing"):
    val storage = new InMemoryFileStorage
    val key = storedOrphan(storage)
    val handoffFailure = RuntimeException("handoff failed after fsync")
    for
      path <- freshPath
      opts = optsAt(path, storage).copy(beforeShipQueueHandoff = IO.raiseError(handoffFailure))
      (write, outcome) <- Runtime.create(opts).use { runtime =>
        val stand = Stand(runtime, storage)
        runtime.append(noteDraft("ana", "first")).attempt.product(stand.sweepLater)
      }
    yield
      assertEquals(write, Left(handoffFailure))
      assertEquals(outcome, Outcome.NotWriter)
      assertEquals(storage.storedKeys, List(key.path))

  private val everyMoment =
    Schedule(every = Duration.Zero, grace = Duration.Zero, checkEvery = 20.millis)

  test("a runtime given a schedule sweeps and deletes in the background"):
    val storage = new InMemoryFileStorage
    val kept = storedOrphan(storage)
    val orphan = storedOrphan(storage)
    for
      path <- freshPath
      opts = optsAt(path, storage)
      _ <- Runtime.create(opts).use(_.append(profileDraft("ana", kept.file)))
      swept = opts.copy(storedFileSweep = Right(everyMoment))
      _ <- Runtime.create(swept).use(_ => awaitAbsent(storage, orphan.path).timeout(10.seconds))
    yield assertEquals(storage.storedKeys, List(kept.path))

  private def seededOnS3(log: S3EventLog, storage: FileStorageBackend): IO[Unit] =
    freshPath.flatMap(path =>
      Runtime
        .create(
          onS3(optsAt(path, storage), log)
            .copy(s3LeaseConfig = Some(S3EventLogConfig(headCapacity = NoHeadCapacity)))
        )
        .use(runtime =>
          List("a", "b", "c").traverse_(name => runtime.append(noteDraft(name, name)))
        )
    )

  private def bootSweepingOnS3(
      log: S3EventLog,
      storage: InMemoryFileStorage,
      orphan: UploadKey,
      patience: FiniteDuration
  ): IO[Either[Throwable, Unit]] =
    freshPath.flatMap(path =>
      Runtime
        .create(onS3(optsAt(path, storage), log).copy(storedFileSweep = Right(everyMoment)))
        .use(_ => awaitAbsent(storage, orphan.path).timeout(patience).attempt)
    )

  test("a boot whose replay stops at a gap in the S3 log never sweeps"):
    val storage = new InMemoryFileStorage
    val orphan = storedOrphan(storage)
    for
      (log, s3) <- InMemoryS3Ops.fresh
      _ <- seededOnS3(log, storage)
      segments <- s3.list("").map(_.filter(_.contains("/seg-")))
      _ <- s3.deleteAll(List(segments(1)))
      waited <- bootSweepingOnS3(log, storage, orphan, patience = 1.second)
    yield
      assert(segments.size >= 3, s"seeding shipped one segment per append: $segments")
      assert(waited.isLeft, "the sweep stayed off")
      assertEquals(storage.storedKeys, List(orphan.path))

  test("a boot that replays the whole S3 log sweeps"):
    val storage = new InMemoryFileStorage
    val orphan = storedOrphan(storage)
    for
      (log, _) <- InMemoryS3Ops.fresh
      _ <- seededOnS3(log, storage)
      waited <- bootSweepingOnS3(log, storage, orphan, patience = 10.seconds)
    yield
      assert(waited.isRight, s"the sweep deleted the orphan: $waited")
      assertEquals(storage.storedKeys, Nil)

  test("a pass runs once a day by the wall clock, however often the loop wakes"):
    val storage = FlakyStorage()
    val clock = MovableClock(Instant.now())
    val daily = Schedule(every = 24.hours, grace = 1.hour, checkEvery = 10.millis)
    val listingsAfterWakes = IO.sleep(200.millis) *> IO(storage.listings.get)
    def advance(by: FiniteDuration): IO[Unit] = IO(clock.advanceBy(by)).void
    for
      path <- freshPath
      opts = RuntimeOptions[Unit, ClockPorts, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(ClockPorts(clock)),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        dbPath = path,
        entities = List(profileDef),
        ports = (),
        startJobWorker = false,
        fileStorage = Some(storage),
        storedFileSweep = Right(daily)
      )
      listings <- Runtime.create(opts).use { _ =>
        for
          beforeADay <- advance(23.hours) *> listingsAfterWakes
          _ <- advance(1.hour) *> awaitListings(storage, 1).timeout(10.seconds)
          sameDay <- advance(23.hours) *> listingsAfterWakes
          _ <- advance(1.hour) *> awaitListings(storage, 2).timeout(10.seconds)
          afterTwoDays <- listingsAfterWakes
        yield (beforeADay, sameDay, afterTwoDays)
      }
    yield assertEquals(listings, (0, 1, 2))

  test("an app with no file field never lists its storage"):
    val storage = FlakyStorage()
    val memoDef = EntityDef[Json](
      name = EntityName("memo"),
      fields = Map("text" -> FieldDef.Str(required = true))
    )
    for
      path <- freshPath
      opts = optsAt(path, storage).copy(storedFileSweep = Right(everyMoment))
      withoutFileField <- Runtime
        .create(opts.copy(entities = List(memoDef), handlers = Nil))
        .use(_ => IO.sleep(300.millis) *> IO(storage.listings.get))
      otherPath <- freshPath
      withFileField <- Runtime
        .create(opts.copy(dbPath = otherPath))
        .use(_ => awaitListings(storage, 1).timeout(10.seconds).attempt)
    yield
      assertEquals(withoutFileField, 0)
      assert(withFileField.isRight, s"an app with a file field lists its storage: $withFileField")

  test("only a storage that holds this app's files alone is swept"):
    val publicPrefix = LocalFileStorage.DefaultPublicPrefix
    val bucket = (prefix: String) =>
      FileStorageEnv.S3(S3FileStorageConfig(bucket = "files", keyPrefix = prefix), "us-east-1")
    assertEquals(StoredFileSweep.scheduleFor(bucket("app-1")), Right(Schedule.daily))
    assertEquals(StoredFileSweep.scheduleFor(bucket(" / ")), Left(Disabled.UnprefixedBucket))
    assertEquals(
      StoredFileSweep.scheduleFor(FileStorageEnv.LocalDisk(Path.of("/srv/app-1"), publicPrefix)),
      Right(Schedule.daily)
    )
    assertEquals(
      StoredFileSweep.scheduleFor(FileStorageEnv.TempDirFallback(Path.of("/tmp"), publicPrefix)),
      Left(Disabled.SharedTempDirectory)
    )
