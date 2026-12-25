package marcel.test

import java.time.Instant

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.effects.{
  NonIdempotentWriteEffect,
  Clock,
  CommandPortRegistry,
  EffectCtx,
  EffectHandler,
  EffectHandlerRegistry,
  FileStorageBackend,
  FrameworkEffects,
  IdempotentWriteEffect,
  InMemoryFileStorage,
  PortFailure,
  ReconciliationRequired,
  TerminalFailure
}
import marcel.effects.FileStorageBackend.{WriteError, WriteMode}
import marcel.jobs.*
import munit.CatsEffectSuite
import org.http4s.MediaType

import java.nio.file.Files as JFiles
import java.util.concurrent.Semaphore as JSemaphore
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.concurrent.duration.*

class RuntimeFileUploadSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val profileName = EntityName("profile")
  private val counterName = EntityName("counter")

  private val profileDef = EntityDef[Json](
    name = profileName,
    fields = Map(
      "name" -> FieldDef.Str(required = true),
      "avatar" -> FieldDef.File(required = false)
    ),
    uniqueness = List(UniqueKey(List("name")))
  )
  private val counterDef = EntityDef[Json](
    name = counterName,
    fields = Map("value" -> FieldDef.Num(required = true, kind = NumberKind.Decimal))
  )

  final case class AvatarArgs(name: String, picture: FileContent, counter: String)
      derives MarcelCodec

  private object AvatarSpec extends CommandSpec[Any, Unit, AvatarArgs, Unit]:
    override val name: CommandName = CommandName("set_avatar")
    def access: AccessRule[Any, Unit, AvatarArgs, Unit] = AccessRule.public[Any, AvatarArgs]
    def validate(args: AvatarArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: AvatarArgs, db: TypedDb[Any]) = Nil

  class AvatarHandler(
      pictureOf: (AvatarArgs, Int) => FileContent = (args, _) => args.picture,
      roundStarted: Option[JSemaphore] = None,
      proceed: Option[JSemaphore] = None
  ) extends CommandHandler[Any, Unit, Unit, AvatarArgs, Unit](AvatarSpec):
    val runs = new AtomicInteger(0)
    def handle(args: AvatarArgs, proof: Unit, ports: Unit)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val value = counterValue(db.rawDb, Ref(args.counter))
      roundStarted.foreach(_.release())
      proceed.foreach(_.acquire())
      val avatar = StoredFileRef.upload(pictureOf(args, value))
      Right(List(avatar.draft, profileDraft(args.name, avatar.file)))

  private object ScheduledAvatarSpec extends CommandSpec[Any, Unit, AvatarArgs, Unit]:
    override val name: CommandName = CommandName("schedule_avatar")
    def access: AccessRule[Any, Unit, AvatarArgs, Unit] = AccessRule.public[Any, AvatarArgs]
    def validate(args: AvatarArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: AvatarArgs, db: TypedDb[Any]) = Nil

  private object ScheduledAvatarHandler
      extends CommandHandler[Any, Unit, Unit, AvatarArgs, Unit](ScheduledAvatarSpec):
    def handle(args: AvatarArgs, proof: Unit, ports: Unit)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val avatar = StoredFileRef.upload(args.picture)
      Right(
        List(
          EventDraft.DelayedEmissionAfter(
            List(avatar.draft, profileDraft(args.name, avatar.file)),
            delayMs = 1000L
          )
        )
      )

  final case class AvatarJob(name: String, picture: FileContent) derives MarcelCodec

  private object AvatarJobHandler extends SingleStepJobHandler[Any, Unit, AvatarJob]("AvatarJob"):
    def handle(job: AvatarJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      val avatar = StoredFileRef.upload(job.picture)
      Right(List(avatar.draft, profileDraft(job.name, avatar.file)))

  private object FailingAvatarJobHandler
      extends SingleStepJobHandler[Any, Unit, AvatarJob]("FailingAvatarJob"):
    def handle(job: AvatarJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      val avatar = StoredFileRef.upload(job.picture)
      Left(
        JobError.Permanent(
          "the avatar could not be approved",
          events = List(avatar.draft, profileDraft(job.name, avatar.file))
        )
      )

  private val picture = FileContent("ana.png", Some("image/png"), Vector[Byte](1, 2, 3))

  // A watched write probes the writer lock with an empty append.
  private final class CountingStorage(failFirst: Int = 0) extends ForwardingFileStorage:
    private val watched = new AtomicReference[Option[Runtime[IO, Unit, Unit, Unit]]](None)
    val puts = new AtomicInteger(0)
    val putsUnderWriterLock = new AtomicInteger(0)
    def watch(rt: Runtime[IO, Unit, Unit, Unit]): IO[Unit] = IO(watched.set(Some(rt)))
    override private[marcel] def put_!(
        file: StoredFileRef,
        bytes: Array[Byte],
        contentType: Option[MediaType],
        mode: WriteMode
    )(using IdempotentWriteEffect): Either[PortFailure[WriteError], Unit] =
      watched.get.foreach { rt =>
        val probe = rt.appendBatch(Nil).timeout(2.seconds).attempt
        putsUnderWriterLock.addAndGet(
          if probe.unsafeRunSync()(using munitIORuntime).isRight then 0 else 1
        )
      }
      if puts.incrementAndGet() <= failFirst then Left(PortFailure.NotSent("offline"))
      else files.put_!(file, bytes, contentType, mode)

  private def profileDraft(name: String, avatar: StoredFileRef): EventDraft =
    EventDraft.EntityCreated(
      profileName,
      Map("name" -> name.asJson, "avatar" -> avatar.asJson)
    )

  private def counterValue(db: RawDb, ref: Ref): Int =
    db.get(counterName)
      .flatMap(_.get(ref))
      .flatMap(_.get("value"))
      .flatMap(_.asNumber)
      .flatMap(_.toInt)
      .getOrElse(0)

  private def counterDraft(ref: Ref, value: Int): EventDraft =
    EventDraft.FieldUpdated(counterName, ref, Map("value" -> Json.fromInt(value)), None)

  private def freshOpts(
      handlers: List[CommandHandler[?, Unit, Unit, ?, ?]],
      storage: Option[FileStorageBackend]
  ): IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempDirectory("runtime-file-upload-spec-").resolve("app.db")).map { path =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = path,
        entities = List(profileDef, counterDef),
        ports = (),
        handlers = handlers,
        fileStorage = storage
      )
    }

  private def createCounter(rt: Runtime[IO, Unit, Unit, Unit]): IO[Ref] =
    rt.append(EventDraft.EntityCreated(counterName, Map("value" -> Json.fromInt(0)))).map {
      case created: Event.EntityCreated => created.ref
      case other => fail(s"expected EntityCreated, got $other")
    }

  private def avatars(db: RawDb): Map[String, String] =
    db.getOrElse(profileName, Map.empty)
      .values
      .toList
      .flatMap { row =>
        for
          name <- row.get("name").flatMap(_.asString)
          avatar <- row.get("avatar").flatMap(_.asString)
        yield name -> avatar
      }
      .toMap

  private def rejectionCodes(result: Either[Throwable, ?]): List[String] = result match
    case Left(rejected: CommandRejectedError) => rejected.errors.map(OperationError.code(_))
    case other => fail(s"expected a command rejection, got $other")

  private def eventsAt(opts: RuntimeOptions[?, ?, ?]): IO[List[Event]] =
    EventStore.open(opts.dbPath).use(_.readAll)

  test("an upload is written off the writer lock and the entity commits its framework key"):
    val storage = new CountingStorage
    val handler = new AvatarHandler()
    for
      opts <- freshOpts(List(handler), Some(storage))
      committed <- Runtime.create(opts).use { rt =>
        for
          _ <- storage.watch(rt)
          counter <- createCounter(rt)
          _ <- rt.invoke(
            handler,
            AvatarArgs("ana", picture, counter.value),
            clientReqId = ClientReqId("a")
          )
          db <- rt.state
        yield avatars(db)
      }
      events <- eventsAt(opts)
    yield
      val key = committed.getOrElse("ana", fail(s"no avatar committed: $committed"))
      assert(key.startsWith("marcel-uploads/") && key.endsWith(".png"), key)
      assertEquals(storage.bytesOf(fileAt(key)), Some(picture.bytes))
      assertEquals((storage.puts.get(), storage.putsUnderWriterLock.get()), (1, 0))
      val created = events.collect {
        case created: Event.EntityCreated if created.entity == profileName => created
      }
      assertEquals(created.map(_.data.get("avatar")), List(Some(Json.fromString(key))))

  test("a writer rejection after the upload commits nothing and leaves the file unreferenced"):
    val storage = new InMemoryFileStorage
    val handler = new AvatarHandler()
    for
      opts <- freshOpts(List(handler), Some(storage))
      outcome <- Runtime.create(opts).use { rt =>
        for
          counter <- createCounter(rt)
          _ <- rt.append(EventDraft.EntityCreated(profileName, Map("name" -> "ana".asJson)))
          result <- rt
            .invoke(
              handler,
              AvatarArgs("ana", picture, counter.value),
              clientReqId = ClientReqId("b")
            )
            .attempt
          db <- rt.state
        yield (result, avatars(db))
      }
    yield
      val (result, committed) = outcome
      assertEquals(rejectionCodes(result), List(FrameworkErrors.UniquenessViolation))
      assertEquals(committed, Map.empty)
      assertEquals(storage.storedKeys.size, 1, "the written file stays, referenced by nothing")

  test("a write that fails three times rejects with FILE_UPLOAD_FAILED and appends nothing"):
    val storage = new CountingStorage(failFirst = Int.MaxValue)
    val handler = new AvatarHandler()
    for
      opts <- freshOpts(List(handler), Some(storage))
      result <- Runtime.create(opts).use { rt =>
        createCounter(rt).flatMap(counter =>
          rt.invoke(
            handler,
            AvatarArgs("ana", picture, counter.value),
            clientReqId = ClientReqId("c")
          ).attempt
        )
      }
      events <- eventsAt(opts)
    yield
      assertEquals(rejectionCodes(result), List(FrameworkErrors.FileUploadFailed))
      assertEquals(storage.puts.get(), 3)
      assertEquals(events.map(_.getClass.getSimpleName), List("EntityCreated"))

  test("a command upload without file storage lands on the incident ring as a defect"):
    val handler = new AvatarHandler()
    for
      opts <- freshOpts(List(handler), None)
      outcome <- Runtime.create(opts).use { rt =>
        for
          counter <- createCounter(rt)
          result <- rt
            .invoke(
              handler,
              AvatarArgs("ana", picture, counter.value),
              clientReqId = ClientReqId("no-storage")
            )
            .attempt
        yield (result, rt.incidents.since(0L)._2)
      }
    yield
      val (result, incidents) = outcome
      assertEquals(rejectionCodes(result), List(FrameworkErrors.FileStorageMissing))
      assertEquals(
        incidents.map(incident => (incident.kind, incident.name, incident.message)),
        List(
          ("defect", "set_avatar", "FILE_STORAGE_MISSING: this app has no file storage configured")
        )
      )

  test("a re-evaluation after a conflict rewrites its own key instead of adding a file"):
    val storage = new InMemoryFileStorage
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val handler = new AvatarHandler(roundStarted = Some(roundStarted), proceed = Some(proceed))
    for
      opts <- freshOpts(List(handler), Some(storage))
      committed <- Runtime.create(opts).use { rt =>
        for
          counter <- createCounter(rt)
          fiber <- rt
            .invoke(
              handler,
              AvatarArgs("ana", picture, counter.value),
              clientReqId = ClientReqId("d")
            )
            .start
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(List(counterDraft(counter, 1)))
          _ <- IO(proceed.release())
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield avatars(db)
      }
    yield
      assertEquals(handler.runs.get(), 2)
      assertEquals(storage.storedKeys, committed.values.toList)

  test("a re-evaluation whose upload changes type commits a key with the new extension"):
    val storage = new InMemoryFileStorage
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val jpeg = FileContent("ana.jpg", Some("image/jpeg"), Vector[Byte](9))
    val handler = new AvatarHandler(
      pictureOf = (args, value) => if value == 0 then jpeg else args.picture,
      roundStarted = Some(roundStarted),
      proceed = Some(proceed)
    )
    for
      opts <- freshOpts(List(handler), Some(storage))
      committed <- Runtime.create(opts).use { rt =>
        for
          counter <- createCounter(rt)
          fiber <- rt
            .invoke(
              handler,
              AvatarArgs("ana", picture, counter.value),
              clientReqId = ClientReqId("d2")
            )
            .start
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(List(counterDraft(counter, 1)))
          _ <- IO(proceed.release())
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield avatars(db)
      }
    yield
      val key = committed.getOrElse("ana", fail(s"no avatar committed: $committed"))
      assert(key.endsWith(".png"), key)
      assertEquals(storage.bytesOf(fileAt(key)), Some(picture.bytes))
      assertEquals(storage.storedKeys.size, 2, "the discarded round's .jpg stays unreferenced")

  private def runFullyLocked(
      handler: AvatarHandler,
      storage: CountingStorage,
      roundStarted: JSemaphore,
      proceed: JSemaphore,
      lockedRounds: Int
  ): IO[(Either[Throwable, List[Event]], Map[String, String])] =
    for
      opts <- freshOpts(List(handler), Some(storage))
      outcome <- Runtime.create(opts).use { rt =>
        for
          _ <- storage.watch(rt)
          counter <- createCounter(rt)
          fiber <- rt
            .invoke(
              handler,
              AvatarArgs("ana", picture, counter.value),
              clientReqId = ClientReqId("e")
            )
            .attempt
            .start
          _ <- (1 to Runtime.MaxOptimisticRounds).toList.traverse_ { value =>
            for
              _ <- IO.blocking(roundStarted.acquire())
              _ <- rt.appendBatch(List(counterDraft(counter, value)))
              _ <- IO(proceed.release())
            yield ()
          }
          _ <- (1 to lockedRounds).toList
            .traverse_(_ => IO.blocking(roundStarted.acquire()) *> IO(proceed.release()))
          result <- fiber.joinWithNever
          db <- rt.state
        yield (result, avatars(db))
      }
    yield outcome

  test("the fully-locked run reuses the file an optimistic round wrote with the same bytes"):
    val storage = new CountingStorage
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val handler = new AvatarHandler(roundStarted = Some(roundStarted), proceed = Some(proceed))
    runFullyLocked(handler, storage, roundStarted, proceed, lockedRounds = 1).map {
      (result, committed) =>
        assert(result.isRight, result.toString)
        assertEquals(handler.runs.get(), Runtime.MaxOptimisticRounds + 1)
        assertEquals(storage.puts.get(), 1, "rounds that declare the same bytes write them once")
        assertEquals(storage.putsUnderWriterLock.get(), 0)
        assertEquals(storage.storedKeys, committed.values.toList)
        assertEquals(storage.bytesOf(fileAt(committed("ana"))), Some(picture.bytes))
    }

  test("the fully-locked run writes state-dependent bytes off the lock and runs again"):
    val storage = new CountingStorage
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val handler = new AvatarHandler(
      pictureOf = (args, value) => args.picture.copy(bytes = Vector(value.toByte)),
      roundStarted = Some(roundStarted),
      proceed = Some(proceed)
    )
    runFullyLocked(handler, storage, roundStarted, proceed, lockedRounds = 2).map {
      (result, committed) =>
        assert(result.isRight, result.toString)
        assertEquals(handler.runs.get(), Runtime.MaxOptimisticRounds + 2)
        assertEquals(
          storage.puts.get(),
          Runtime.MaxOptimisticRounds + 1,
          "one write per optimistic round and one between the locked runs"
        )
        assertEquals(storage.putsUnderWriterLock.get(), 0)
        assertEquals(storage.storedKeys, committed.values.toList)
        assertEquals(
          storage.bytesOf(fileAt(committed("ana"))),
          Some(Vector(Runtime.MaxOptimisticRounds.toByte))
        )
    }

  test("a declaration kept from a committed command is refused and its file stays unchanged"):
    val storage = new InMemoryFileStorage
    val kept = new java.util.concurrent.atomic.AtomicReference[Option[FileUpload]](None)
    val reusing = new AvatarHandler():
      override def handle(args: AvatarArgs, proof: Unit, ports: Unit)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        val avatar = kept.get.getOrElse(StoredFileRef.upload(args.picture))
        kept.set(Some(avatar))
        Right(List(avatar.draft, profileDraft(args.name, avatar.file)))
    for
      opts <- freshOpts(List(reusing), Some(storage))
      outcome <- Runtime.create(opts).use { rt =>
        for
          _ <- rt.invoke(reusing, AvatarArgs("ana", picture, "-"), clientReqId = ClientReqId("k1"))
          second <- rt
            .invoke(reusing, AvatarArgs("bia", picture, "-"), clientReqId = ClientReqId("k2"))
            .attempt
          db <- rt.state
        yield (second, avatars(db))
      }
    yield
      val (second, committed) = outcome
      assertEquals(rejectionCodes(second), List(FrameworkErrors.FileUploadNotPerformed))
      assertEquals(committed.keySet, Set("ana"))
      assertEquals(storage.storedKeys, List(committed("ana")))
      assertEquals(storage.bytesOf(fileAt(committed("ana"))), Some(picture.bytes))

  test("a batch that stores a declared file without its upload draft is refused"):
    val storage = new InMemoryFileStorage
    val handler = new AvatarHandler():
      override def handle(args: AvatarArgs, proof: Unit, ports: Unit)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        Right(List(profileDraft(args.name, StoredFileRef.upload(args.picture).file)))
    for
      opts <- freshOpts(List(handler), Some(storage))
      outcome <- Runtime.create(opts).use { rt =>
        for
          result <- rt
            .invoke(handler, AvatarArgs("ana", picture, "-"), clientReqId = ClientReqId("n"))
            .attempt
          db <- rt.state
        yield (result, avatars(db))
      }
    yield
      val (result, committed) = outcome
      assertEquals(rejectionCodes(result), List(FrameworkErrors.FileUploadNotPerformed))
      assertEquals(committed, Map.empty)
      assertEquals(storage.storedKeys, Nil)

  test("an upload declared inside a scheduled batch is refused when it is scheduled"):
    val storage = new InMemoryFileStorage
    for
      opts <- freshOpts(List(ScheduledAvatarHandler), Some(storage))
      result <- Runtime.create(opts).use { rt =>
        rt.invoke(
          ScheduledAvatarHandler,
          AvatarArgs("ana", picture, "-"),
          clientReqId = ClientReqId("f")
        ).attempt
      }
    yield
      assertEquals(rejectionCodes(result), List(FrameworkErrors.FileUploadNotPerformed))
      assertEquals(storage.storedKeys, Nil)

  private def runAvatarJob(
      storage: CountingStorage,
      handler: SingleStepJobHandler[Any, Unit, AvatarJob] = AvatarJobHandler
  ): IO[(TrackedJob, Map[String, String])] =
    for
      opts <- freshOpts(Nil, Some(storage))
      outcome <- Runtime.create(opts).use { rt =>
        val worker = new JobWorker[Unit](
          runtime = rt,
          handlers = Map(handler.jobType -> handler),
          ports = (),
          clock = IO.pure(Instant.ofEpochMilli(1000L))
        )
        for
          _ <- storage.watch(rt)
          _ <- rt.append(
            EventDraft.JobRequested(
              jobType = handler.jobType,
              payload = AvatarJob("ana", picture).asJson,
              context = Nil,
              runAt = Instant.ofEpochMilli(1000L),
              groupKey = "avatar"
            )
          )
          _ <- worker.tick
          db <- rt.state
        yield
          val jobs = db
            .getOrElse(EntityName("trackedJob"), Map.empty)
            .values
            .toList
            .flatMap(row => TrackedJobCodec.decodeFromMap(row).toOption)
          (jobs.headOption.getOrElse(fail("no tracked job")), avatars(db))
      }
    yield outcome

  test("a job uploads the file it declares off the writer lock before its outcome commits"):
    val storage = new CountingStorage
    runAvatarJob(storage).map { (job, committed) =>
      assert(job.status.isInstanceOf[JobStatus.Succeeded], job.status.toString)
      val key = committed.getOrElse("ana", fail(s"no avatar committed: $committed"))
      assertEquals(storage.bytesOf(fileAt(key)), Some(picture.bytes))
      assertEquals((storage.puts.get(), storage.putsUnderWriterLock.get()), (1, 0))
    }

  test("a job whose upload fails is retried and commits nothing"):
    runAvatarJob(CountingStorage(failFirst = Int.MaxValue)).map { (job, committed) =>
      assert(job.status.isInstanceOf[JobStatus.Retrying], job.status.toString)
      assert(
        job.attempts.lastOption.exists(_.toString.contains(FrameworkErrors.FileUploadFailed)),
        job.attempts.toString
      )
      assertEquals(committed, Map.empty)
    }

  test("a job failure uploads the file its compensation events declare"):
    val storage = new CountingStorage
    runAvatarJob(storage, FailingAvatarJobHandler).map { (job, committed) =>
      assert(job.status.isInstanceOf[JobStatus.Failed], job.status.toString)
      val key = committed.getOrElse("ana", fail(s"no compensation committed: $committed"))
      assertEquals(storage.bytesOf(fileAt(key)), Some(picture.bytes))
    }

  test("a job failure whose upload fails is retried instead of losing its events"):
    runAvatarJob(CountingStorage(failFirst = Int.MaxValue), FailingAvatarJobHandler).map {
      (job, committed) =>
        assert(job.status.isInstanceOf[JobStatus.Retrying], job.status.toString)
        assert(
          job.attempts.lastOption.exists(_.toString.contains(FrameworkErrors.FileUploadFailed)),
          job.attempts.toString
        )
        assertEquals(committed, Map.empty)
    }

  private object TerminalUploadJobHandler
      extends SingleStepJobHandler[Any, Unit, AvatarJob]("TerminalUploadJob"):
    def handle(job: AvatarJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      val avatar = StoredFileRef.upload(job.picture)
      Left(
        JobError.Permanent(
          "rejected",
          events = List(avatar.draft, profileDraft(job.name, avatar.file))
        )
      )
    override def terminalFailureDrafts(job: AvatarJob, ctx: JobCtx, error: JobError, at: Instant)(
        using db: TypedDb[Any]
    ): List[EventDraft] =
      val receipt = StoredFileRef.upload(job.picture)
      List(receipt.draft, profileDraft(s"${job.name}-receipt", receipt.file))

  test("an upload in a terminal-failure hook is refused and the run's compensation commits"):
    val storage = new CountingStorage
    runAvatarJob(storage, TerminalUploadJobHandler).map { (job, committed) =>
      assert(job.status.isInstanceOf[JobStatus.Failed], job.status.toString)
      assertEquals(committed.keySet, Set("ana"))
      assertEquals(storage.storedKeys, List(committed("ana")))
    }

  test("a job whose app has no file storage fails for good instead of retrying"):
    for
      opts <- freshOpts(Nil, None)
      job <- Runtime.create(opts).use { rt =>
        val worker = new JobWorker[Unit](
          runtime = rt,
          handlers = Map(AvatarJobHandler.jobType -> AvatarJobHandler),
          ports = (),
          clock = IO.pure(Instant.ofEpochMilli(1000L))
        )
        for
          _ <- rt.append(
            EventDraft.JobRequested(
              jobType = AvatarJobHandler.jobType,
              payload = AvatarJob("ana", picture).asJson,
              context = Nil,
              runAt = Instant.ofEpochMilli(1000L),
              groupKey = "avatar"
            )
          )
          _ <- worker.tick
          db <- rt.state
        yield db
          .getOrElse(EntityName("trackedJob"), Map.empty)
          .values
          .flatMap(row => TrackedJobCodec.decodeFromMap(row).toOption)
          .headOption
          .getOrElse(fail("no tracked job"))
      }
    yield
      assert(job.status.isInstanceOf[JobStatus.Failed], job.status.toString)
      assert(
        job.attempts.lastOption.exists(_.toString.contains(FrameworkErrors.FileStorageMissing)),
        job.attempts.toString
      )

  case class ReceiptRequested(name: String) extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[ReceiptRequested] =
    EffectRequested.captured[ReceiptRequested](EffectDeliveryMode.ProviderIdempotent)

  private object ReceiptEffectHandler
      extends EffectHandler[Any, Unit, ReceiptRequested, TestRefusal]:
    def callProvider(req: ReceiptRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      Right { _ =>
        val receipt = StoredFileRef.upload(picture)
        List(receipt.draft, profileDraft(req.name, receipt.file))
      }
    def onTerminalFailure(
        req: ReceiptRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: ReceiptRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  private def completeReceipt(storage: CountingStorage): IO[Map[String, String]] =
    for
      base <- freshOpts(Nil, Some(storage))
      opts = base.copy(effectHandlers = List(ReceiptEffectHandler), startJobWorker = false)
      committed <- Runtime.create(opts).use { rt =>
        val worker = new JobWorker[Unit](
          runtime = rt,
          handlers = Map(
            BuiltInJobTypes.EffectExecution -> new EffectExecutionJobHandler[Unit](
              EffectHandlerRegistry(List(ReceiptEffectHandler), FrameworkEffects.none),
              marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
            )
          ),
          ports = (),
          clock = IO.realTimeInstant
        )
        for
          _ <- storage.watch(rt)
          _ <- rt.appendInternalWithDrafts(
            Nil,
            List(EffectRequested.toDraft(ReceiptRequested("ana"))),
            principal = JobPrincipal.anonymous
          )
          _ <- worker.tick
          db <- rt.state
        yield avatars(db)
      }
    yield committed

  test("a tracked effect's completion uploads its file off the writer lock before it commits"):
    val storage = new CountingStorage
    completeReceipt(storage).map { committed =>
      val key = committed.getOrElse("ana", fail(s"no receipt committed: $committed"))
      assertEquals(storage.bytesOf(fileAt(key)), Some(picture.bytes))
      assertEquals((storage.puts.get(), storage.putsUnderWriterLock.get()), (1, 0))
    }

  test("a tracked effect's completion retries a failed write instead of losing its change"):
    val storage = new CountingStorage(failFirst = 1)
    completeReceipt(storage).map { committed =>
      val key = committed.getOrElse("ana", fail(s"no receipt committed: $committed"))
      assertEquals(storage.bytesOf(fileAt(key)), Some(picture.bytes))
      assertEquals(storage.puts.get(), 2)
    }
