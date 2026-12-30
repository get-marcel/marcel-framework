package marcel.test

import java.time.Instant
import scala.math.Ordering.Implicits.infixOrderingOps

import cats.effect.{Deferred, IO}
import cats.effect.std.Queue
import cats.syntax.traverse.*
import io.circe.Encoder
import io.circe.syntax.*
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, Shipper}
import marcel.server.*
import marcel.effects.{
  CommandPortRegistry,
  ConvergentWriteEffect,
  IdempotentWriteEffect,
  MovableClock,
  NonIdempotentWriteEffect,
  ReadEffect,
  RetryPolicy
}
import marcel.events.*
import marcel.jobs.*
import marcel.effects.Clock
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.time.DayOfWeek
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong, AtomicReference}
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

class JobWorkerSpec extends CatsEffectSuite:

  case class ReportJob(reportId: String, user: Ref) derives MarcelCodec
  case class GeneratedReport(
      id: RefTo[GeneratedReport],
      createdAt: Instant,
      updatedAt: Instant,
      reportId: String
  ) extends Entity[GeneratedReport] derives MarcelCodec, MarcelEntity
  case class NewGeneratedReport(reportId: String) derives MarcelCodec
  case class GenerateReportJob(reportId: String, report: RefTo[GeneratedReport])
      extends JobRequested derives MarcelCodec
  given JobRequestedMeta[GenerateReportJob] = JobRequested.captured[GenerateReportJob]
  case class GenerateReportRequested(reportId: String, report: RefTo[GeneratedReport])
      extends AppEvent derives MarcelCodec
  given AppEventMeta[GenerateReportRequested] = AppEvent.derived[GenerateReportRequested]
  case class RefreshReportJob(reportId: String) extends JobRequested derives MarcelCodec
  given JobRequestedMeta[RefreshReportJob] = JobRequested.latest[RefreshReportJob]
  case class SnapshotReportJob(reportId: String) extends JobRequested derives MarcelCodec
  case class SnapshotReport(reportsSeen: Int) derives MarcelCodec
  given JobRequestedMeta[SnapshotReportJob] =
    JobRequested.materialized[SnapshotReportJob, SnapshotReport]()
  case class FinalizeReportRequested(reportId: String) extends AppEvent derives MarcelCodec
  given AppEventMeta[FinalizeReportRequested] = AppEvent.derived[FinalizeReportRequested]
  case class RequestReportCommand(reportId: String) derives MarcelCodec
  case class ScheduledParent(id: RefTo[ScheduledParent], createdAt: Instant, updatedAt: Instant)
      extends Entity[ScheduledParent] derives MarcelCodec, MarcelEntity
  case class NewScheduledParent() derives MarcelCodec
  case class ScheduledChild(
      id: RefTo[ScheduledChild],
      createdAt: Instant,
      updatedAt: Instant,
      parentId: RefTo[ScheduledParent]
  ) extends Entity[ScheduledChild] derives MarcelCodec, MarcelEntity:
    def parent(using db: TypedDb[Any]): Option[ScheduledParent] = parentId.resolve
  case class NewScheduledChild(parentId: RefTo[ScheduledParent]) derives MarcelCodec

  class ProgrammableHandler(
      outcomes: List[Either[JobError, List[EventDraft]]],
      override val retryPolicy: RetryPolicy = RetryPolicy.default
  ) extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    val callCount = new AtomicInteger(0)
    val keys = new AtomicReference[List[Option[String]]](Nil)
    val contextKeys = new AtomicReference[List[String]](Nil)

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      keys.updateAndGet(cap.idempotencyKey :: _): Unit
      contextKeys.updateAndGet(ctx.idempotencyKey :: _): Unit
      val i = callCount.getAndIncrement()
      if i < outcomes.size then outcomes(i) else outcomes.last

  final class CrashWindowPort:
    val reads = new AtomicInteger(0)
    val charges = new AtomicInteger(0)

    def read_!()(using ReadEffect): Unit =
      reads.incrementAndGet(): Unit

    def charge_!()(using NonIdempotentWriteEffect): Unit =
      charges.incrementAndGet(): Unit

  final class CrashWindowHandler(port: CrashWindowPort)
      extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    val calls = new AtomicInteger(0)

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      calls.incrementAndGet(): Unit
      port.read_!()
      Right(Nil)

  class RefusingCronHandler
      extends SingleStepJobHandler[Any, Unit, CronExecution](CronExecution.jobType):
    override def retryPolicy: RetryPolicy = RetryPolicy.none

    def handle(job: CronExecution, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      Left(JobError.Permanent("cron refused"))

  class StartedDraftThrowingHandler(
      thrown: () => Throwable = () => new RuntimeException("started hook failed")
  ) extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    override def startedDrafts(job: ReportJob, ctx: JobCtx)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      throw thrown()

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      Right(Nil)

  class SucceededDraftThrowingHandler
      extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      Right(Nil)

    override def succeededDrafts(job: ReportJob, ctx: JobCtx, finishedAt: Instant)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      throw new RuntimeException("succeeded hook failed")

  class FailedDraftThrowingHandler extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      Left(JobError.Permanent("handler failed"))

    override def failedDrafts(
        job: ReportJob,
        ctx: JobCtx,
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant]
    )(using db: TypedDb[Any]): List[EventDraft] =
      throw new RuntimeException("failed hook failed")

  class BlockingSuccessHandler(
      started: CountDownLatch,
      release: CountDownLatch,
      readWholeDb: Boolean = false,
      readTrackedJob: Boolean = false
  ) extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    val callCount = new AtomicInteger(0)

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      callCount.incrementAndGet()
      if readWholeDb then
        val _ = db.rawDb.keySet
      if readTrackedJob then
        val _ = db.rawDb.get(EntityName("trackedJob"))
      started.countDown()
      if !release.await(5L, TimeUnit.SECONDS) then
        Left(JobError.Permanent("test release timed out"))
      else
        Right(
          List(
            EventDraft
              .createEntity[GeneratedReport](NewGeneratedReport(reportId = job.reportId))
              .draft
          )
        )

  class BlockingFailureHandler(started: CountDownLatch, release: CountDownLatch)
      extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    val callCount = new AtomicInteger(0)

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      callCount.incrementAndGet()
      started.countDown()
      if !release.await(5L, TimeUnit.SECONDS) then
        Left(JobError.Permanent("test release timed out"))
      else Left(JobError.Permanent("stale handler failure"))

  class ReadSetReportHandler extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    val callCount = new AtomicInteger(0)

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      callCount.incrementAndGet(): Unit
      val observed = db.view[GeneratedReport].all.size
      Right(
        List(
          EventDraft
            .createEntity[GeneratedReport](NewGeneratedReport(s"${job.reportId}:seen-$observed"))
            .draft
        )
      )

  class TrackingBlockingHandler(started: CountDownLatch, release: CountDownLatch)
      extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    val callCount = new AtomicInteger(0)
    val active = new AtomicInteger(0)
    val maxActive = new AtomicInteger(0)

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      callCount.incrementAndGet()
      val nowActive = active.incrementAndGet()
      val _ = maxActive.updateAndGet(current => math.max(current, nowActive))
      started.countDown()
      try
        if !release.await(5L, TimeUnit.SECONDS) then
          Left(JobError.Permanent("test release timed out"))
        else Right(Nil)
      finally
        val _ = active.decrementAndGet()

  class GenerateReportJobHandler
      extends CapturedJobHandler[Any, Unit, GenerateReportJob, List[EventDraft]]:
    val seen = new AtomicInteger(0)

    def execute(job: GenerateReportJob, ctx: JobCtx, ports: Unit)(using
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      seen.incrementAndGet(): Unit
      Right(Nil)

    def onSucceeded(job: GenerateReportJob, ctx: JobCtx, result: List[EventDraft])(using
        db: TypedDb[Any]
    ): List[EventDraft] = result

    def onSkipped(job: GenerateReportJob, reason: String)(using db: TypedDb[Any]) = Nil

  class GenerateReportEventHandler
      extends EventHandler[Any, Unit, GenerateReportRequested]("generate_report"):
    val seen = new AtomicInteger(0)

    def handle(event: GenerateReportRequested, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      seen.incrementAndGet()
      Right(
        List(
          EventDraft
            .createEntity[GeneratedReport](NewGeneratedReport(reportId = event.reportId))
            .draft
        )
      )

  class ChainReportEventHandler
      extends EventHandler[Any, Unit, GenerateReportRequested]("chain_report"):
    val seen = new AtomicInteger(0)

    def handle(event: GenerateReportRequested, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      seen.incrementAndGet()
      Right(List(FinalizeReportRequested(event.reportId).produced))

  class FinalizeReportEventHandler
      extends EventHandler[Any, Unit, FinalizeReportRequested]("finalize_report"):
    val seen = new AtomicInteger(0)

    def handle(event: FinalizeReportRequested, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      seen.incrementAndGet()
      Right(
        List(
          EventDraft
            .createEntity[GeneratedReport](NewGeneratedReport(reportId = s"${event.reportId}:done"))
            .draft
        )
      )

  case class ParentDigestRequested(parent: RefTo[ScheduledParent]) extends AppEvent
      derives MarcelCodec
  given AppEventMeta[ParentDigestRequested] = AppEvent.derived[ParentDigestRequested]

  class ParentDigestEventHandler
      extends EventHandler[Any, Unit, ParentDigestRequested]("parent_digest"):
    val seenRefs = new java.util.concurrent.atomic.AtomicReference[List[String]](Nil)

    def handle(event: ParentDigestRequested, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      val _ = seenRefs.updateAndGet(event.parent.value :: _)
      Right(Nil)

  class RecordingKeyEventHandler(key: String, failFirst: Boolean)
      extends EventHandler[Any, Unit, GenerateReportRequested](key):
    val keys = new AtomicReference[List[String]](Nil)
    val capabilityKeys = new AtomicReference[List[Option[String]]](Nil)
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 1L)

    def handle(event: GenerateReportRequested, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      capabilityKeys.updateAndGet(cap.idempotencyKey :: _): Unit
      val seen = keys.updateAndGet(ctx.idempotencyKey :: _)
      if failFirst && seen.size == 1 then Left(JobError.Retryable("flaky")) else Right(Nil)

  class ThrowingJobHandler(thrown: () => Throwable = () => new IllegalStateException("boom"))
      extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)
    val callCount = new AtomicInteger(0)

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      callCount.incrementAndGet(): Unit
      db.view[GeneratedReport].all.size: Unit
      throw thrown()

  class KeyRecordingFailingEventHandler
      extends EventHandler[Any, Unit, GenerateReportRequested]("refuse_report"):
    override def retryPolicy: RetryPolicy = RetryPolicy.none
    val keys = new AtomicReference[List[String]](Nil)

    def handle(event: GenerateReportRequested, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      keys.updateAndGet(ctx.idempotencyKey :: _): Unit
      Left(JobError.Permanent("provider refused"))

  class SnapshotReportHandler
      extends MaterializedJobHandler[Any, Unit, SnapshotReportJob, SnapshotReport, Unit]:
    val sent = new AtomicReference[List[(Int, Option[String])]](Nil)

    def prepare(job: SnapshotReportJob)(using
        db: TypedDb[Any]
    ): Preparation[SnapshotReport, String] =
      Preparation.Ready(SnapshotReport(db.view[GeneratedReport].all.size))

    def execute(prepared: SnapshotReport, ctx: JobCtx, ports: Unit)(using
        cap: IdempotentWriteEffect
    ): Either[JobError, Unit] =
      sent.updateAndGet((prepared.reportsSeen, cap.idempotencyKey) :: _): Unit
      Left(JobError.Permanent("provider refused"))

    def onSucceeded(job: SnapshotReportJob, ctx: JobCtx, prepared: SnapshotReport, result: Unit)(
        using db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onSkipped(job: SnapshotReportJob, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      Nil

  class ThrowingEventHandler
      extends EventHandler[Any, Unit, GenerateReportRequested]("explode_on_report"):
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 1L)
    val callCount = new AtomicInteger(0)

    def handle(event: GenerateReportRequested, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      callCount.incrementAndGet(): Unit
      throw new IllegalStateException("boom")

  class KeyRecordingLatestHandler
      extends LatestJobHandler[Any, Unit, RefreshReportJob, String, Unit]:
    val keys = new AtomicReference[List[Option[String]]](Nil)
    override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 500L)

    def prepare(job: RefreshReportJob)(using db: TypedDb[Any]): Preparation[String, String] =
      Preparation.Ready(job.reportId)

    def execute(prepared: String, ctx: JobCtx, ports: Unit)(using
        write: ConvergentWriteEffect
    ): Either[JobError, Unit] =
      val seen = keys.updateAndGet(write.idempotencyKey :: _)
      if seen.size == 1 then Left(JobError.Retryable("flaky")) else Right(())

    def onSucceeded(job: RefreshReportJob, ctx: JobCtx, prepared: String, result: Unit)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onSkipped(job: RefreshReportJob, reason: String)(using db: TypedDb[Any]) = Nil

  object RequestReportSpec extends CommandSpec[Any, Unit, RequestReportCommand, Unit]:
    override val name: CommandName = CommandName("request_report")
    def access: AccessRule[Any, Unit, RequestReportCommand, Unit] =
      AccessRule.public[Any, RequestReportCommand]
    def validate(args: RequestReportCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
      Nil
    def optimisticHint(args: RequestReportCommand, db: TypedDb[Any]): List[EventDraft] = Nil

  object RequestReportHandler
      extends CommandHandler[Any, Unit, Unit, RequestReportCommand, Unit](RequestReportSpec):
    def handle(args: RequestReportCommand, proof: Unit, ports: Unit)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(
        List(
          GenerateReportRequested(args.reportId, RefTo[GeneratedReport]("report-ctx")).produced
        )
      )

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("job-worker-spec-", ".db")).map { path =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = ()
      )
    }

  private def fakeClock: IO[(AtomicLong, IO[Instant])] = IO {
    val ref = new AtomicLong(1000L)
    (ref, IO.delay(Instant.ofEpochMilli(ref.get())))
  }

  private def soleJob(state: RawDb): TrackedJob =
    val rows = state
      .getOrElse(EntityName("trackedJob"), Map.empty)
      .values
      .toList
      .flatMap(inst => TrackedJobCodec.decodeFromMap(inst).toOption)
    assertEquals(rows.size, 1, s"expected one TrackedJob row, got ${rows.size}")
    rows.head

  private def queuedRunTimes(state: RawDb): List[Instant] =
    jobs(state).filter(_.status == JobStatus.Queued).map(_.runAt)

  private def queuedRunTimesByKey(state: RawDb): Map[String, List[Instant]] =
    jobs(state).filter(_.status == JobStatus.Queued).groupMap(_.groupKey)(_.runAt)

  private def jobs(state: RawDb): List[TrackedJob] =
    state
      .getOrElse(EntityName("trackedJob"), Map.empty)
      .values
      .toList
      .flatMap(inst => TrackedJobCodec.decodeFromMap(inst).toOption)

  private def awaitJob(
      runtime: Runtime[IO, ?, ?, ?],
      predicate: TrackedJob => Boolean,
      remaining: Int = 50
  ): IO[TrackedJob] =
    runtime.state.map(soleJob).flatMap { job =>
      if predicate(job) then IO.pure(job)
      else if remaining <= 0 then
        IO.raiseError(new RuntimeException(s"job did not reach expected state: $job"))
      else IO.sleep(20.millis) *> awaitJob(runtime, predicate, remaining - 1)
    }

  // A late heartbeat ends renewal, so leave slack for a paused runner.
  private val StallTolerantLeaseMs = 10_000L

  private def awaitState(
      runtime: Runtime[IO, ?, ?, ?],
      predicate: RawDb => Boolean,
      remaining: Int = 50
  ): IO[RawDb] =
    runtime.state.flatMap { state =>
      if predicate(state) then IO.pure(state)
      else if remaining <= 0 then
        IO.raiseError(new RuntimeException(s"state did not reach expected shape: $state"))
      else IO.sleep(20.millis) *> awaitState(runtime, predicate, remaining - 1)
    }

  private def isSucceeded(job: TrackedJob): Boolean = job.status match
    case JobStatus.Succeeded(_) => true
    case _ => false

  private def isFailed(job: TrackedJob): Boolean = job.status match
    case JobStatus.Failed(_, _) => true
    case _ => false

  private def invalidGeneratedReportDraft: EventDraft =
    EventDraft.EntityCreated(EntityName("generatedReport"), Map.empty)

  private def awaitStopDraining(
      runtime: Runtime[IO, ?, ?, ?],
      remaining: Int = 1000
  ): IO[Unit] =
    runtime.append(invalidGeneratedReportDraft).attempt.flatMap {
      case Left(Runtime.StopDrainingException) => IO.unit
      case result if remaining <= 0 =>
        IO.raiseError(
          new RuntimeException(s"temporary stop admission did not close; last result=$result")
        )
      case _ => IO.cede *> awaitStopDraining(runtime, remaining - 1)
    }

  private def writeEvents(path: java.nio.file.Path, events: List[Event]): IO[Unit] =
    EventStore.open(path).use(_.append(events).void)

  test("runtime stop drain times out busy lanes, reopens, then becomes ready after outcome"):
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val handler = new BlockingSuccessHandler(started, release)
    for
      base <- freshOpts
      _ <- Runtime
        .create(
          base.copy(
            jobHandlers = List(handler),
            jobLeaseDuration = 2.seconds,
            jobWorkerParallelism = 1
          )
        )
        .use { runtime =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- runtime.append(
              EventDraft.JobRequested(
                jobType = "ReportJob",
                payload = ReportJob("drain", Ref("u-drain")).asJson,
                context = List(Ref("u-drain")),
                runAt = Instant.ofEpochMilli(now),
                groupKey = "u-drain"
              )
            )
            didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
            busy <- runtime.drainJobsForStop(50.millis, 1.second, Duration.Zero)
            _ <- IO(release.countDown())
            _ <- awaitJob(runtime, isSucceeded)
            ready <- runtime.drainJobsForStop(1.second, 1.second, Duration.Zero)
          yield
            assert(didStart)
            busy match
              case JobScheduling.DrainForStopResult.Busy(active) => assert(active >= 1)
              case other => fail(s"expected busy drain, got $other")
            ready match
              case JobScheduling.DrainForStopResult.Ready(None, _) => ()
              case other => fail(s"expected ready drain with no wake, got $other")
        }
    yield ()

  test("cancelling a stop drain reopens admission while an existing lane continues"):
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val handler = new BlockingSuccessHandler(started, release)
    for
      base <- freshOpts
      _ <- Runtime
        .create(
          base.copy(
            jobHandlers = List(handler),
            jobLeaseDuration = 2.seconds,
            jobWorkerParallelism = 1
          )
        )
        .use { runtime =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- runtime.append(
              EventDraft.JobRequested(
                jobType = "ReportJob",
                payload = ReportJob("cancel-drain", Ref("u-cancel-drain")).asJson,
                context = List(Ref("u-cancel-drain")),
                runAt = Instant.ofEpochMilli(now),
                groupKey = "u-cancel-drain"
              )
            )
            didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
            drain <- runtime.drainJobsForStop(5.seconds, 1.second, Duration.Zero).start
            _ <- awaitStopDraining(runtime)
            during <- runtime
              .append(
                EventDraft
                  .createEntity[GeneratedReport](
                    NewGeneratedReport(reportId = "during-drain")
                  )
                  .draft
              )
              .attempt
            _ <- drain.cancel
            after <- runtime
              .append(
                EventDraft
                  .createEntity[GeneratedReport](
                    NewGeneratedReport(reportId = "after-cancel")
                  )
                  .draft
              )
              .attempt
            _ <- IO(release.countDown())
            _ <- awaitJob(runtime, isSucceeded)
          yield
            assert(didStart)
            during match
              case Left(Runtime.StopDrainingException) => ()
              case other => fail(s"expected temporary STOPPING rejection, got $other")
            assert(after.isRight, s"cancellation must reopen admission, got $after")
        }
    yield ()

  test("a ready stop hold fences new writes"):
    val handler = new ProgrammableHandler(List(Right(Nil)))
    for
      base <- freshOpts
      _ <- Runtime
        .create(base.copy(jobHandlers = List(handler), startJobWorker = false))
        .use { runtime =>
          for
            now <- IO.realTime.map(_.toMillis)
            runAt = now + 1.hour.toMillis
            _ <- runtime.append(
              EventDraft.JobRequested(
                jobType = "ReportJob",
                payload = ReportJob("held", Ref("u-held")).asJson,
                context = List(Ref("u-held")),
                runAt = Instant.ofEpochMilli(runAt),
                groupKey = "u-held"
              )
            )
            drained <- runtime.drainJobsForStop(50.millis, 1.minute, Duration.Zero)
            overlapping <- runtime.drainJobsForStop(50.millis, 1.minute, Duration.Zero)
            blockedWrite <- runtime
              .append(
                EventDraft.JobRequested(
                  jobType = "ReportJob",
                  payload = ReportJob("new", Ref("u-new")).asJson,
                  context = List(Ref("u-new")),
                  runAt = Instant.ofEpochMilli(now),
                  groupKey = "u-new"
                )
              )
              .attempt
          yield
            drained match
              case JobScheduling.DrainForStopResult.Ready(Some(at), _) =>
                assertEquals(at, Instant.ofEpochMilli(runAt))

              case other => fail(s"expected ready drain, got $other")
            overlapping match
              case JobScheduling.DrainForStopResult.Busy(active) => assertEquals(active, 0)
              case other => fail(s"expected overlapping drain to fail closed as busy, got $other")
            blockedWrite match
              case Left(Runtime.StopDrainingException) => ()
              case other => fail(s"expected temporary STOPPING rejection, got $other")
        }
    yield ()

  test("an expired stop hold wakes already-ready work using the gate clock"):
    val handler = new ProgrammableHandler(List(Right(Nil)))
    for
      base <- freshOpts
      _ <- Runtime
        .create(base.copy(jobHandlers = List(handler), startJobWorker = false))
        .use { runtime =>
          for
            (clockRef, clockIo) <- fakeClock
            gate <- JobDrainGate.create(clockIo)
            _ <- runtime.append(
              EventDraft.JobRequested(
                jobType = "ReportJob",
                payload = ReportJob("held", Ref("u-held")).asJson,
                context = List(Ref("u-held")),
                runAt = Instant.ofEpochMilli(1000L),
                groupKey = "u-held"
              )
            )
            _ <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(2000L)).map(_.get)
            worker = new JobWorker[Unit](
              runtime = runtime,
              handlers = Map("ReportJob" -> handler),
              ports = (),
              workerId = "worker-held-until-expiry",
              leaseMs = 5000L,
              clock = clockIo,
              drainGate = gate
            )
            _ <- worker.start.use { _ =>
              for
                deadline <- gate.nextAdmissionAt
                callsDuringHold = handler.callCount.get()
                _ <- IO(clockRef.set(2000L))
                reopened <- gate.nextAdmissionAt
                _ <- awaitJob(runtime, isSucceeded)
              yield
                assertEquals(deadline, Some(Instant.ofEpochMilli(2000L)))

                assertEquals(callsDuringHold, 0)
                assertEquals(reopened, None)
                assertEquals(handler.callCount.get(), 1)
            }
          yield ()
        }
    yield ()

  test("cancellation after SQLite fsync cannot strand a job before the ship-queue handoff"):
    for
      handoffReached <- Deferred[IO, Unit]
      releaseHandoff <- Deferred[IO, Unit]
      shipped <- Deferred[IO, List[Event]]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          shipped.complete(events).void
      handler = new ProgrammableHandler(List(Right(Nil)))
      base <- freshOpts
      _ <- Runtime
        .create(
          base.copy(
            startJobWorker = false,
            jobHandlers = List(handler),
            shipperOverride = Some(shipper),
            beforeShipQueueHandoff = handoffReached.complete(()).void *> releaseHandoff.get
          )
        )
        .use { runtime =>
          for
            now <- IO.realTime.map(_.toMillis)
            runAt = now + 1.hour.toMillis
            writer <- runtime
              .append(
                EventDraft.JobRequested(
                  jobType = "ReportJob",
                  payload = ReportJob("fsync-handoff", Ref("u-fsync-handoff")).asJson,
                  context = List(Ref("u-fsync-handoff")),
                  runAt = Instant.ofEpochMilli(runAt),
                  groupKey = "u-fsync-handoff"
                )
              )
              .start
            _ <- handoffReached.get
            cancelling <- writer.cancel.start
            _ <- releaseHandoff.complete(())
            shippedEvents <- shipped.get
            _ <- cancelling.joinWithNever
            drained <- runtime.drainJobsForStop(1.second, 5.seconds, Duration.Zero)
            durable <- runtime.snapshot
          yield
            assert(shippedEvents.exists(_.isInstanceOf[Event.JobRequested]))
            assertEquals(soleJob(durable._1).runAt, Instant.ofEpochMilli(runAt))

            drained match
              case JobScheduling.DrainForStopResult.Ready(Some(at), _) =>
                assertEquals(at, Instant.ofEpochMilli(runAt))

              case other => fail(s"expected durable ready drain after masked handoff, got $other")
        }
    yield ()

  test("a cancelled writer cannot make drain Ready before its ship ack"):
    for
      shipStarted <- Deferred[IO, Unit]
      releaseShip <- Deferred[IO, Unit]
      shipAcked <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          shipStarted.complete(()).void *> releaseShip.get *> shipAcked.complete(()).void
      handler = new ProgrammableHandler(List(Right(Nil)))
      base <- freshOpts
      _ <- Runtime
        .create(
          base.copy(
            startJobWorker = false,
            jobHandlers = List(handler),
            shipperOverride = Some(shipper)
          )
        )
        .use { runtime =>
          for
            now <- IO.realTime.map(_.toMillis)
            runAt = now + 1.hour.toMillis
            writer <- runtime
              .append(
                EventDraft.JobRequested(
                  jobType = "ReportJob",
                  payload = ReportJob("ship-ack", Ref("u-ship-ack")).asJson,
                  context = List(Ref("u-ship-ack")),
                  runAt = Instant.ofEpochMilli(runAt),
                  groupKey = "u-ship-ack"
                )
              )
              .start
            _ <- shipStarted.get.timeout(3.seconds)
            _ <- writer.cancel.timeout(3.seconds)
            beforeAck <- runtime.snapshot.timeout(3.seconds)
            blocked <- runtime
              .drainJobsForStop(250.millis, 5.seconds, Duration.Zero)
              .timeout(3.seconds)
            _ <- releaseShip.complete(())
            _ <- shipAcked.get.timeout(3.seconds)
            ready <- runtime
              .drainJobsForStop(2.seconds, 5.seconds, Duration.Zero)
              .timeout(3.seconds)
            durable <- runtime.snapshot.timeout(3.seconds)
          yield
            assertEquals(beforeAck._1.trackedJobs.all, Nil)
            blocked match
              case JobScheduling.DrainForStopResult.Busy(active) => assertEquals(active, 0)
              case other => fail(s"expected ship-ack drain timeout, got $other")
            assertEquals(soleJob(durable._1).runAt, Instant.ofEpochMilli(runAt))

            ready match
              case JobScheduling.DrainForStopResult.Ready(Some(at), _) =>
                assertEquals(at, Instant.ofEpochMilli(runAt))

              case other => fail(s"expected ready drain after ship ack, got $other")
        }
    yield ()

  private def manualEventHandlingEvents(
      jobId: RefTo[TrackedJob],
      appEventId: EventId,
      handlerKey: Option[String],
      reportId: String
  ): List[Event] =
    val t = 1000L
    val txn = TxnId(s"txn-${jobId.value}")
    val eventType = summon[AppEventMeta[GenerateReportRequested]].eventType
    val payload = GenerateReportRequested(reportId, RefTo[GeneratedReport]("report-ctx")).asJson
    val handlingPayload =
      handlerKey match
        case Some(key) =>
          EventHandling(appEventId, eventType, key, payload).asJson
        case None =>
          io.circe.Json.obj(
            "eventId" -> appEventId.asJson,
            "eventType" -> eventType.asJson,
            "payload" -> payload
          )
    List(
      Event.AppEventProduced(
        EventEnvelope(appEventId, Instant.ofEpochMilli(t), txn),
        eventType,
        payload,
        List(Ref("report-ctx"))
      ),
      Event.JobRequested(
        EventEnvelope(
          EventId(jobId.value),
          Instant.ofEpochMilli(t),
          txn,
          Some(CausationId(appEventId.value))
        ),
        jobId,
        BuiltInJobTypes.EventHandling,
        handlingPayload,
        List(Ref("report-ctx")),
        runAt = Instant.ofEpochMilli(t),
        groupKey = "report-ctx",
        priority = 0,
        principal = JobPrincipal.anonymous
      )
    )

  private def attemptingJobEvents(
      jobId: RefTo[TrackedJob],
      now: Long,
      leaseUntil: Long
  ): List[Event] =
    val txn = TxnId(s"txn-${jobId.value}")
    List(
      Event.JobRequested(
        EventEnvelope(EventId(s"requested-${jobId.value}"), Instant.ofEpochMilli(now - 10L), txn),
        jobId,
        "ReportJob",
        ReportJob("restart", Ref("u-restart")).asJson,
        List(Ref("u-restart")),
        runAt = Instant.ofEpochMilli(now - 10L),
        groupKey = "u-restart",
        priority = 0,
        principal = JobPrincipal.anonymous
      ),
      Event.JobAttempted(
        EventEnvelope(EventId(s"attempted-${jobId.value}"), Instant.ofEpochMilli(now - 5L), txn),
        jobId,
        attemptNumber = 1,
        workerId = Some("old-worker"),
        startedAt = Instant.ofEpochMilli(now - 5L),
        leaseUntil = Some(Instant.ofEpochMilli(leaseUntil))
      )
    )

  test("happy path: ready job dispatches and marks Succeeded"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime = runtime,
            handlers = Map("ReportJob" -> handler),
            ports = (),
            workerId = "worker-a",
            leaseMs = 5000L,
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              jobType = "ReportJob",
              payload = ReportJob("r-1", Ref("u-1")).asJson,
              context = List(Ref("u-1")),
              runAt = Instant.ofEpochMilli(1000L),
              groupKey = "u-1"
            )
          )
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assert(dispatched.isDefined)
          val job = soleJob(state)
          assertEquals(job.status, JobStatus.Succeeded(at = Instant.ofEpochMilli(1000L)))
          assertEquals(job.attempts.size, 1)
          assertEquals(job.attempts.head.workerId, Some("worker-a"))
          assertEquals(job.attempts.head.leaseUntil, Some(Instant.ofEpochMilli(6000L)))

          assertEquals(
            job.attempts.head.outcome,
            Some(JobAttemptOutcome.Succeeded(at = Instant.ofEpochMilli(1000L)))
          )
          assertEquals(handler.callCount.get(), 1)
      }
    yield ()

  test("bounded lanes overlap different groups without exceeding configured capacity"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(2)
        val release = new CountDownLatch(1)
        val handler = new TrackingBlockingHandler(started, release)
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-parallel",
          leaseMs = 5000L,
          parallelism = 2
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- List("group-a", "group-b", "group-c").zipWithIndex.foldLeft(IO.unit) {
              case (acc, (group, index)) =>
                acc *> runtime
                  .append(
                    EventDraft.JobRequested(
                      "ReportJob",
                      ReportJob(s"parallel-$index", Ref(group)).asJson,
                      Nil,
                      runAt = Instant.ofEpochMilli(now),
                      groupKey = group
                    )
                  )
                  .void
            }
            didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
            _ = assert(didStart, "two different groups should fill both lanes")
            _ <- IO.sleep(50.millis)
            lanes <- worker.activeLaneCount
            _ = assertEquals(lanes, 2)
            _ = assertEquals(handler.callCount.get(), 2)
            _ = assertEquals(handler.maxActive.get(), 2)
            _ <- IO(release.countDown())
            state <- awaitState(runtime, raw => jobs(raw).count(isSucceeded) == 3, remaining = 150)
          yield
            assertEquals(jobs(state).size, 3)
            assertEquals(handler.callCount.get(), 3)
            assertEquals(handler.maxActive.get(), 2)
        }
      }
    yield ()

  test("saturated coordinator waits for lane release instead of spinning on overdue work"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(1)
        val release = new CountDownLatch(1)
        val handler = new TrackingBlockingHandler(started, release)
        val clockCalls = new AtomicInteger(0)
        val watchNextCommit = new AtomicBoolean(false)
        for
          now <- IO.realTime.map(_.toMillis)
          overdueIndexed <- Deferred[IO, Unit]
          clockIo = IO.delay {
            clockCalls.incrementAndGet()
            Instant.ofEpochMilli(now)
          }
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "worker-saturated-wait",
            leaseMs = 60_000L,
            parallelism = 1,
            clock = clockIo,
            hooks = JobWorker.Hooks(
              beforeClaim = IO.unit,
              afterClaimPersisted = IO.unit,
              beforeIndexRefresh = IO.unit,
              beforeCommitApply = IO.unit,
              afterCommitApplied = _ =>
                IO.defer {
                  if watchNextCommit.compareAndSet(true, false) then
                    overdueIndexed.complete(()).void
                  else IO.unit
                }
            )
          )
          _ <- worker.start.use { _ =>
            (for
              _ <- runtime.append(
                EventDraft.JobRequested(
                  "ReportJob",
                  ReportJob("saturated-first", Ref("first")).asJson,
                  Nil,
                  runAt = Instant.ofEpochMilli(now),
                  groupKey = "first"
                )
              )
              didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
              _ = assert(didStart)
              callsAtCapacity <- IO(clockCalls.get())
              _ <- IO(watchNextCommit.set(true))
              _ <- runtime.append(
                EventDraft.JobRequested(
                  "ReportJob",
                  ReportJob("saturated-overdue", Ref("second")).asJson,
                  Nil,
                  runAt = Instant.ofEpochMilli(now),
                  groupKey = "second"
                )
              )
              _ <- overdueIndexed.get.timeout(5.seconds)
              _ <- IO.sleep(100.millis)
              callsWhileSaturated <- IO(clockCalls.get())
              _ = assertEquals(callsWhileSaturated, callsAtCapacity)
              _ <- IO(release.countDown())
              state <- awaitState(
                runtime,
                raw => jobs(raw).count(isSucceeded) == 2,
                remaining = 150
              )
            yield assertEquals(jobs(state).size, 2)).guarantee(IO(release.countDown()))
          }
        yield ()
      }
    yield ()

  test("exact group keys, including empty, serialize even when spare lanes exist"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(1)
        val release = new CountDownLatch(1)
        val handler = new TrackingBlockingHandler(started, release)
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-serialized",
          leaseMs = 5000L,
          parallelism = 4
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("same-1", Ref("u")).asJson,
                Nil,
                Instant.ofEpochMilli(now),
                groupKey = ""
              )
            )
            _ <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("same-2", Ref("u")).asJson,
                Nil,
                Instant.ofEpochMilli(now),
                groupKey = ""
              )
            )
            didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
            _ = assert(didStart)
            _ <- IO.sleep(100.millis)
            _ = assertEquals(handler.callCount.get(), 1)
            _ = assertEquals(handler.maxActive.get(), 1)
            _ <- IO(release.countDown())
            state <- awaitState(runtime, raw => jobs(raw).count(isSucceeded) == 2, remaining = 150)
          yield
            assertEquals(jobs(state).size, 2)
            assertEquals(handler.callCount.get(), 2)
            assertEquals(handler.maxActive.get(), 1)
        }
      }
    yield ()

  test("coordinator rebuilds an invalidated direct index before reserving more work"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil), Right(Nil)))
        val refreshCalls = new AtomicInteger(0)
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-direct-resync",
          leaseMs = 5000L,
          parallelism = 2,
          hooks = JobWorker.Hooks(
            beforeClaim = IO.unit,
            afterClaimPersisted = IO.unit,
            beforeIndexRefresh = IO.defer {
              if refreshCalls.getAndIncrement() == 0 then
                IO.raiseError(new RuntimeException("injected direct-index invalidation"))
              else IO.unit
            },
            beforeCommitApply = IO.unit
          )
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- List("first", "second").foldLeft(IO.unit) { (acc, id) =>
              acc *> runtime
                .append(
                  EventDraft.JobRequested(
                    "ReportJob",
                    ReportJob(id, Ref("u")).asJson,
                    Nil,
                    runAt = Instant.ofEpochMilli(now),
                    groupKey = "serialized"
                  )
                )
                .void
            }
            state <- awaitState(runtime, raw => jobs(raw).count(isSucceeded) == 2, remaining = 150)
          yield
            assertEquals(jobs(state).size, 2)
            assertEquals(handler.callCount.get(), 2)
            assert(refreshCalls.get() >= 2)
        }
      }
    yield ()

  test("a commit published right behind a job's claim leaves the ready index in place"):
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val handler = new BlockingSuccessHandler(started, release)
    val hasClaimed = new AtomicBoolean(false)
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val follower = runtime.append(
          EventDraft.createEntity[GeneratedReport](NewGeneratedReport("follower")).draft
        )
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-follower",
          leaseMs = 60_000L,
          parallelism = 1,
          hooks = JobWorker.Hooks(
            beforeClaim = IO.unit,
            afterClaimPersisted = IO.unit,
            beforeIndexRefresh = IO.defer(IO.whenA(!hasClaimed.getAndSet(true))(follower.void)),
            beforeCommitApply = IO.unit
          )
        )
        worker.start
          .use { _ =>
            for
              _ <- runtime.append(
                EventDraft.JobRequested(
                  "ReportJob",
                  ReportJob("claimed", Ref("u")).asJson,
                  Nil,
                  runAt = Instant.EPOCH
                )
              )
              didStart <- IO.blocking(started.await(5L, TimeUnit.SECONDS))
              whileRunning <- worker.queueMetrics
              _ <- IO(release.countDown())
              _ <- awaitJob(runtime, isSucceeded)
            yield
              assert(didStart)
              assert(whileRunning.selectionCalls > 0L, "the index was dropped")
              assertEquals(handler.callCount.get(), 1)
          }
          .guarantee(IO(release.countDown()))
      }
    yield ()

  test("a live slow handler renews its durable lease and cannot be reclaimed"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(1)
        val release = new CountDownLatch(1)
        val handler = new BlockingSuccessHandler(started, release, readWholeDb = true)
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-heartbeat",
          leaseMs = StallTolerantLeaseMs,
          heartbeatEveryMs = 20L,
          parallelism = 2
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("heartbeat", Ref("u")).asJson,
                Nil,
                Instant.ofEpochMilli(now),
                groupKey = "heartbeat"
              )
            )
            didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
            _ = assert(didStart)
            renewedState <- awaitState(
              runtime,
              raw =>
                jobs(raw).headOption.exists(job =>
                  job.attempts.headOption
                    .exists(attempt =>
                      attempt.leaseUntil
                        .exists(_ > attempt.startedAt.plusMillis(StallTolerantLeaseMs))
                    )
                ),
              remaining = 100
            )
            renewed = soleJob(renewedState)
            competing = new JobWorker[Unit](
              runtime,
              Map("ReportJob" -> new ProgrammableHandler(List(Right(Nil)))),
              (),
              workerId = "worker-competing",
              leaseMs = StallTolerantLeaseMs
            )
            reclaimed <- competing.tick
            _ = assertEquals(reclaimed, None)
            _ <- IO(release.countDown())
            succeeded <- awaitJob(runtime, isSucceeded, remaining = 100)
          yield
            assert(
              renewed.attempts.head.leaseUntil
                .exists(_ > renewed.attempts.head.startedAt.plusMillis(StallTolerantLeaseMs))
            )
            assertEquals(succeeded.attempts.size, 1)
            assertEquals(handler.callCount.get(), 1)
            assert(
              succeeded.attempts.head.outcome.exists(
                _.isInstanceOf[JobAttemptOutcome.Succeeded]
              ),
              "the worker's own heartbeat must not conflict with a whole-db read"
            )
        }
      }
    yield ()

  private def settledBesideWaitingJob(
      meanwhile: Runtime[IO, ?, ?, ?] => IO[Unit]
  ): IO[TrackedJob] =
    def reportIn(raw: RawDb): Option[TrackedJob] = jobs(raw).find(_.groupKey == "report")
    def isRenewed(job: TrackedJob): Boolean = job.attempts.headOption.exists(attempt =>
      attempt.leaseUntil.exists(_ > attempt.startedAt.plusMillis(StallTolerantLeaseMs))
    )
    freshOpts.flatMap(Runtime.create(_).use { runtime =>
      val started = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      val worker = new JobWorker[Unit](
        runtime,
        Map("ReportJob" -> new BlockingSuccessHandler(started, release, readWholeDb = true)),
        (),
        workerId = "worker-beside-waiting-job",
        leaseMs = StallTolerantLeaseMs,
        heartbeatEveryMs = 20L
      )
      runtime.append(reportJob("waiting", EpochMillis.Latest)) *> worker.start.use { _ =>
        for
          now <- IO.realTimeInstant
          _ <- runtime.append(
            reportJob("report", now)
          )
          didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
          _ = assert(didStart)
          _ <- meanwhile(runtime)
          _ <- awaitState(runtime, reportIn(_).exists(isRenewed), remaining = 100)
          _ <- IO(release.countDown())
          settled <- awaitState(runtime, reportIn(_).exists(isSucceeded), remaining = 150)
          report <- IO(reportIn(settled).getOrElse(fail("no report job")))
        yield report
      }
    })

  private def reportJob(name: String, runAt: Instant): EventDraft =
    EventDraft.JobRequested(
      "ReportJob",
      ReportJob(name, Ref("u")).asJson,
      Nil,
      runAt,
      groupKey = name
    )

  test("a heartbeat does not conflict with a whole-db read when other jobs are stored"):
    settledBesideWaitingJob(_ => IO.unit).map(report => assertEquals(report.attempts.size, 1))

  test("a job that another commit adds conflicts with a whole-db read"):
    settledBesideWaitingJob(_.append(reportJob("added", EpochMillis.Latest)).void).map { report =>
      assertEquals(report.attempts.size, 2)
      report.attempts.head.outcome match
        case Some(JobAttemptOutcome.FailedAttempt(error, _)) =>
          assert(error.contains("async state changed"), error)
        case other => fail(s"expected the whole-db read to conflict, got $other")
    }

  test("an explicit tracked-job read still conflicts when a whole-db read exempts heartbeats"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(1)
        val release = new CountDownLatch(1)
        val handler = new BlockingSuccessHandler(
          started,
          release,
          readWholeDb = true,
          readTrackedJob = true
        )
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-explicit-heartbeat-read",
          leaseMs = StallTolerantLeaseMs,
          heartbeatEveryMs = 20L
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("explicit-heartbeat-read", Ref("u")).asJson,
                Nil,
                Instant.ofEpochMilli(now)
              )
            )
            didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
            _ = assert(didStart)
            _ <- awaitState(
              runtime,
              raw =>
                jobs(raw).headOption.exists(job =>
                  job.attempts.headOption
                    .exists(attempt =>
                      attempt.leaseUntil
                        .exists(_ > attempt.startedAt.plusMillis(StallTolerantLeaseMs))
                    )
                ),
              remaining = 100
            )
            _ <- IO(release.countDown())
            succeeded <- awaitJob(runtime, isSucceeded, remaining = 150)
          yield
            assertEquals(handler.callCount.get(), 2)
            assertEquals(succeeded.attempts.size, 2)
            succeeded.attempts.head.outcome match
              case Some(JobAttemptOutcome.FailedAttempt(error, _)) =>
                assert(error.contains("async state changed"))
              case other => fail(s"expected the heartbeat-sensitive read to retry, got $other")
            assert(
              succeeded
                .attempts(1)
                .outcome
                .exists(
                  _.isInstanceOf[JobAttemptOutcome.Succeeded]
                )
            )
        }
      }
    yield ()

  test("a missed heartbeat cannot persist a stale outcome after recovery wins"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(1)
        val release = new CountDownLatch(1)
        val slow = new BlockingSuccessHandler(started, release)
        val recovered = new ProgrammableHandler(List(Right(Nil)))
        for
          (clockRef, clockIo) <- fakeClock
          staleWorker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> slow),
            (),
            workerId = "worker-stale",
            leaseMs = 100L,
            heartbeatEveryMs = 10L,
            clock = clockIo,
            sleep = _ => IO.never
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("stale", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L),
              groupKey = "stale"
            )
          )
          staleFiber <- staleWorker.tick.start
          didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
          _ = assert(didStart)
          _ <- IO(clockRef.set(1100L))
          _ <- IO(release.countDown())
          _ <- staleFiber.joinWithNever
          expiredState <- runtime.state
          _ = assert(soleJob(expiredState).status.isInstanceOf[JobStatus.Attempting])
          _ = assertEquals(
            expiredState.getOrElse(EntityName("generatedReport"), Map.empty).size,
            0
          )
          recoveringWorker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> recovered),
            (),
            workerId = "worker-recovered",
            leaseMs = 100L,
            clock = clockIo
          )
          recovery <- recoveringWorker.tick
          _ = assert(recovery.isDefined)
          state <- runtime.state
        yield
          val job = soleJob(state)
          assertEquals(job.status, JobStatus.Succeeded(Instant.ofEpochMilli(1100L)))
          assertEquals(job.attempts.size, 2)
          assertEquals(job.attempts.last.workerId, Some("worker-recovered"))
          assertEquals(recovered.callCount.get(), 1)
          assertEquals(state.getOrElse(EntityName("generatedReport"), Map.empty).size, 0)
      }
    yield ()

  test("cancellation releases the lane but leaves the durable attempt for lease recovery"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val recovered = new ProgrammableHandler(List(Right(Nil)))
        for
          (clockRef, clockIo) <- fakeClock
          claimPersisted <- Deferred[IO, Unit]
          releaseClaim <- Deferred[IO, Unit]
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> new ProgrammableHandler(List(Right(Nil)))),
            (),
            workerId = "worker-cancelled",
            leaseMs = 100L,
            heartbeatEveryMs = 10L,
            clock = clockIo,
            sleep = _ => IO.never,
            hooks = JobWorker.Hooks(
              beforeClaim = IO.unit,
              afterClaimPersisted = claimPersisted.complete(()).void *> releaseClaim.get,
              beforeIndexRefresh = IO.unit,
              beforeCommitApply = IO.unit
            )
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("cancelled", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L),
              groupKey = "cancelled"
            )
          )
          running <- worker.tick.start
          _ <- claimPersisted.get
          beforeCancellation <- runtime.state.map(soleJob)
          _ = assert(beforeCancellation.status.isInstanceOf[JobStatus.Attempting])
          _ <- running.cancel.guarantee(releaseClaim.complete(()).void)
          lanes <- worker.activeLaneCount
          claimed <- runtime.state.map(soleJob)
          _ = assertEquals(lanes, 0)
          _ = assert(claimed.status.isInstanceOf[JobStatus.Attempting])
          _ = assertEquals(claimed.attempts.size, 1)
          _ <- IO(clockRef.set(1100L))
          recoveringWorker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> recovered),
            (),
            workerId = "worker-after-cancel",
            leaseMs = 100L,
            clock = clockIo
          )
          recovery <- recoveringWorker.tick
          state <- runtime.state
        yield
          assert(recovery.isDefined)
          val job = soleJob(state)
          assertEquals(job.status, JobStatus.Succeeded(Instant.ofEpochMilli(1100L)))
          assertEquals(job.attempts.size, 2)
          assertEquals(recovered.callCount.get(), 1)
      }
    yield ()

  test("invalid job payload is marked Failed instead of leaving job queued"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime = runtime,
            handlers = Map("ReportJob" -> handler),
            ports = (),
            workerId = "worker-a",
            leaseMs = 5000L,
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              jobType = "ReportJob",
              payload = io.circe.Json.obj(),
              context = Nil,
              runAt = Instant.ofEpochMilli(1000L),
              groupKey = "bad-payload"
            )
          )
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assert(dispatched.isDefined)
          val job = soleJob(state)
          assert(job.status.isInstanceOf[JobStatus.Failed])
          assertEquals(job.attempts.size, 1)
          assertEquals(handler.callCount.get(), 0)
      }
    yield ()

  test("invalid returned drafts mark job Failed instead of leaving it Attempting"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(List(invalidGeneratedReportDraft))))
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime = runtime,
            handlers = Map("ReportJob" -> handler),
            ports = (),
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              jobType = "ReportJob",
              payload = ReportJob("r-invalid-draft", Ref("u-1")).asJson,
              context = Nil,
              runAt = Instant.ofEpochMilli(1000L),
              groupKey = "invalid-draft"
            )
          )
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assert(dispatched.isDefined)
          val job = soleJob(state)
          assert(isFailed(job), s"expected failed job, got ${job.status}")
          assertEquals(state.getOrElse(EntityName("generatedReport"), Map.empty).size, 0)
      }
    yield ()

  test("write-constraint rejection from a job is terminal and records its domain code"):
    val constraint = WriteConstraint.on[GeneratedReport](
      ruleId = "generated-report-forbidden",
      code = "REPORT_NOT_ALLOWED",
      verbs = Set(MutationVerb.Create)
    ) { context =>
      WriteConstraint.rejectWhen(context.touchedAfter[GeneratedReport]().nonEmpty)(
        TestMessages.text("report is not allowed")
      )
    }
    for
      base <- freshOpts
      opts = base.copy(writeConstraints = WriteConstraintSet(constraint))
      _ <- Runtime.create(opts).use { runtime =>
        val draft = EventDraft
          .createEntity[GeneratedReport](NewGeneratedReport("blocked"))
          .draft
        val handler = new ProgrammableHandler(List(Right(List(draft))))
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("blocked", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val job = soleJob(state)
          job.status match
            case JobStatus.Failed(reason, _) =>
              assert(reason.contains("REPORT_NOT_ALLOWED"), reason)
            case other => fail(s"expected terminal failure, got $other")
          assertEquals(job.attempts.size, 1)
          assertEquals(state.getOrElse(EntityName("generatedReport"), Map.empty).size, 0)
      }
    yield ()

  test("hook failures are persisted as JobFailed"):
    List(
      "startedDrafts" -> new StartedDraftThrowingHandler,
      "recursiveStartedDrafts" -> new StartedDraftThrowingHandler(() =>
        new StackOverflowError("deep")
      ),
      "succeededDrafts" -> new SucceededDraftThrowingHandler,
      "failedDrafts" -> new FailedDraftThrowingHandler
    ).foldLeft(IO.unit) { case (acc, (name, handler)) =>
      acc *> {
        for
          opts <- freshOpts
          _ <- Runtime.create(opts).use { runtime =>
            for
              (_, clockIo) <- fakeClock
              worker = new JobWorker[Unit](
                runtime = runtime,
                handlers = Map("ReportJob" -> handler),
                ports = (),
                clock = clockIo
              )
              _ <- runtime.append(
                EventDraft.JobRequested(
                  jobType = "ReportJob",
                  payload = ReportJob(s"r-$name", Ref("u-1")).asJson,
                  context = Nil,
                  runAt = Instant.ofEpochMilli(1000L),
                  groupKey = name
                )
              )
              dispatched <- worker.tick
              state <- runtime.state
            yield
              assert(dispatched.isDefined)
              val job = soleJob(state)
              assert(isFailed(job), s"$name should fail durably, got ${job.status}")
              assertEquals(job.attempts.size, 1)
          }
        yield ()
      }
    }

  test("future job is skipped until runAt passes"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (clockRef, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(2000L)
            )
          )
          skipped <- worker.tick
          _ <- IO.delay(clockRef.set(2000L))
          dispatched <- worker.tick
        yield
          assertEquals(skipped, None)
          assert(dispatched.isDefined)
          assertEquals(handler.callCount.get(), 1)
      }
    yield ()

  test("a job that fell due while the machine was suspended runs without a write"):
    val handler = new ProgrammableHandler(List(Right(Nil)))
    for
      base <- freshOpts
      _ <- Runtime
        .create(base.copy(jobHandlers = List(handler), startJobWorker = false))
        .use { runtime =>
          for
            (clockRef, clockIo) <- fakeClock
            requestedWaits <- Queue.unbounded[IO, FiniteDuration]
            _ <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("overdue", Ref("u")).asJson,
                Nil,
                runAt = Instant.ofEpochMilli(3.hours.toMillis)
              )
            )
            worker = new JobWorker[Unit](
              runtime,
              Map("ReportJob" -> handler),
              (),
              clock = clockIo,
              sleep = duration => requestedWaits.offer(duration) *> IO.sleep(20.millis)
            )
            _ <- worker.start.use { _ =>
              for
                waitBeforeDue <- requestedWaits.take
                callsBeforeDue = handler.callCount.get()
                _ <- IO(clockRef.set(9.hours.toMillis))
                _ <- awaitJob(runtime, isSucceeded)
              yield
                assertEquals(waitBeforeDue, 10.seconds)
                assertEquals(callsBeforeDue, 0)
                assertEquals(handler.callCount.get(), 1)
            }
          yield ()
        }
    yield ()

  test("hasDueJob answers the selection question without claiming or running the job"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (clockRef, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            clock = clockIo
          )
          nothingQueued <- worker.hasDueJob
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(2000L)
            )
          )
          queuedButNotDue <- worker.hasDueJob
          _ <- IO.delay(clockRef.set(2000L))
          due <- worker.hasDueJob
          dueAgain <- worker.hasDueJob
          beforeDispatch <- runtime.state
          callsBeforeDispatch <- IO(handler.callCount.get())
          dispatched <- worker.tick
          afterDispatch <- worker.hasDueJob
        yield
          assertEquals(nothingQueued, false)
          assertEquals(queuedButNotDue, false)
          assertEquals(due, true)
          // Asking twice must answer twice: a probe that consumed its answer would let a caller
          // decide "nothing is due" on a job it had already taken out of the running order.
          assertEquals(dueAgain, true)
          val untouched = soleJob(beforeDispatch)
          assertEquals(untouched.status, JobStatus.Queued)
          assertEquals(untouched.attempts, Nil)
          assertEquals(callsBeforeDispatch, 0)
          assert(dispatched.isDefined)
          assertEquals(handler.callCount.get(), 1)
          assertEquals(afterDispatch, false)
      }
    yield ()

  test("tickOutcome distinguishes nothing-due from a run, and hands back the run's commits"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(
            Right(
              List(
                EventDraft
                  .createEntity[GeneratedReport](NewGeneratedReport(reportId = "r-1"))
                  .draft
              )
            )
          )
        )
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            clock = clockIo
          )
          nothingQueued <- worker.tickOutcome
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          ran <- worker.tickOutcome
          afterRun <- worker.tickOutcome
        yield
          assertEquals(nothingQueued, JobWorker.TickOutcome.NothingDue)
          ran match
            case JobWorker.TickOutcome.Ran(job, commits) =>
              assertEquals(job.jobType, "ReportJob")
              // The commits are the runtime's own: the claim, then the outcome batch with the
              // handler's created entity — nothing has to re-read the log to see either.
              val createdEntities = commits.flatMap(_.events).collect {
                case created: Event.EntityCreated => created.entity
              }
              assert(
                createdEntities.contains(EntityName("generatedReport")),
                s"commits carried no created entity: $createdEntities"
              )
              assert(commits.nonEmpty, "a run with a durable claim produced no commits")
            case other => fail(s"expected Ran, got $other")
          assertEquals(afterRun, JobWorker.TickOutcome.NothingDue)
      }
    yield ()

  test("typed JobRequested API enqueues app jobs without raw jobType/json"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new GenerateReportJobHandler
        for
          (_, clockIo) <- fakeClock
          reportRef = RefTo[GeneratedReport]("report-1")
          worker = new JobWorker[Unit](
            runtime,
            Map(summon[JobRequestedMeta[GenerateReportJob]].jobType -> handler),
            (),
            clock = clockIo
          )
          _ <- runtime.append(
            JobRequested.runNow(
              GenerateReportJob("r-typed", reportRef),
              groupKey = "reports",
              priority = 7
            )
          )
          _ <- worker.tick
          state <- runtime.state
        yield
          val job = soleJob(state)
          assertEquals(job.jobType, "GenerateReportJob")
          assertEquals(job.context, List(reportRef.toRef))
          assertEquals(job.groupKey, "reports")
          assertEquals(job.priority, 7)
          assertEquals(job.status, JobStatus.Succeeded(at = Instant.ofEpochMilli(1000L)))
          assertEquals(handler.seen.get(), 1)
      }
    yield ()

  test("retryable failure moves to Retrying, then succeeds after retryAt"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(Left(JobError.Retryable("timeout")), Right(Nil)),
          retryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 500L)
        )
        for
          (clockRef, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          _ <- worker.tick
          retrying <- runtime.state.map(soleJob)
          _ <- IO.delay(clockRef.set(1500L))
          _ <- worker.tick
          succeeded <- runtime.state.map(soleJob)
        yield
          assertEquals(retrying.status, JobStatus.Retrying(retryAt = Instant.ofEpochMilli(1500L)))
          assertEquals(succeeded.status, JobStatus.Succeeded(at = Instant.ofEpochMilli(1500L)))
          assertEquals(succeeded.attempts.size, 2)
          assertEquals(handler.callCount.get(), 2)
          assertEquals(handler.keys.get(), List.fill(2)(Some(succeeded.id.value)))
      }
    yield ()

  test("a job handler without a retryPolicy override retries on the default curve"):
    val handler = new SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
      def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: IdempotentWriteEffect
      ): Either[JobError, List[EventDraft]] = Left(JobError.Retryable("timeout"))
    val fullDelaysMs =
      List(30_000L, 60_000L, 120_000L, 240_000L, 480_000L, 960_000L, 1_800_000L)
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = new JobWorker[Unit](runtime, Map("ReportJob" -> handler), (), clock = clockIo)
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          delaysMs <- fullDelaysMs.traverse(_ =>
            for
              failedAt <- clockIo
              _ <- worker.tick
              job <- runtime.state.map(soleJob)
              retryAt = job.status match
                case JobStatus.Retrying(retryAt) => retryAt
                case other => fail(s"expected Retrying, got $other")
              _ <- IO.delay(clockRef.set(retryAt.toEpochMilli))
            yield retryAt.toEpochMilli - failedAt.toEpochMilli
          )
          _ <- worker.tick
          finalJob <- runtime.state.map(soleJob)
        yield
          delaysMs
            .zip(fullDelaysMs)
            .foreach((delayMs, fullDelayMs) =>
              assert(
                delayMs >= fullDelayMs / 2 && delayMs <= fullDelayMs,
                s"delay $delayMs ms is outside ${fullDelayMs / 2} to $fullDelayMs ms"
              )
            )
          assert(finalJob.status.isInstanceOf[JobStatus.Failed], finalJob.status.toString)
          assertEquals(finalJob.attempts.size, 8)
      }
    yield ()

  test("a job handler that throws fails at once, without retry"):
    val handler = new ThrowingJobHandler
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          (clockRef, clockIo) <- fakeClock
          worker = new JobWorker[Unit](runtime, Map("ReportJob" -> handler), (), clock = clockIo)
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          _ <- worker.tick
          _ <- IO.delay(clockRef.set(60_000L))
          _ <- worker.tick
          job <- runtime.state.map(soleJob)
        yield
          assertEquals(
            job.status,
            JobStatus.Failed("IllegalStateException: boom", Instant.ofEpochMilli(1000L))
          )
          assertEquals(job.attempts.size, 1)
          assertEquals(handler.callCount.get(), 1)
      }
    yield ()

  test("an admin retry sends the key of the job it retries, along the whole retry chain"):
    val handler = new ProgrammableHandler(List(Left(JobError.Permanent("provider refused"))))
    def retried(runtime: Runtime[IO, ?, ?, ?], jobId: RefTo[TrackedJob]): IO[RefTo[TrackedJob]] =
      MarcelServer.retryAdminJob(runtime, jobId.value).map {
        case MarcelServer.AdminJobRetry.Retried(retriedJobId) => RefTo[TrackedJob](retriedJobId)
        case other => fail(s"expected Retried, got $other")
      }
    for
      opts <- freshOpts
      clock = new MovableClock(Instant.ofEpochMilli(1000L))
      _ <- Runtime
        .create(
          opts.copy(
            commandPorts = CommandPortRegistry(ClockPorts(clock)),
            handlers = Nil,
            queries = Nil,
            webhooks = Nil,
            jobHandlers = List(handler),
            startJobWorker = false
          )
        )
        .use { runtime =>
          val workerClock = IO.delay(clock.currentInstant)
          for
            worker <- IO.pure(
              new JobWorker[Unit](runtime, Map("ReportJob" -> handler), (), clock = workerClock)
            )
            requested <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("r-1", Ref("u-1")).asJson,
                Nil,
                runAt = Instant.ofEpochMilli(1000L)
              )
            )
            originalId = requested.asInstanceOf[Event.JobRequested].trackedJobId
            _ <- worker.tick
            firstRetryId <- retried(runtime, originalId)
            _ <- worker.tick
            secondRetryId <- retried(runtime, firstRetryId)
            _ <- worker.tick
            state <- runtime.state
          yield
            assertEquals(Set(originalId, firstRetryId, secondRetryId).size, 3)
            assertEquals(handler.keys.get(), List.fill(3)(Some(originalId.value)))
            assertEquals(handler.contextKeys.get(), List.fill(3)(originalId.value))
            val retries = jobs(state).filter(_.id != originalId)
            assertEquals(retries.map(_.originalJobId), List.fill(2)(Option(originalId)))
            given TypedDb[Any] = TypedDb.detached(state)
            assertEquals(retries.map(_.originalJob.map(_.id)), List.fill(2)(Option(originalId)))
        }
    yield ()

  test("an admin retry of a materialized job sends the original prepared payload and key"):
    val handler = new SnapshotReportHandler
    for
      opts <- freshOpts
      clock = new MovableClock(Instant.ofEpochMilli(1000L))
      _ <- Runtime
        .create(
          opts.copy(
            commandPorts = CommandPortRegistry(ClockPorts(clock)),
            handlers = Nil,
            queries = Nil,
            webhooks = Nil,
            jobHandlers = List(handler),
            startJobWorker = false
          )
        )
        .use { runtime =>
          val workerClock = IO.delay(clock.currentInstant)
          for
            worker <- IO.pure(
              new JobWorker[Unit](runtime, Map(handler.jobType -> handler), (), clock = workerClock)
            )
            requested <- runtime.append(
              JobRequested.runAt(SnapshotReportJob("s-1"), Instant.ofEpochMilli(1000L))
            )
            originalId = requested.asInstanceOf[Event.JobRequested].trackedJobId
            _ <- worker.tick
            _ <- runtime.append(
              EventDraft.createEntity[GeneratedReport](NewGeneratedReport("later")).draft
            )
            retry <- MarcelServer.retryAdminJob(runtime, originalId.value)
            _ <- worker.tick
            state <- runtime.state
          yield
            assert(retry.isInstanceOf[MarcelServer.AdminJobRetry.Retried], retry.toString)
            assertEquals(handler.sent.get(), List.fill(2)(0 -> Some(originalId.value)))
            val (original, clone) = jobs(state).partition(_.id == originalId)
            assertEquals(clone.map(_.preparedPayload), original.map(_.preparedPayload))
        }
    yield ()

  private def runThrowingJob(
      handler: JobHandler[Any, Unit, ReportJob],
      hooks: Runtime[IO, ?, ?, ?] => JobWorker.Hooks = _ => JobWorker.Hooks.noop,
      ticks: Int = 1
  ): IO[(TrackedJob, List[(String, Int)])] =
    freshOpts.flatMap(opts =>
      Runtime.create(opts).use { runtime =>
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            clock = clockIo,
            hooks = hooks(runtime)
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          incidentCursor = runtime.incidents.currentCursor
          _ <- worker.tick.replicateA_(ticks)
          settled <- runtime.state.map(soleJob)
        yield settled -> runtime.incidents.since(incidentCursor)._2.map(i => i.message -> i.count)
      }
    )

  private def concurrentReportOnce(runtime: Runtime[IO, ?, ?, ?]): JobWorker.Hooks =
    val mutateOnce = new AtomicBoolean(true)
    JobWorker.Hooks.noop.copy(
      beforeOutcomeAppend = IO.defer {
        if mutateOnce.compareAndSet(true, false) then
          runtime
            .append(
              EventDraft
                .createEntity[GeneratedReport](NewGeneratedReport("concurrent-writer"))
                .draft
            )
            .void
        else IO.unit
      }
    )

  test("a throw that meets a concurrent write re-runs once against current state, then fails"):
    val conflicted = new ThrowingJobHandler
    val settled = new ThrowingJobHandler
    for
      (afterConflict, conflictIncidents) <- runThrowingJob(conflicted, concurrentReportOnce)
      (afterRerun, terminalIncidents) <- runThrowingJob(settled, concurrentReportOnce, ticks = 2)
    yield
      assertEquals(afterConflict.status, JobStatus.Retrying(Instant.ofEpochMilli(1000L)))
      assertEquals(conflictIncidents, Nil)
      assertEquals(
        afterRerun.status,
        JobStatus.Failed("IllegalStateException: boom", Instant.ofEpochMilli(1000L))
      )
      assertEquals(settled.callCount.get(), 2)
      assertEquals(terminalIncidents, List("IllegalStateException: boom" -> 1))

  test("a stack overflow in a handler fails at once"):
    val handler = new ThrowingJobHandler(() => new StackOverflowError("deep"))
    runThrowingJob(handler).map { (settled, incidents) =>
      assertEquals(
        settled.status,
        JobStatus.Failed("StackOverflowError: deep", Instant.ofEpochMilli(1000L))
      )
      assertEquals(handler.callCount.get(), 1)
      assertEquals(incidents, List("StackOverflowError: deep" -> 1))
    }

  test("a linkage error from a throwing initializer fails at once"):
    val handler = new ThrowingJobHandler(() => new ExceptionInInitializerError("init"))
    runThrowingJob(handler).map { (settled, _) =>
      assertEquals(
        settled.status,
        JobStatus.Failed("ExceptionInInitializerError: init", Instant.ofEpochMilli(1000L))
      )
    }

  test("an interrupted handler retries"):
    val handler = new ThrowingJobHandler(() => new InterruptedException("stop"))
    runThrowingJob(handler).map { (settled, incidents) =>
      assertEquals(settled.status, JobStatus.Retrying(Instant.ofEpochMilli(1000L)))
      assertEquals(incidents, Nil)
    }

  test("an out-of-memory error in a handler retries"):
    val handler = new ThrowingJobHandler(() => new OutOfMemoryError("heap"))
    runThrowingJob(handler).map { (settled, _) =>
      assertEquals(settled.status, JobStatus.Retrying(Instant.ofEpochMilli(1000L)))
    }

  test("a throw from an unreadable log retries"):
    val handler = new SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
      override def retryPolicy: RetryPolicy = RetryPolicy.fixed(maxAttempts = 3, delayMs = 0L)
      def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: IdempotentWriteEffect
      ): Either[JobError, List[EventDraft]] =
        val unreadable = new CommittedLog:
          def history[E](entityDef: EntityDef[E], ref: RefTo[E], upTo: EventId)(using
              HasHistory[E]
          ): Either[HistoryReadFailure, List[HistoryEntry[E]]] =
            Left(HistoryReadFailure.Unreadable(new java.io.IOException("disk")))
        val cursor = db.basis match
          case DbBasis.At(cursor) => cursor
          case other => fail(s"expected a positioned db, got $other")
        val failingDb =
          new TypedDb[Any](db.rawDb, TypedDb.LogPosition.At(cursor, Some(unreadable)))
        failingDb.view[GeneratedReport].history(RefTo("missing")): Unit
        Right(Nil)
    runThrowingJob(handler).map { (settled, incidents) =>
      assertEquals(settled.status, JobStatus.Retrying(Instant.ofEpochMilli(1000L)))
      assertEquals(incidents, Nil)
    }

  test("a latest job's convergent write carries the job id as its key on every attempt"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new KeyRecordingLatestHandler
        for
          (clockRef, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map(summon[JobRequestedMeta[RefreshReportJob]].jobType -> handler),
            (),
            clock = clockIo
          )
          _ <- runtime.append(JobRequested.runNow(RefreshReportJob("r-latest")))
          _ <- worker.tick
          _ <- IO.delay(clockRef.set(1500L))
          _ <- worker.tick
          state <- runtime.state
        yield
          val job = soleJob(state)
          assertEquals(job.status, JobStatus.Succeeded(at = Instant.ofEpochMilli(1500L)))
          assertEquals(handler.keys.get(), List.fill(2)(Some(job.id.value)))
      }
    yield ()

  test("Runtime.create starts registered job handlers"):
    for
      path <- IO(JFiles.createTempFile("job-worker-autostart-spec-", ".db"))
      handler = new ProgrammableHandler(List(Right(Nil)))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        jobHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(now)
            )
          )
          job <- awaitJob(
            runtime,
            job =>
              job.status match
                case JobStatus.Succeeded(_) => true
                case _ => false
          )
        yield
          assertEquals(job.attempts.size, 1)
          assert(job.attempts.head.workerId.exists(_.nonEmpty))
          assert(job.attempts.head.leaseUntil.exists(_ > job.attempts.head.startedAt))
          assertEquals(handler.callCount.get(), 1)
      }
    yield ()

  test("Runtime.create rejects invalid lane and lease configuration before opening work"):
    for
      opts <- freshOpts
      badParallelism <- Runtime
        .create(opts.copy(jobWorkerParallelism = 0))
        .use(_ => IO.unit)
        .attempt
      badLease <- Runtime
        .create(opts.copy(jobLeaseDuration = 0.seconds))
        .use(_ => IO.unit)
        .attempt
      oneMillisecondLease <- Runtime
        .create(opts.copy(jobLeaseDuration = 1.millis))
        .use(_ => IO.unit)
        .attempt
    yield
      assert(badParallelism.left.exists(_.getMessage.contains("jobWorkerParallelism")))
      assert(badLease.left.exists(_.getMessage.contains("jobLeaseDuration")))
      assert(oneMillisecondLease.left.exists(_.getMessage.contains("jobLeaseDuration")))

  test("JobWorker heartbeat must run strictly before lease expiry"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          derivedAtOne <- IO(
            new JobWorker[Unit](runtime, Map.empty, (), workerId = "derived-one", leaseMs = 1L)
          ).attempt
          derivedAtTwo <- IO(
            new JobWorker[Unit](runtime, Map.empty, (), workerId = "derived-two", leaseMs = 2L)
          ).attempt
          equalHeartbeat <- IO(
            new JobWorker[Unit](
              runtime,
              Map.empty,
              (),
              workerId = "heartbeat-equal",
              leaseMs = 10L,
              heartbeatEveryMs = 10L
            )
          ).attempt
          longerHeartbeat <- IO(
            new JobWorker[Unit](
              runtime,
              Map.empty,
              (),
              workerId = "heartbeat-longer",
              leaseMs = 10L,
              heartbeatEveryMs = 11L
            )
          ).attempt
        yield
          assert(derivedAtOne.left.exists(_.getMessage.contains("leaseMs")))
          assert(derivedAtTwo.isRight)
          assert(equalHeartbeat.left.exists(_.getMessage.contains("shorter than leaseMs")))
          assert(longerHeartbeat.left.exists(_.getMessage.contains("shorter than leaseMs")))
      }
    yield ()

  test("commit-stream failure resubscribes and resyncs from active-only durable cache"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        val applyCalls = new AtomicInteger(0)
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-resync",
          leaseMs = 5000L,
          hooks = JobWorker.Hooks(
            beforeClaim = IO.unit,
            afterClaimPersisted = IO.unit,
            beforeIndexRefresh = IO.unit,
            beforeCommitApply = IO.defer {
              if applyCalls.getAndIncrement() == 0 then
                IO.raiseError(new RuntimeException("injected subscriber failure"))
              else IO.unit
            }
          )
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            _ <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("resync", Ref("u")).asJson,
                Nil,
                runAt = Instant.ofEpochMilli(now)
              )
            )
            succeeded <- awaitJob(runtime, isSucceeded, remaining = 100)
          yield
            assertEquals(succeeded.attempts.size, 1)
            assertEquals(handler.callCount.get(), 1)
            assert(applyCalls.get() >= 1)
        }
      }
    yield ()

  test("resync cannot overwrite a commit applied after its snapshot was read"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val firstHandler = new ProgrammableHandler(List(Right(Nil)))
        val secondHandler = new ProgrammableHandler(List(Right(Nil)))
        val claimCalls = new AtomicInteger(0)
        val resyncCalls = new AtomicInteger(0)
        val watchRacingCommit = new AtomicBoolean(false)
        for
          claimEntered <- Deferred[IO, Unit]
          releaseClaim <- Deferred[IO, Unit]
          staleSnapshotRead <- Deferred[IO, Unit]
          releaseStaleSnapshot <- Deferred[IO, Unit]
          racingCommitApplied <- Deferred[IO, Unit]
          first = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> firstHandler),
            (),
            workerId = "worker-resync-race",
            leaseMs = 5000L,
            hooks = JobWorker.Hooks(
              beforeClaim = IO.defer {
                if claimCalls.getAndIncrement() == 0 then
                  claimEntered.complete(()).void *> releaseClaim.get
                else IO.unit
              },
              afterClaimPersisted = IO.unit,
              beforeIndexRefresh = IO.unit,
              beforeCommitApply = IO.unit,
              // Initial startup is call zero. The stale-claim resync reads snapshot C on call one,
              // then pauses before its generation-checked install.
              afterResyncSnapshot = IO.defer {
                if resyncCalls.getAndIncrement() == 1 then
                  staleSnapshotRead.complete(()).void *> releaseStaleSnapshot.get
                else IO.unit
              },
              afterCommitApplied = _ =>
                IO.defer {
                  if watchRacingCommit.get() then racingCommitApplied.complete(()).void
                  else IO.unit
                }
            )
          )
          _ <- first.start.use { _ =>
            for
              now <- IO.realTime.map(_.toMillis)
              _ <- runtime.append(
                EventDraft.JobRequested(
                  "ReportJob",
                  ReportJob("stale-selection", Ref("u")).asJson,
                  Nil,
                  runAt = Instant.ofEpochMilli(now)
                )
              )
              _ <- claimEntered.get.timeout(5.seconds)
              second = new JobWorker[Unit](
                runtime,
                Map("ReportJob" -> secondHandler),
                (),
                workerId = "worker-resync-race-winner",
                leaseMs = 5000L
              )
              won <- second.tick
              _ <- releaseClaim.complete(())
              _ <- staleSnapshotRead.get.timeout(5.seconds)
              _ <- IO(watchRacingCommit.set(true))
              _ <- runtime.append(
                EventDraft.JobRequested(
                  "ReportJob",
                  ReportJob("racing-commit", Ref("u")).asJson,
                  Nil,
                  runAt = Instant.ofEpochMilli(now)
                )
              )
              // Commit D is now consumed by the live watcher while the resync still holds C.
              _ <- racingCommitApplied.get.timeout(5.seconds)
              _ <- releaseStaleSnapshot.complete(())
              state <- awaitState(
                runtime,
                raw => jobs(raw).count(isSucceeded) == 2,
                remaining = 150
              )
            yield
              assert(won.isDefined)
              assertEquals(jobs(state).count(isSucceeded), 2)
              assertEquals(secondHandler.callCount.get(), 1)
              assertEquals(firstHandler.callCount.get(), 1)
              assert(resyncCalls.get() >= 3)
          }
        yield ()
      }
    yield ()

  test("slow bounded commit subscriber backpressures without losing jobs"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List.fill(3)(Right(Nil)))
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-slow-stream",
          leaseMs = 5000L,
          commitBufferSize = 1,
          hooks = JobWorker.Hooks(
            beforeClaim = IO.unit,
            afterClaimPersisted = IO.unit,
            beforeIndexRefresh = IO.unit,
            beforeCommitApply = IO.sleep(25.millis)
          )
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            request = (id: String) =>
              runtime.append(
                EventDraft.JobRequested(
                  "ReportJob",
                  ReportJob(id, Ref("u")).asJson,
                  Nil,
                  runAt = Instant.ofEpochMilli(now)
                )
              )
            _ <- IO.both(request("slow-1"), IO.both(request("slow-2"), request("slow-3")))
            state <- awaitState(
              runtime,
              raw => jobs(raw).count(isSucceeded) == 3,
              remaining = 150
            )
          yield
            assertEquals(jobs(state).size, 3)
            assertEquals(handler.callCount.get(), 3)
        }
      }
    yield ()

  test("stale deadline wake cannot reinsert a cancelled future job"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        val worker = new JobWorker[Unit](
          runtime,
          Map("ReportJob" -> handler),
          (),
          workerId = "worker-stale-timer",
          leaseMs = 5000L
        )
        worker.start.use { _ =>
          for
            now <- IO.realTime.map(_.toMillis)
            requested <- runtime.append(
              EventDraft.JobRequested(
                "ReportJob",
                ReportJob("cancel-before-due", Ref("u")).asJson,
                Nil,
                runAt = Instant.ofEpochMilli(now + 150L)
              )
            )
            _ <- IO.sleep(20.millis)
            _ <- runtime.appendInternalWithDrafts(
              builders = Nil,
              drafts = List(
                EventDraft.JobCancelled(
                  RefTo[TrackedJob](requested.envelope.id.value),
                  "cancelled before due",
                  Instant.ofEpochMilli(now + 20L)
                )
              ),
              principal = JobPrincipal.unprivilegedSystem
            )
            _ <- IO.sleep(220.millis)
            state <- runtime.state
          yield
            assertEquals(handler.callCount.get(), 0)
            assert(soleJob(state).status.isInstanceOf[JobStatus.Cancelled])
        }
      }
    yield ()

  test("boot scan re-arms an Attempting job for a future lease expiry"):
    for
      path <- IO(JFiles.createTempFile("job-worker-future-lease-spec-", ".db"))
      now <- IO.realTime.map(_.toMillis)
      jobId = RefTo[TrackedJob]("future-lease-job")
      leaseUntil = now + 2000L
      _ <- writeEvents(path, attemptingJobEvents(jobId, now, leaseUntil))
      handler = new ProgrammableHandler(List(Right(Nil)))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        ports = (),
        jobHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          startedAt <- IO.realTime.map(_.toMillis)
          _ = assert(
            startedAt < leaseUntil,
            "test runtime must boot before the future lease expires"
          )
          _ <- IO.sleep(100.millis)
          _ = assertEquals(handler.callCount.get(), 0, "future lease must not dispatch early")
          job <- awaitJob(runtime, isSucceeded, remaining = 150)
        yield
          assertEquals(handler.callCount.get(), 1)
          assertEquals(job.attempts.size, 2)
      }
    yield ()

  test("boot scan immediately recovers an Attempting job with an expired lease"):
    for
      path <- IO(JFiles.createTempFile("job-worker-expired-lease-spec-", ".db"))
      now <- IO.realTime.map(_.toMillis)
      jobId = RefTo[TrackedJob]("expired-lease-job")
      _ <- writeEvents(path, attemptingJobEvents(jobId, now, leaseUntil = now - 1L))
      handler = new ProgrammableHandler(List(Right(Nil)))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        ports = (),
        jobHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        awaitJob(runtime, isSucceeded).map { job =>
          assertEquals(handler.callCount.get(), 1)
          assertEquals(job.attempts.size, 2)
        }
      }
    yield ()

  test("crash before durable claim leaves the job selectable for the next tick"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (_, clockIo) <- fakeClock
          preClaimCalls = new AtomicInteger(0)
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "worker-before-claim",
            leaseMs = 5000L,
            clock = clockIo,
            hooks = JobWorker.Hooks(
              beforeClaim = IO.defer {
                if preClaimCalls.getAndIncrement() == 0 then
                  IO.raiseError(new RuntimeException("injected pre-claim crash"))
                else IO.unit
              },
              afterClaimPersisted = IO.unit,
              beforeIndexRefresh = IO.unit,
              beforeCommitApply = IO.unit
            )
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("pre-claim", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          first <- worker.tick.attempt
          queued <- runtime.state.map(soleJob)
          second <- worker.tick
          state <- runtime.state
        yield
          assert(first.isLeft)
          assertEquals(queued.status, JobStatus.Queued)
          assertEquals(queued.attempts, Nil)
          assert(second.isDefined)
          assertEquals(soleJob(state).status, JobStatus.Succeeded(Instant.ofEpochMilli(1000L)))
          assertEquals(handler.callCount.get(), 1)
      }
    yield ()

  test("crash after durable claim leaves a concrete lease and restart waits for expiry"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (clockRef, clockIo) <- fakeClock
          crashing = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "worker-crashed",
            leaseMs = 5000L,
            clock = clockIo,
            hooks = JobWorker.Hooks(
              beforeClaim = IO.unit,
              afterClaimPersisted = IO.raiseError(
                new RuntimeException("injected post-claim crash")
              ),
              // Proves a disposable refresh failure after durability cannot rewrite the claim as
              // JobFailed; the subsequent tick rebuilds from the runtime active-only cache.
              beforeIndexRefresh = IO.raiseError(new RuntimeException("injected index failure")),
              beforeCommitApply = IO.unit
            )
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("post-claim", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          crashed <- crashing.tick.attempt
          claimed <- runtime.state.map(soleJob)
          restarted = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "worker-restarted",
            leaseMs = 5000L,
            clock = clockIo
          )
          beforeExpiry <- restarted.tick
          callsBeforeExpiry = handler.callCount.get()
          _ <- IO.delay(clockRef.set(6000L))
          afterExpiry <- restarted.tick
          recovered <- runtime.state.map(soleJob)
        yield
          assert(crashed.isLeft)
          assertEquals(
            claimed.status,
            JobStatus.Attempting(Some("worker-crashed"), Some(Instant.ofEpochMilli(6000L)))
          )
          assertEquals(claimed.attempts.size, 1)
          assertEquals(claimed.attempts.head.outcome, None)
          assertEquals(callsBeforeExpiry, 0)
          assertEquals(handler.callCount.get(), 1)
          assertEquals(beforeExpiry, None)
          assert(afterExpiry.isDefined)
          assertEquals(recovered.status, JobStatus.Succeeded(Instant.ofEpochMilli(6000L)))
          assertEquals(recovered.attempts.size, 2)
          assertEquals(recovered.attempts.last.workerId, Some("worker-restarted"))
      }
    yield ()

  test("crash after a raw job returns may re-run only its read port calls"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val port = new CrashWindowPort
        val handler = new CrashWindowHandler(port)
        for
          (clockRef, clockIo) <- fakeClock
          crashing = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "raw-crash-window",
            leaseMs = 5000L,
            clock = clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              afterHandlerReturned = IO.raiseError(
                new RuntimeException("injected crash before JobSucceeded")
              )
            )
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("raw-crash-window", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          crashed <- crashing.tick.attempt
          open <- runtime.state.map(soleJob)
          _ <- IO(clockRef.set(6001L))
          restarted = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "raw-crash-window-restarted",
            leaseMs = 5000L,
            clock = clockIo
          )
          recovered <- restarted.tick
          settled <- runtime.state.map(soleJob)
        yield
          assert(crashed.isLeft)
          assert(open.status.isInstanceOf[JobStatus.Attempting])
          assertEquals(recovered, Some(open.id))
          assert(settled.status.isInstanceOf[JobStatus.Succeeded])
          assertEquals(handler.calls.get(), 2, "lease recovery re-runs the raw handler")
          assertEquals(port.reads.get(), 2, "re-fire-safe calls may run on both attempts")
          assertEquals(port.charges.get(), 0, "the raw handler never receives unsafe permission")
      }
    yield ()

  test("duplicate concurrent ticks have exactly one durable claim winner"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(List(Right(Nil)))
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "worker-race",
            leaseMs = 5000L,
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("race", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          results <- IO.both(worker.tick, worker.tick)
          state <- runtime.state
        yield
          assertEquals(List(results._1, results._2).count(_.isDefined), 1)
          assertEquals(handler.callCount.get(), 1)
          assertEquals(soleJob(state).attempts.size, 1)
      }
    yield ()

  test("read-set conflict retries a generic job and re-evaluates without stale drafts"):
    for
      opts <- freshOpts
      handler = new ReadSetReportHandler
      _ <- Runtime.create(opts).use { runtime =>
        val mutateOnce = new AtomicBoolean(true)
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "read-set-retry",
            clock = clockIo,
            hooks = JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = IO.defer {
                if mutateOnce.compareAndSet(true, false) then
                  runtime
                    .append(
                      EventDraft
                        .createEntity[GeneratedReport](
                          NewGeneratedReport("concurrent-writer")
                        )
                        .draft
                    )
                    .void
                else IO.unit
              }
            )
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("read-set", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          first <- worker.tick
          afterConflict <- runtime.state
          firstJob = soleJob(afterConflict)
          firstReports = TypedDb.detached[Any](afterConflict).view[GeneratedReport].all
          second <- worker.tick
          afterRetry <- runtime.state
          finalJob = soleJob(afterRetry)
          finalReports = TypedDb.detached[Any](afterRetry).view[GeneratedReport].all
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(first, Some(firstJob.id))
          firstJob.status match
            case JobStatus.Retrying(retryAt) => assertEquals(retryAt, Instant.ofEpochMilli(1000L))
            case other => fail(s"expected Retrying after read conflict, got $other")
          assertEquals(firstReports.map(_.reportId), List("concurrent-writer"))
          assertEquals(second, Some(firstJob.id))
          assert(finalJob.status.isInstanceOf[JobStatus.Succeeded])
          assertEquals(handler.callCount.get(), 2)
          assertEquals(
            finalReports.map(_.reportId).sorted,
            List("concurrent-writer", "read-set:seen-1")
          )
          assert(!finalReports.exists(_.reportId == "read-set:seen-0"))
          assertEquals(events.count(_.isInstanceOf[Event.JobAttempted]), 2)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 1)
      }
      callsBeforeReplay = handler.callCount.get()
      _ <- Runtime.create(opts).use { runtime =>
        runtime.state.map { replayed =>
          assert(soleJob(replayed).status.isInstanceOf[JobStatus.Succeeded])
          assertEquals(
            TypedDb.detached[Any](replayed).view[GeneratedReport].all.map(_.reportId).sorted,
            List("concurrent-writer", "read-set:seen-1")
          )
          assertEquals(handler.callCount.get(), callsBeforeReplay, "replay must not run the job")
        }
      }
    yield ()

  test("cancelled attempt rejects stale handler outcome and emitted drafts"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(1)
        val release = new CountDownLatch(1)
        val handler = new BlockingSuccessHandler(started, release)
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "worker-stale-outcome",
            leaseMs = 5000L,
            clock = clockIo
          )
          requested <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("must-not-commit", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          jobId = RefTo[TrackedJob](requested.envelope.id.value)
          fiber <- worker.tick.start
          didStart <- IO.blocking(started.await(5L, TimeUnit.SECONDS))
          _ = assert(didStart, "handler did not start")
          attempting <- runtime.state.map(soleJob)
          _ = assertEquals(
            attempting.status,
            JobStatus.Attempting(Some("worker-stale-outcome"), Some(Instant.ofEpochMilli(6000L)))
          )
          _ <- runtime
            .appendInternalWithDrafts(
              builders = Nil,
              drafts = List(
                EventDraft.JobCancelled(jobId, "operator cancel", Instant.ofEpochMilli(1001L))
              ),
              principal = JobPrincipal.unprivilegedSystem
            )
          _ <- IO(release.countDown())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val cancelled = soleJob(state)
          assertEquals(
            cancelled.status,
            JobStatus.Cancelled("operator cancel", Instant.ofEpochMilli(1001L))
          )
          assertEquals(handler.callCount.get(), 1)
          assertEquals(state.getOrElse(EntityName("generatedReport"), Map.empty), Map.empty)
          assertEquals(events.count(_.isInstanceOf[Event.JobSucceeded]), 0)
      }
    yield ()

  test("cancelled attempt rejects stale failure without publishing a terminal incident"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val started = new CountDownLatch(1)
        val release = new CountDownLatch(1)
        val handler = new BlockingFailureHandler(started, release)
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            workerId = "worker-stale-failure",
            leaseMs = 5000L,
            clock = clockIo
          )
          requested <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("must-not-report", Ref("u")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          jobId = RefTo[TrackedJob](requested.envelope.id.value)
          incidentCursor = runtime.incidents.currentCursor
          fiber <- worker.tick.start
          didStart <- IO.blocking(started.await(5L, TimeUnit.SECONDS))
          _ = assert(didStart, "handler did not start")
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts =
              List(EventDraft.JobCancelled(jobId, "operator cancel", Instant.ofEpochMilli(1001L))),
            principal = JobPrincipal.unprivilegedSystem
          )
          _ <- IO(release.countDown())
          _ <- fiber.joinWithNever
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
          incidents = runtime.incidents.since(incidentCursor)._2
        yield
          assertEquals(
            soleJob(state).status,
            JobStatus.Cancelled("operator cancel", Instant.ofEpochMilli(1001L))
          )
          assertEquals(handler.callCount.get(), 1)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 0)
          assertEquals(incidents, Nil)
      }
    yield ()

  test("AppEvent production dispatches subscribed event handlers through JobWorker"):
    for
      path <- IO(JFiles.createTempFile("app-event-handler-spec-", ".db"))
      handler = new GenerateReportEventHandler
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.append(
            AppEvent.toDraft(
              GenerateReportRequested("event-r-1", RefTo[GeneratedReport]("report-ctx"))
            )
          )
          job <- awaitJob(
            runtime,
            job =>
              job.status match
                case JobStatus.Succeeded(_) => true
                case _ => false
          )
          state <- runtime.state
          events <- EventStore.readAll(path)
        yield
          assertEquals(job.jobType, BuiltInJobTypes.EventHandling)
          assertEquals(job.context, List(Ref("report-ctx")))
          assertEquals(handler.seen.get(), 1)
          assert(events.exists(_.isInstanceOf[Event.AppEventProduced]))
          val reports = state.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(reports.size, 1)
          assertEquals(reports.values.head("reportId").asString, Some("event-r-1"))
      }
    yield ()

  test("AppEvent production fans out to every subscribed handler"):
    for
      path <- IO(JFiles.createTempFile("app-event-fanout-spec-", ".db"))
      reportHandler = new GenerateReportEventHandler
      chainHandler = new ChainReportEventHandler
      finalizeHandler = new FinalizeReportEventHandler
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(reportHandler, chainHandler, finalizeHandler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.append(
            GenerateReportRequested("fanout-r-1", RefTo[GeneratedReport]("report-ctx")).produced
          )
          state <- awaitState(
            runtime,
            state =>
              jobs(state).count(job =>
                job.jobType == BuiltInJobTypes.EventHandling && (job.status match
                  case JobStatus.Succeeded(_) => true
                  case _ => false)
              ) == 3 && state.getOrElse(EntityName("generatedReport"), Map.empty).size == 2
          )
        yield
          assertEquals(reportHandler.seen.get(), 1)
          assertEquals(chainHandler.seen.get(), 1)
          assertEquals(finalizeHandler.seen.get(), 1)
          val reportIds = state
            .getOrElse(EntityName("generatedReport"), Map.empty)
            .values
            .flatMap(_("reportId").asString)
            .toSet
          assertEquals(reportIds, Set("fanout-r-1", "fanout-r-1:done"))
      }
    yield ()

  test("an event handler's keys are retry-stable, distinct per handler, and on its capability"):
    for
      path <- IO(JFiles.createTempFile("app-event-idempotency-key-spec-", ".db"))
      flaky = new RecordingKeyEventHandler("record_flaky", failFirst = true)
      steady = new RecordingKeyEventHandler("record_steady", failFirst = false)
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(flaky, steady)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.append(
            GenerateReportRequested("key-r-1", RefTo[GeneratedReport]("report-ctx")).produced
          )
          state <- awaitState(
            runtime,
            state =>
              jobs(state).count(job =>
                job.jobType == BuiltInJobTypes.EventHandling && (job.status match
                  case JobStatus.Succeeded(_) => true
                  case _ => false)
              ) == 2
          )
        yield
          val flakyKeys = flaky.keys.get().reverse
          val steadyKeys = steady.keys.get().reverse
          assertEquals(flakyKeys.size, 2)
          assertEquals(flakyKeys.distinct.size, 1, "key must not change across retries")
          assertEquals(steadyKeys.size, 1)
          assert(flakyKeys.head != steadyKeys.head, "two handlers of one event get distinct keys")
          val jobIds = jobs(state).map(_.id.value).toSet
          assertEquals(jobIds, Set(flakyKeys.head, steadyKeys.head))
          assertEquals(flaky.capabilityKeys.get().reverse, flakyKeys.map(Some(_)))
          assertEquals(steady.capabilityKeys.get().reverse, steadyKeys.map(Some(_)))
      }
    yield ()

  test("an event handler that throws fails at once, without retry"):
    for
      path <- IO(JFiles.createTempFile("app-event-throw-spec-", ".db"))
      handler = new ThrowingEventHandler
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.append(
            GenerateReportRequested("throw-r-1", RefTo[GeneratedReport]("report-ctx")).produced
          )
          job <- awaitJob(runtime, _.status.isInstanceOf[JobStatus.Failed])
          _ <- IO.sleep(100.millis)
          settled <- runtime.state.map(soleJob)
        yield
          assertEquals(job.jobType, BuiltInJobTypes.EventHandling)
          job.status match
            case JobStatus.Failed(reason, _) => assertEquals(reason, "IllegalStateException: boom")
            case other => fail(s"expected Failed, got $other")
          assertEquals(settled.attempts.size, 1)
          assertEquals(handler.callCount.get(), 1)
      }
    yield ()

  test("an admin retry of an event handling job passes the handler the original key"):
    def awaitFailedJobs(runtime: Runtime[IO, ?, ?, ?], count: Int, remaining: Int = 50) =
      def loop(left: Int): IO[List[TrackedJob]] =
        runtime.state.map(jobs).flatMap { all =>
          if all.size == count && all.forall(_.status.isInstanceOf[JobStatus.Failed]) then
            IO.pure(all)
          else if left <= 0 then IO.raiseError(new RuntimeException(s"jobs did not fail: $all"))
          else IO.sleep(20.millis) *> loop(left - 1)
        }
      loop(remaining)
    for
      path <- IO(JFiles.createTempFile("app-event-admin-retry-spec-", ".db"))
      handler = new KeyRecordingFailingEventHandler
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.append(
            GenerateReportRequested("retry-r-1", RefTo[GeneratedReport]("report-ctx")).produced
          )
          failed <- awaitFailedJobs(runtime, 1)
          original = failed.head
          retry <- MarcelServer.retryAdminJob(runtime, original.id.value)
          _ <- awaitFailedJobs(runtime, 2)
        yield
          assert(retry.isInstanceOf[MarcelServer.AdminJobRetry.Retried], retry.toString)
          assertEquals(handler.keys.get(), List.fill(2)(original.id.value))
      }
    yield ()

  test("duplicate EventHandler keys fail runtime boot"):
    for
      path <- IO(JFiles.createTempFile("app-event-duplicate-handler-spec-", ".db"))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(new GenerateReportEventHandler, new GenerateReportEventHandler)
      )
      result <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield
      assert(result.isLeft)
      assert(result.left.toOption.exists(_.getMessage.contains("Duplicate EventHandler keys")))

  test("replay dispatches pending EventHandling job with stable handler key"):
    for
      path <- IO(JFiles.createTempFile("app-event-replay-stable-handler-spec-", ".db"))
      handler = new GenerateReportEventHandler
      eventType = summon[AppEventMeta[GenerateReportRequested]].eventType
      jobId = RefTo[TrackedJob]("job-stable-handler")
      _ <- writeEvents(
        path,
        manualEventHandlingEvents(
          jobId = jobId,
          appEventId = EventId("app-event-stable-handler"),
          handlerKey = Some(s"$eventType:generate_report"),
          reportId = "stable-handler-r"
        )
      )
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for state <- awaitState(
            runtime,
            state =>
              jobs(state).exists(job => job.id == jobId && isSucceeded(job)) &&
                state.getOrElse(EntityName("generatedReport"), Map.empty).nonEmpty
          )
        yield
          assertEquals(handler.seen.get(), 1)
          val reports = state.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(reports.values.head("reportId").asString, Some("stable-handler-r"))
      }
    yield ()

  test("replay supports legacy EventHandling payload without handlerKey for single handler"):
    for
      path <- IO(JFiles.createTempFile("app-event-replay-legacy-handler-spec-", ".db"))
      handler = new GenerateReportEventHandler
      jobId = RefTo[TrackedJob]("job-legacy-handler")
      _ <- writeEvents(
        path,
        manualEventHandlingEvents(
          jobId = jobId,
          appEventId = EventId("app-event-legacy-handler"),
          handlerKey = None,
          reportId = "legacy-handler-r"
        )
      )
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for state <- awaitState(
            runtime,
            state =>
              jobs(state).exists(job => job.id == jobId && isSucceeded(job)) &&
                state.getOrElse(EntityName("generatedReport"), Map.empty).nonEmpty
          )
        yield
          assertEquals(handler.seen.get(), 1)
          val reports = state.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(reports.values.head("reportId").asString, Some("legacy-handler-r"))
      }
    yield ()

  test("replay fails boot when active EventHandling work lost its handler"):
    for
      path <- IO(JFiles.createTempFile("app-event-replay-missing-handler-spec-", ".db"))
      jobId = RefTo[TrackedJob]("job-missing-handler")
      _ <- writeEvents(
        path,
        manualEventHandlingEvents(
          jobId = jobId,
          appEventId = EventId("app-event-missing-handler"),
          handlerKey = Some("GenerateReportRequested:missing_handler"),
          reportId = "missing-handler-r"
        )
      )
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = ()
      )
      result <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield result match
      case Left(error) =>
        assert(error.getMessage.contains("missing event handler key"), error.getMessage)
        assert(
          error.getMessage.contains("GenerateReportRequested:missing_handler"),
          error.getMessage
        )
      case Right(_) => fail("expected boot to reject active work whose event handler was removed")

  test("Command handler can produce AppEvent which is consumed by EventHandler"):
    for
      path <- IO(JFiles.createTempFile("command-app-event-spec-", ".db"))
      handler = new GenerateReportEventHandler
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        handlers = List(RequestReportHandler),
        eventHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          committed <- runtime.invoke(
            RequestReportHandler,
            RequestReportCommand("cmd-r-1"),
            clientReqId = ClientReqId("cmd-app-event-1")
          )
          state <- awaitState(
            runtime,
            state =>
              jobs(state).exists(job => job.jobType == BuiltInJobTypes.EventHandling) &&
                state.getOrElse(EntityName("generatedReport"), Map.empty).nonEmpty
          )
        yield
          assert(committed.exists(_.isInstanceOf[Event.CommandInvoked]))
          assert(committed.exists(_.isInstanceOf[Event.AppEventProduced]))
          assertEquals(handler.seen.get(), 1)
          val reports = state.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(reports.values.head("reportId").asString, Some("cmd-r-1"))
      }
    yield ()

  test("EventHandler can produce another AppEvent consumed by a second EventHandler"):
    for
      path <- IO(JFiles.createTempFile("app-event-chain-spec-", ".db"))
      firstHandler = new ChainReportEventHandler
      secondHandler = new FinalizeReportEventHandler
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(firstHandler, secondHandler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.append(
            GenerateReportRequested("chain-r-1", RefTo[GeneratedReport]("report-ctx")).produced
          )
          state <- awaitState(
            runtime,
            state =>
              jobs(state).count(job =>
                job.jobType == BuiltInJobTypes.EventHandling && (job.status match
                  case JobStatus.Succeeded(_) => true
                  case _ => false)
              ) == 2 && state.getOrElse(EntityName("generatedReport"), Map.empty).nonEmpty
          )
          events <- EventStore.readAll(path)
        yield
          assertEquals(firstHandler.seen.get(), 1)
          assertEquals(secondHandler.seen.get(), 1)
          assertEquals(events.count(_.isInstanceOf[Event.AppEventProduced]), 2)
          val reports = state.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(reports.values.head("reportId").asString, Some("chain-r-1:done"))
      }
    yield ()

  test("command emitting an AppEvent with no registered handler is rejected"):
    for
      path <- IO(JFiles.createTempFile("unhandled-app-event-cmd-spec-", ".db"))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        handlers = List(RequestReportHandler),
        eventHandlers = Nil
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          result <- runtime
            .invoke(
              RequestReportHandler,
              RequestReportCommand("unhandled-r-1"),
              clientReqId = ClientReqId("unhandled-app-event-1")
            )
            .attempt
          events <- EventStore.readAll(path)
        yield
          result match
            case Left(err: CommandRejectedError) =>
              assertEquals(err.errors.map(OperationError.code), List("APP_EVENT_UNHANDLED"))
            case other => fail(s"expected CommandRejectedError, got: $other")
          val rejected = events.collectFirst { case e: Event.CommandRejected => e }
          assert(rejected.isDefined, "rejection must be persisted as CommandRejected")
          assertEquals(rejected.get.errors.map(OperationError.code), List("APP_EVENT_UNHANDLED"))
          assert(!events.exists(_.isInstanceOf[Event.AppEventProduced]))
          assert(!events.exists(_.isInstanceOf[Event.JobRequested]))
      }
    yield ()

  test("direct append of an AppEvent with no registered handler is rejected"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for result <- runtime
            .append(
              GenerateReportRequested(
                "unhandled-r-2",
                RefTo[GeneratedReport]("report-ctx")
              ).produced
            )
            .attempt
        yield result match
          case Left(err: CommandRejectedError) =>
            assertEquals(err.errors.map(OperationError.code), List("APP_EVENT_UNHANDLED"))
          case other => fail(s"expected CommandRejectedError, got: $other")
      }
    yield ()

  test("DelayedEmission wrapping an unhandled AppEvent is rejected at enqueue, not at fire"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          result <- runtime
            .append(
              EventDraft.DelayedEmission(
                List(
                  GenerateReportRequested(
                    "unhandled-r-3",
                    RefTo[GeneratedReport]("report-ctx")
                  ).produced
                ),
                runAt = Instant.ofEpochMilli(now + 60000L)
              )
            )
            .attempt
          state <- runtime.state
        yield
          result match
            case Left(err: CommandRejectedError) =>
              assertEquals(err.errors.map(OperationError.code), List("APP_EVENT_UNHANDLED"))
            case other => fail(s"expected CommandRejectedError, got: $other")
          assertEquals(jobs(state), Nil)
      }
    yield ()

  test("successful job appends returned drafts atomically with JobSucceeded"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val handler = new ProgrammableHandler(
          List(
            Right(
              List(
                EventDraft
                  .createEntity[GeneratedReport](NewGeneratedReport(reportId = "r-1"))
                  .draft
              )
            )
          )
        )
        for
          (_, clockIo) <- fakeClock
          worker = new JobWorker[Unit](
            runtime,
            Map("ReportJob" -> handler),
            (),
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.JobRequested(
              "ReportJob",
              ReportJob("r-1", Ref("u-1")).asJson,
              Nil,
              runAt = Instant.ofEpochMilli(1000L)
            )
          )
          _ <- worker.tick
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val job = soleJob(state)
          assertEquals(job.status, JobStatus.Succeeded(at = Instant.ofEpochMilli(1000L)))
          val reports = state.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(reports.size, 1)
          val outcomeBatch = events.takeRight(2)
          assert(outcomeBatch.exists(_.isInstanceOf[Event.JobSucceeded]))
          assert(outcomeBatch.exists(_.isInstanceOf[Event.EntityCreated]))
          assertEquals(outcomeBatch.map(_.envelope.txn).distinct.size, 1)
      }
    yield ()

  test("built-in delayed emission appends drafts when due"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          _ <- runtime.append(
            EventDraft.DelayedEmission(
              List(
                EventDraft
                  .createEntity[GeneratedReport](NewGeneratedReport(reportId = "delayed-r-1"))
                  .draft
              ),
              runAt = Instant.ofEpochMilli(now)
            )
          )
          job <- awaitJob(
            runtime,
            job =>
              job.status match
                case JobStatus.Succeeded(_) => true
                case _ => false
          )
          state <- runtime.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(job.jobType, BuiltInJobTypes.DelayedEmission)
          val reports = state.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(reports.size, 1)
          val outcomeBatch = events.takeRight(2)
          assert(outcomeBatch.exists(_.isInstanceOf[Event.JobSucceeded]))
          assert(outcomeBatch.exists(_.isInstanceOf[Event.EntityCreated]))
          assertEquals(outcomeBatch.map(_.envelope.txn).distinct.size, 1)
      }
    yield ()

  test("delayed emission with invalid draft marks job Failed on execution"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          _ <- runtime.append(
            EventDraft.DelayedEmission(List(invalidGeneratedReportDraft), Instant.ofEpochMilli(now))
          )
          state <- awaitState(runtime, state => jobs(state).exists(isFailed))
        yield
          val job = soleJob(state)
          assertEquals(job.jobType, BuiltInJobTypes.DelayedEmission)
          assert(isFailed(job), s"expected failed delayed emission, got ${job.status}")
          assertEquals(state.getOrElse(EntityName("generatedReport"), Map.empty).size, 0)
      }
    yield ()

  test("EventDraft.emitAfter schedules relative to append time"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val draft =
          EventDraft.emitAfter(
            EventDraft
              .createEntity[GeneratedReport](NewGeneratedReport(reportId = "delayed-api-r"))
              .draft,
            10.seconds
          )
        for
          before <- IO.realTime.map(_.toMillis)
          _ <- runtime.append(draft)
          after <- IO.realTime.map(_.toMillis)
          job <- runtime.state.map(soleJob)
        yield
          assertEquals(job.jobType, BuiltInJobTypes.DelayedEmission)
          assert(job.runAt.toEpochMilli >= before + 10000L, s"runAt=${job.runAt}, before=$before")
          assert(job.runAt.toEpochMilli <= after + 10000L, s"runAt=${job.runAt}, after=$after")
      }
    yield ()

  test("delayed emission resolves tempids inside scheduled drafts"):
    for
      path <- IO(JFiles.createTempFile("delayed-emission-tempid-spec-", ".db"))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(
          MarcelEntity.of[ScheduledParent],
          MarcelEntity.of[ScheduledChild]
        ),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = ()
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          Created(parentPreview, parentDraft) =
            EventDraft.createEntity[ScheduledParent](NewScheduledParent())
          childDraft = EventDraft
            .createEntity[ScheduledChild](NewScheduledChild(parentId = parentPreview.id))
            .draft
          _ <- runtime.appendBatch(
            List(
              parentDraft,
              EventDraft.DelayedEmission(List(childDraft), runAt = Instant.ofEpochMilli(now))
            )
          )
          _ <- awaitJob(
            runtime,
            job =>
              job.status match
                case JobStatus.Succeeded(_) => true
                case _ => false
          )
          state <- runtime.state
        yield
          val parents = state.getOrElse(EntityName("scheduledParent"), Map.empty)
          val children = state.getOrElse(EntityName("scheduledChild"), Map.empty)
          assertEquals(parents.size, 1)
          assertEquals(children.size, 1)
          val parentRef = parents.keys.head
          val childParentId = children.values.head("parentId").asString
          assertEquals(childParentId, Some(parentRef.value))
      }
    yield ()

  test("cron resolves refs to rows created in the scheduling batch — every fire, same row"):
    for
      path <- IO(JFiles.createTempFile("cron-outer-tempid-spec-", ".db"))
      handler = new ParentDigestEventHandler
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[ScheduledParent]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(handler)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          realNow <- IO.realTime.map(_.toMillis)
          // Fire the cron manually with a fake clock: the 1-minute interval floor makes
          // real-time multi-fire tests impractical. firstRunAt sits a day ahead so the
          // runtime's internal worker never races the manual ticks for the cron job.
          firstRunAt = realNow + 86400000L
          clockRef = new AtomicLong(firstRunAt)
          worker = new JobWorker[Unit](
            runtime,
            Map(BuiltInJobTypes.CronExecution -> new CronExecutionJobHandler(Nil)),
            (),
            clock = IO.delay(Instant.ofEpochMilli(clockRef.get()))
          )
          Created(parentPreview, parentDraft) =
            EventDraft.createEntity[ScheduledParent](NewScheduledParent())
          _ <- runtime.appendBatch(
            List(
              parentDraft,
              EventDraft.CronScheduled(
                drafts = List(ParentDigestRequested(parentPreview.id).produced),
                firstRunAt = Instant.ofEpochMilli(firstRunAt),
                intervalMs = 60000L,
                remainingRuns = Some(2)
              )
            )
          )
          _ <- worker.tick
          // The internal worker (real clock) dispatches the emitted AppEvent; wait for it so
          // the manual second tick picks the cron occurrence, not the EventHandling job.
          _ <- awaitState(runtime, _ => handler.seenRefs.get().size == 1, remaining = 100)
          _ <- IO.delay(clockRef.set(firstRunAt + 60000L))
          _ <- worker.tick
          _ <- awaitState(runtime, _ => handler.seenRefs.get().size == 2, remaining = 100)
          state <- runtime.state
        yield
          val parents = state.getOrElse(EntityName("scheduledParent"), Map.empty)
          assertEquals(parents.size, 1)
          val parentRef = parents.keys.head
          // Both fires must reference the SAME real row created by the scheduling batch — the
          // sentinel was resolved into the template at scheduling time, once.
          assertEquals(handler.seenRefs.get().distinct, List(parentRef.value))
          assertEquals(handler.seenRefs.get().size, 2)
      }
    yield ()

  test("cron remints template-own tempids on every execution — fresh linked rows per fire"):
    for
      path <- IO(JFiles.createTempFile("cron-inner-tempid-spec-", ".db"))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(
          MarcelEntity.of[ScheduledParent],
          MarcelEntity.of[ScheduledChild]
        ),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = ()
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          realNow <- IO.realTime.map(_.toMillis)
          // Manual worker + fake clock (see the sibling test above): the 1-minute interval
          // floor rules out real-time multi-fire crons.
          firstRunAt = realNow + 86400000L
          clockRef = new AtomicLong(firstRunAt)
          worker = new JobWorker[Unit](
            runtime,
            Map(BuiltInJobTypes.CronExecution -> new CronExecutionJobHandler(Nil)),
            (),
            clock = IO.delay(Instant.ofEpochMilli(clockRef.get()))
          )
          Created(parentPreview, parentDraft) =
            EventDraft.createEntity[ScheduledParent](NewScheduledParent())
          childDraft = EventDraft
            .createEntity[ScheduledChild](NewScheduledChild(parentId = parentPreview.id))
            .draft
          _ <- runtime.appendBatch(
            List(
              EventDraft.CronScheduled(
                drafts = List(parentDraft, childDraft),
                firstRunAt = Instant.ofEpochMilli(firstRunAt),
                intervalMs = 60000L,
                remainingRuns = Some(2)
              )
            )
          )
          _ <- worker.tick
          _ <- IO.delay(clockRef.set(firstRunAt + 60000L))
          _ <- worker.tick
          state <- awaitState(
            runtime,
            st =>
              st.getOrElse(EntityName("scheduledParent"), Map.empty).size == 2 &&
                st.getOrElse(EntityName("scheduledChild"), Map.empty).size == 2,
            remaining = 100
          )
        yield
          val parentRefs = state
            .getOrElse(EntityName("scheduledParent"), Map.empty)
            .keys
            .map(_.value)
            .toSet
          val childParentIds = state
            .getOrElse(EntityName("scheduledChild"), Map.empty)
            .values
            .toList
            .flatMap(_("parentId").asString)
            .toSet
          // Two fires, two DISTINCT parents — the template's tempid was reminted per fire, not
          // frozen at scheduling time — and each child links to its own fire's parent.
          assertEquals(parentRefs.size, 2)
          assertEquals(childParentIds, parentRefs)
      }
    yield ()

  test("Cron.every schedules recurring emission relative to append time"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val draft =
          Cron.every(1.minute, remainingRuns = Some(3))(
            EventDraft
              .createEntity[GeneratedReport](NewGeneratedReport(reportId = "cron-api-r"))
              .draft
          )
        for
          before <- IO.realTime.map(_.toMillis)
          _ <- runtime.append(draft)
          after <- IO.realTime.map(_.toMillis)
          job <- runtime.state.map(soleJob)
        yield
          assertEquals(job.jobType, BuiltInJobTypes.CronExecution)
          assert(job.runAt.toEpochMilli >= before + 60000L, s"runAt=${job.runAt}, before=$before")
          assert(job.runAt.toEpochMilli <= after + 60000L, s"runAt=${job.runAt}, after=$after")
          assertEquals(job.groupKey, "")
          assertEquals(job.priority, 0)
      }
    yield ()

  test("EventDraft.emitAt with a past runAt is due immediately"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          _ <- runtime.append(
            EventDraft.emitAt(
              EventDraft
                .createEntity[GeneratedReport](NewGeneratedReport(reportId = "past-r"))
                .draft,
              Instant.ofEpochMilli(now - 60000L)
            )
          )
          _ <- awaitJob(runtime, isSucceeded)
          state <- runtime.state
        yield
          val job = soleJob(state)
          assertEquals(job.jobType, BuiltInJobTypes.DelayedEmission)
          assertEquals(job.runAt, Instant.ofEpochMilli(now - 60000L))

          assertEquals(state.getOrElse(EntityName("generatedReport"), Map.empty).size, 1)
      }
    yield ()

  test("Cron.every rejects remainingRuns = Some(0)"):
    val thrown = intercept[IllegalArgumentException](
      Cron.every(1.minute, remainingRuns = Some(0))(
        EventDraft.createEntity[GeneratedReport](NewGeneratedReport(reportId = "r0")).draft
      )
    )
    assert(
      thrown.getMessage.contains("remainingRuns"),
      s"expected the remainingRuns require to fire, got: ${thrown.getMessage}"
    )

  test("AppCron built directly with an Every schedule below the floor is rejected"):
    val thrown = intercept[IllegalArgumentException](
      AppCron(
        key = "too-fast-raw",
        schedule = AppCronSchedule.Every(5000L),
        drafts = List(GenerateReportRequested("r", RefTo[GeneratedReport]("report")).produced)
      )
    )
    assert(
      thrown.getMessage.contains("emitAt"),
      s"expected the floor message to point at emitAt, got: ${thrown.getMessage}"
    )

  test("raw CronScheduled below the 1-minute floor is rejected at append (runtime backstop)"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          // Bypasses the Cron/AppCron builders on purpose: validateCronEmission at
          // draft→event conversion is the last line of defense for raw enum construction.
          attempt <- runtime
            .append(
              EventDraft.CronScheduled(
                drafts = List(
                  EventDraft
                    .createEntity[GeneratedReport](NewGeneratedReport(reportId = "raw-fast"))
                    .draft
                ),
                firstRunAt = Instant.ofEpochMilli(now),
                intervalMs = 5000L
              )
            )
            .attempt
        yield attempt match
          case Left(e: IllegalArgumentException) =>
            assert(
              e.getMessage.contains("emitAt"),
              s"expected the floor message to point at emitAt, got: ${e.getMessage}"
            )
          case other => fail(s"expected IllegalArgumentException, got $other")
      }
    yield ()

  test("Cron.every rejects an interval below the 1-minute floor"):
    val thrown = intercept[IllegalArgumentException](
      Cron.every(59.seconds)(
        EventDraft.createEntity[GeneratedReport](NewGeneratedReport(reportId = "too-fast")).draft
      )
    )
    assert(
      thrown.getMessage.contains("emitAt"),
      s"expected the floor message to point at emitAt, got: ${thrown.getMessage}"
    )

  test("Cron.startingAfter rejects an interval below the 1-minute floor"):
    val thrown = intercept[IllegalArgumentException](
      Cron.startingAfter(firstDelay = 1.minute, every = 30.seconds)(
        EventDraft.createEntity[GeneratedReport](NewGeneratedReport(reportId = "too-fast")).draft
      )
    )
    assert(
      thrown.getMessage.contains("emitAt"),
      s"expected the floor message to point at emitAt, got: ${thrown.getMessage}"
    )

  test("AppCron.every schedules app-level cron on boot and dedupes on reboot"):
    for
      path <- IO(JFiles.createTempFile("app-cron-spec-", ".db"))
      cron = AppCron.every(
        1.minute,
        key = "app-hourly-report",
        systemWriteScope = AsyncWriteScope(
          appEvents = Set(summon[AppEventMeta[GenerateReportRequested]].eventType)
        )
      )(
        GenerateReportRequested("app-cron-r", RefTo[GeneratedReport]("cron-report")).produced
      )
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(MarcelEntity.of[GeneratedReport]),
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        ports = (),
        eventHandlers = List(new GenerateReportEventHandler),
        crons = List(cron)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          before <- IO.realTime.map(_.toMillis)
          state <- runtime.state
          after <- IO.realTime.map(_.toMillis)
        yield
          val job = soleJob(state)
          assertEquals(job.jobType, BuiltInJobTypes.CronExecution)
          assertEquals(job.groupKey, "app-hourly-report")
          val cronExecution = summon[io.circe.Decoder[CronExecution]]
            .decodeJson(job.payload)
            .toOption
            .get
          assert(cronExecution.drafts.exists(_.isInstanceOf[EventDraft.AppEventProduced]))
          assert(job.runAt.toEpochMilli >= before + 59000L, s"runAt=${job.runAt}, before=$before")
          assert(job.runAt.toEpochMilli <= after + 60000L, s"runAt=${job.runAt}, after=$after")
      }
      _ <- Runtime.create(opts).use { runtime =>
        runtime.state.map(state =>
          assertEquals(
            jobs(state).count(job => job.jobType == BuiltInJobTypes.CronExecution),
            1
          )
        )
      }
    yield ()

  test("AppCron dailyAt and weeklyOn compute next trigger in the business zone"):
    val monday = java.time.LocalDateTime
      .of(2026, 5, 18, 2, 30)
      .toInstant(marcel.core.AppTime.zone)
      .toEpochMilli
    val daily = AppCronSchedule.DailyAt(hour = 3, minute = 0)
    val weekly = AppCronSchedule.WeeklyOn(DayOfWeek.MONDAY, hour = 2, minute = 0)
    assertEquals(
      daily.nextRunAt(Instant.ofEpochMilli(monday)),
      Instant.ofEpochMilli(monday + 30.minutes.toMillis)
    )

    assertEquals(
      weekly.nextRunAt(Instant.ofEpochMilli(monday)),
      Instant.ofEpochMilli(monday + 6.days.toMillis + 23.hours.toMillis + 30.minutes.toMillis)
    )

  test("AppCron.every rejects an interval below the 1-minute floor"):
    val thrown = intercept[IllegalArgumentException](
      AppCron.every(30.seconds, key = "too-fast")(
        GenerateReportRequested("r", RefTo[GeneratedReport]("report")).produced
      )
    )
    assert(
      thrown.getMessage.contains("emitAt"),
      s"expected the floor message to point at emitAt, got: ${thrown.getMessage}"
    )

  test("built-in cron execution emits drafts and schedules the next run"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          realNow <- IO.realTime.map(_.toMillis)
          firstRunAt = realNow + 86400000L
          clockRef = new AtomicLong(firstRunAt)
          clockIo = IO.delay(Instant.ofEpochMilli(clockRef.get()))
          worker = new JobWorker[Unit](
            runtime,
            Map(BuiltInJobTypes.CronExecution -> new CronExecutionJobHandler(Nil)),
            (),
            clock = clockIo
          )
          cronDraft = EventDraft.CronScheduled(
            drafts = List(
              EventDraft
                .createEntity[GeneratedReport](NewGeneratedReport(reportId = "cron-r"))
                .draft
            ),
            firstRunAt = Instant.ofEpochMilli(firstRunAt),
            intervalMs = 60000L,
            remainingRuns = Some(2),
            groupKey = "report-cron"
          )
          _ <- runtime.append(cronDraft)
          first <- worker.tick
          stateAfterFirst <- runtime.state
          _ <- IO.delay(clockRef.set(firstRunAt + 60000L))
          second <- worker.tick
          stateAfterSecond <- runtime.state
        yield
          assert(first.isDefined)
          assert(second.isDefined)
          val firstReports = stateAfterFirst.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(firstReports.size, 1)
          val firstJobs = jobs(stateAfterFirst)
          assertEquals(firstJobs.count(_.jobType == BuiltInJobTypes.CronExecution), 2)
          assertEquals(
            firstJobs.count(_.status match
              case JobStatus.Succeeded(_) => true
              case _ => false),
            1
          )
          assert(
            firstJobs.exists(job =>
              job.runAt == Instant.ofEpochMilli(firstRunAt + 60000L) && (job.status match
                case JobStatus.Queued => true
                case _ => false)
            )
          )

          val secondReports = stateAfterSecond.getOrElse(EntityName("generatedReport"), Map.empty)
          assertEquals(secondReports.size, 2)
          assertEquals(secondReports.keys.map(_.value).toSet.size, 2)
          val secondJobs = jobs(stateAfterSecond)
          assertEquals(
            secondJobs.count(_.status match
              case JobStatus.Succeeded(_) => true
              case _ => false),
            2
          )
      }
    yield ()

  test("a cron that starts late fires once and keeps its declared time"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          realNow <- IO.realTime.map(_.toMillis)
          declaredRunAt = Instant.ofEpochMilli(realNow + 1.day.toMillis)
          startedAt = declaredRunAt.plusMillis(2.days.toMillis + 2.hours.toMillis)
          nextDeclaredRunAt = declaredRunAt.plusMillis(3.days.toMillis)
          clockRef = new AtomicReference(startedAt)
          worker = new JobWorker[Unit](
            runtime,
            Map(BuiltInJobTypes.CronExecution -> new CronExecutionJobHandler(Nil)),
            (),
            clock = IO.delay(clockRef.get())
          )
          _ <- runtime.append(
            EventDraft.CronScheduled(
              drafts = List(
                EventDraft
                  .createEntity[GeneratedReport](NewGeneratedReport(reportId = "late-cron"))
                  .draft
              ),
              firstRunAt = declaredRunAt,
              intervalMs = 1.day.toMillis,
              groupKey = "late-cron"
            )
          )
          lateRun <- worker.tick
          repeatedRun <- worker.tick
          afterLateRun <- runtime.state
          _ <- IO.delay(clockRef.set(nextDeclaredRunAt.plusMillis(250L)))
          punctualRun <- worker.tick
          afterPunctualRun <- runtime.state
        yield
          assert(lateRun.isDefined)
          assertEquals(repeatedRun, None)
          assertEquals(
            afterLateRun.getOrElse(EntityName("generatedReport"), Map.empty).size,
            1
          )
          assertEquals(queuedRunTimes(afterLateRun), List(nextDeclaredRunAt))
          assert(punctualRun.isDefined)
          assertEquals(
            queuedRunTimes(afterPunctualRun),
            List(nextDeclaredRunAt.plusMillis(1.day.toMillis))
          )
      }
    yield ()

  test("an admin retry of a cron keeps the time its original job declared"):
    val declaredInterval = 1.day.toMillis
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          realNow <- IO.realTime.map(_.toMillis)
          declaredRunAt = Instant.ofEpochMilli(realNow + declaredInterval)
          failingWorker = new JobWorker[Unit](
            runtime,
            Map(BuiltInJobTypes.CronExecution -> new RefusingCronHandler),
            (),
            clock = IO.pure(declaredRunAt)
          )
          _ <- runtime.append(
            EventDraft.CronScheduled(
              drafts = List(
                EventDraft
                  .createEntity[GeneratedReport](NewGeneratedReport(reportId = "retried-cron"))
                  .draft
              ),
              firstRunAt = declaredRunAt,
              intervalMs = declaredInterval,
              groupKey = "retried-cron"
            )
          )
          _ <- failingWorker.tick
          original <- runtime.state.map(soleJob)
          _ = assert(isFailed(original), s"expected a failed cron, got ${original.status}")
          _ <- MarcelServer.retryAdminJob(runtime, original.id.value)
          // The runtime's own worker runs the retry, which is due at once.
          afterRetry <- awaitState(
            runtime,
            state =>
              queuedRunTimes(state).nonEmpty && state
                .getOrElse(EntityName("generatedReport"), Map.empty)
                .size == 1,
            remaining = 100
          )
        yield assertEquals(
          queuedRunTimes(afterRetry),
          List(declaredRunAt.plusMillis(declaredInterval))
        )
      }
    yield ()

  test("a due cron fires once and its successor follows the declared schedule"):
    val queuedAt = Instant.parse("2026-05-18T14:00:00Z")
    val startedAt = Instant.parse("2026-05-18T15:00:00Z")
    val day = 1.day.toMillis
    val week = 7.days.toMillis
    def report(key: String): EventDraft =
      EventDraft.createEntity[GeneratedReport](NewGeneratedReport(reportId = key)).draft
    val crons = List(
      AppCron.dailyAt(9, 0, key = "daily")(report("daily")),
      AppCron.weeklyOn(DayOfWeek.MONDAY, 9, 0, key = "weekly")(report("weekly")),
      AppCron.every(1.day, key = "every")(report("every")),
      AppCron.dailyAt(9, 0, key = "weekly-made-daily")(report("weekly-made-daily")),
      AppCron.every(1.hour, key = "daily-made-hourly")(report("daily-made-hourly"))
    )
    val queuedIntervals = Map(
      "daily" -> day,
      "weekly" -> week,
      "every" -> day,
      "weekly-made-daily" -> week,
      "daily-made-hourly" -> day,
      "undeclared" -> day
    )
    for
      base <- freshOpts
      clock = new MovableClock(startedAt)
      undeclared = base.copy(
        commandPorts = CommandPortRegistry(ClockPorts(clock)),
        handlers = Nil,
        queries = Nil,
        webhooks = Nil,
        startJobWorker = false
      )
      declared = undeclared.copy(crons = crons)
      _ <- Runtime
        .create(undeclared)
        .use(runtime =>
          queuedIntervals.toList.traverse((key, intervalMs) =>
            runtime.append(
              EventDraft.CronScheduled(
                drafts = List(report(key)),
                firstRunAt = queuedAt,
                intervalMs = intervalMs,
                groupKey = key
              )
            )
          )
        )
      _ <- Runtime.create(declared).use { runtime =>
        val worker =
          Runtime.handDrivenWorkers(runtime, declared, IO(clock.currentInstant)).everyJob
        for
          atBoot <- runtime.state
          _ <- worker.tick.replicateA_(queuedIntervals.size)
          afterRun <- runtime.state
        yield
          assertEquals(
            queuedRunTimesByKey(atBoot),
            queuedIntervals.map((key, _) => key -> List(queuedAt))
          )
          assertEquals(
            afterRun.getOrElse(EntityName("generatedReport"), Map.empty).size,
            queuedIntervals.size
          )
          assertEquals(
            queuedRunTimesByKey(afterRun),
            Map(
              "daily" -> List(Instant.parse("2026-05-19T12:00:00Z")),
              "weekly" -> List(Instant.parse("2026-05-25T12:00:00Z")),
              "every" -> List(Instant.parse("2026-05-19T14:00:00Z")),
              "weekly-made-daily" -> List(Instant.parse("2026-05-19T12:00:00Z")),
              "daily-made-hourly" -> List(Instant.parse("2026-05-18T16:00:00Z")),
              "undeclared" -> List(Instant.parse("2026-05-19T14:00:00Z"))
            )
          )
      }
    yield ()

  test("a redeploy moves a queued AppCron to its new schedule and keeps the unchanged ones"):
    val scope = AsyncWriteScope(entities = Set(EntityName("generatedReport")))
    def report(key: String): EventDraft =
      EventDraft.createEntity[GeneratedReport](NewGeneratedReport(reportId = key)).draft
    val before = List(
      AppCron.dailyAt(9, 0, key = "moved", remainingRuns = Some(5), systemWriteScope = scope)(
        report("moved")
      ),
      AppCron.dailyAt(9, 0, key = "same", systemWriteScope = scope)(report("same")),
      AppCron.every(1.day, key = "faster", systemWriteScope = scope)(report("faster")),
      AppCron.every(2.hours, key = "same-interval", systemWriteScope = scope)(
        report("same-interval")
      ),
      AppCron.weeklyOn(DayOfWeek.MONDAY, 9, 0, key = "moved-weekly", systemWriteScope = scope)(
        report("moved-weekly")
      ),
      AppCron.weeklyOn(DayOfWeek.MONDAY, 9, 0, key = "same-weekly", systemWriteScope = scope)(
        report("same-weekly")
      )
    )
    val after = List(
      AppCron.dailyAt(13, 30, key = "moved", remainingRuns = Some(5), systemWriteScope = scope)(
        report("moved")
      ),
      before(1),
      AppCron.every(1.hour, key = "faster", systemWriteScope = scope)(report("faster")),
      before(3),
      AppCron.weeklyOn(DayOfWeek.TUESDAY, 9, 0, key = "moved-weekly", systemWriteScope = scope)(
        report("moved-weekly")
      ),
      before(5)
    )
    for
      base <- freshOpts
      clock = new MovableClock(Instant.parse("2026-05-18T10:00:00Z"))
      original = base.copy(
        commandPorts = CommandPortRegistry(ClockPorts(clock)),
        handlers = Nil,
        queries = Nil,
        webhooks = Nil,
        startJobWorker = false,
        crons = before
      )
      _ <- Runtime.create(original).use_
      _ <- IO(clock.moveTo(Instant.parse("2026-05-18T11:00:00Z")))
      expected = Map(
        "moved" -> List(Instant.parse("2026-05-18T16:30:00Z")),
        "same" -> List(Instant.parse("2026-05-18T12:00:00Z")),
        "faster" -> List(Instant.parse("2026-05-18T12:00:00Z")),
        "same-interval" -> List(Instant.parse("2026-05-18T12:00:00Z")),
        "moved-weekly" -> List(Instant.parse("2026-05-19T12:00:00Z")),
        "same-weekly" -> List(Instant.parse("2026-05-18T12:00:00Z"))
      )
      redeployed <- Runtime.create(original.copy(crons = after)).use(_.state.map(rowsInMemory))
      _ <- IO(clock.moveTo(Instant.parse("2026-05-18T11:30:00Z")))
      rebooted <- Runtime.create(original.copy(crons = after)).use(_.state.map(rowsInMemory))
    yield
      assertEquals(queuedRunTimesByKey(redeployed), expected)
      assertEquals(jobs(redeployed).count(_.status.isInstanceOf[JobStatus.Cancelled]), 3)
      assertEquals(jobs(rebooted).size, jobs(redeployed).size)
      assertEquals(queuedRunTimesByKey(rebooted), expected)

  test("the next cron run is the first declared occurrence after the start"):
    val scheduledFor = Instant.parse("2026-05-18T12:00:00Z")
    def nextAfter(startedAt: String): Instant =
      CronExecution.nextRunAt(scheduledFor, 1.day.toMillis, Instant.parse(startedAt))
    val nextDay = Instant.parse("2026-05-19T12:00:00Z")
    assertEquals(nextAfter("2026-05-18T12:00:00Z"), nextDay)
    assertEquals(nextAfter("2026-05-18T14:00:00Z"), nextDay)
    assertEquals(nextAfter("2026-05-18T11:59:59Z"), nextDay)
    assertEquals(nextAfter("2026-05-19T12:00:00Z"), Instant.parse("2026-05-20T12:00:00Z"))
    assertEquals(nextAfter("2026-05-21T14:00:00Z"), Instant.parse("2026-05-22T12:00:00Z"))

  test("cron execution with invalid draft marks job Failed and does not schedule next run"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          // Keep the runtime's auto-started production worker asleep while this test drives the
          // explicit worker with a fake clock, so the assertion observes this tick's claim.
          firstRunAt <- IO.realTime.map(_.toMillis + 60000L)
          clockRef = new AtomicLong(firstRunAt)
          clockIo = IO.delay(Instant.ofEpochMilli(clockRef.get()))
          worker = new JobWorker[Unit](
            runtime,
            Map(BuiltInJobTypes.CronExecution -> new CronExecutionJobHandler(Nil)),
            (),
            clock = clockIo
          )
          _ <- runtime.append(
            EventDraft.CronScheduled(
              drafts = List(invalidGeneratedReportDraft),
              firstRunAt = Instant.ofEpochMilli(firstRunAt),
              intervalMs = 60000L,
              remainingRuns = Some(1),
              groupKey = "invalid-cron"
            )
          )
          dispatched <- worker.tick
          state <- runtime.state
        yield
          assert(dispatched.isDefined)
          val job = soleJob(state)
          assertEquals(job.jobType, BuiltInJobTypes.CronExecution)
          assert(isFailed(job), s"expected failed cron execution, got ${job.status}")
          assertEquals(jobs(state).size, 1)
          assertEquals(state.getOrElse(EntityName("generatedReport"), Map.empty).size, 0)
      }
    yield ()
