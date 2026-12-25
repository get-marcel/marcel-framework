package marcel.test

import java.time.Instant

import io.circe.{Codec, Json}
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.read.*
import marcel.effects.RetryPolicy
import marcel.jobs.*
import munit.FunSuite

/** The `*FromJson` bridge on `JobHandler` — the boundary the worker crosses on every lifecycle
  * hook. Each one decodes the persisted payload, binds the schema-typed db, and delegates. Two
  * things must hold for every one of them: a payload that no longer fits the handler's type is a
  * PERMANENT failure naming the job type (it will never decode, so retrying is pointless), and the
  * decoded value must actually reach the hook.
  *
  * `JobWorkerSpec` drives these through a live `Runtime`; here they are exercised directly, so a
  * regression in the decode branch (silently returning `Right(Nil)`, or a retryable error that
  * loops forever) is caught by name.
  */
class JobHandlerFromJsonSpec extends FunSuite:

  final case class ReportJob(reportId: String, rows: Int) derives Codec.AsObject

  private val trackedJobId = RefTo[TrackedJob]("job-1")

  private def ctx(attemptNumber: Int = 1): JobCtx =
    JobCtx(
      trackedJobId = trackedJobId,
      attemptNumber = attemptNumber,
      startedAt = Instant.ofEpochMilli(1_000L),
      principal = JobPrincipal.unprivilegedSystem,
      idempotencyKey = trackedJobId.value
    )

  private def draft(marker: String): EventDraft =
    EventDraft.EntityCreated(EntityName("auditEntry"), Map("marker" -> Json.fromString(marker)))

  /** Records what each hook received, so the tests can assert the decoded value and the context
    * really crossed the bridge instead of only checking the returned drafts.
    */
  private final class RecordingHandler(
      override val retryPolicy: RetryPolicy = RetryPolicy.default
  ) extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    var seen: List[String] = Nil

    def handle(job: ReportJob, jobCtx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

    override def startedDrafts(job: ReportJob, jobCtx: JobCtx)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      seen = seen :+ s"started:${job.reportId}:${jobCtx.attemptNumber}"
      List(draft(s"started-${job.reportId}"))

    override def succeededDrafts(job: ReportJob, jobCtx: JobCtx, finishedAt: Instant)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      seen = seen :+ s"succeeded:${job.reportId}:${finishedAt.toEpochMilli}"
      List(draft(s"succeeded-${job.reportId}"))

    override def failedDrafts(
        job: ReportJob,
        jobCtx: JobCtx,
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant]
    )(using db: TypedDb[Any]): List[EventDraft] =
      seen = seen :+ s"failed:${job.reportId}:${error.message}:${retryAt.map(_.toEpochMilli)}"
      List(draft(s"failed-${job.reportId}"))

    override def terminalFailureDrafts(
        job: ReportJob,
        jobCtx: JobCtx,
        error: JobError,
        finishedAt: Instant
    )(using db: TypedDb[Any]): List[EventDraft] =
      seen = seen :+ s"terminal:${job.reportId}:${error.message}"
      List(draft(s"terminal-${job.reportId}"))

  /** The base-class defaults, untouched — every hook returns no drafts. */
  private final class DefaultsHandler
      extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    def handle(job: ReportJob, jobCtx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

  private val payload: Json = ReportJob("r-1", rows = 10).asJson
  private val undecodablePayload: Json = Json.obj("reportId" -> Json.fromInt(7))
  private val emptyDb: RawDb = Map.empty

  private def permanentMessage(result: Either[JobError, ?]): String =
    result match
      case Left(error: JobError.Permanent) => error.message
      case Left(other) => fail(s"expected a Permanent failure, got $other")
      case Right(value) => fail(s"expected a Permanent failure, got Right($value)")

  private def markersOf(result: Either[JobError, List[EventDraft]]): List[String] =
    result match
      case Right(drafts) =>
        drafts.map {
          case EventDraft.EntityCreated(_, data, _) =>
            data.get("marker").flatMap(_.asString).getOrElse("<no marker>")
          case other => fail(s"expected an EntityCreated draft, got $other")
        }
      case Left(error) => fail(s"expected drafts, got $error")

  // startedDraftsFromJson

  test("startedDraftsFromJson decodes the payload and returns the handler's drafts"):
    val handler = new RecordingHandler()
    assertEquals(
      markersOf(handler.startedDraftsFromJson(payload, ctx(), TypedDb.detached(emptyDb))),
      List("started-r-1")
    )

  test("startedDraftsFromJson passes the decoded job and the context through"):
    val handler = new RecordingHandler()
    val _ =
      handler.startedDraftsFromJson(payload, ctx(attemptNumber = 3), TypedDb.detached(emptyDb))
    assertEquals(handler.seen, List("started:r-1:3"))

  test("startedDraftsFromJson fails permanently, naming the job type, on an undecodable payload"):
    val handler = new RecordingHandler()
    val message =
      permanentMessage(
        handler.startedDraftsFromJson(undecodablePayload, ctx(), TypedDb.detached(emptyDb))
      )
    assert(message.startsWith("payload decode failed for ReportJob: "), message)

  test("a decode failure never reaches the handler hook"):
    val handler = new RecordingHandler()
    val _ = handler.startedDraftsFromJson(undecodablePayload, ctx(), TypedDb.detached(emptyDb))
    assertEquals(handler.seen, Nil)

  test("startedDraftsFromJson defaults to no drafts when the handler does not override the hook"):
    assertEquals(
      new DefaultsHandler().startedDraftsFromJson(payload, ctx(), TypedDb.detached(emptyDb)),
      Right(Nil)
    )

  // succeededDraftsFromJson

  test("succeededDraftsFromJson returns the handler's success drafts"):
    val handler = new RecordingHandler()
    assertEquals(
      markersOf(
        handler.succeededDraftsFromJson(
          payload,
          ctx(),
          finishedAt = Instant.ofEpochMilli(2_000L),
          TypedDb.detached(emptyDb)
        )
      ),
      List("succeeded-r-1")
    )

  test("succeededDraftsFromJson forwards the finish timestamp"):
    val handler = new RecordingHandler()
    val _ = handler.succeededDraftsFromJson(
      payload,
      ctx(),
      finishedAt = Instant.ofEpochMilli(2_000L),
      TypedDb.detached(emptyDb)
    )
    assertEquals(handler.seen, List("succeeded:r-1:2000"))

  test("succeededDraftsFromJson fails permanently on an undecodable payload"):
    val message = permanentMessage(
      new RecordingHandler()
        .succeededDraftsFromJson(
          undecodablePayload,
          ctx(),
          Instant.ofEpochMilli(2_000L),
          TypedDb.detached(emptyDb)
        )
    )
    assert(message.startsWith("payload decode failed for ReportJob: "), message)

  test("succeededDraftsFromJson defaults to no drafts"):
    assertEquals(
      new DefaultsHandler()
        .succeededDraftsFromJson(
          payload,
          ctx(),
          Instant.ofEpochMilli(2_000L),
          TypedDb.detached(emptyDb)
        ),
      Right(Nil)
    )

  // failedDraftsFromJson

  test("failedDraftsFromJson returns the handler's failure drafts"):
    val handler = new RecordingHandler()
    assertEquals(
      markersOf(
        handler.failedDraftsFromJson(
          payload,
          ctx(),
          JobError.Retryable("smtp timeout"),
          finishedAt = Instant.ofEpochMilli(2_000L),
          retryAt = Some(Instant.ofEpochMilli(3_000L)),
          TypedDb.detached(emptyDb)
        )
      ),
      List("failed-r-1")
    )

  test("failedDraftsFromJson forwards the error and the scheduled retry instant"):
    val handler = new RecordingHandler()
    val _ = handler.failedDraftsFromJson(
      payload,
      ctx(),
      JobError.Retryable("smtp timeout"),
      Instant.ofEpochMilli(2_000L),
      Some(Instant.ofEpochMilli(3_000L)),
      TypedDb.detached(emptyDb)
    )
    assertEquals(handler.seen, List("failed:r-1:smtp timeout:Some(3000)"))

  test("failedDraftsFromJson signals a terminal failure by passing no retry instant"):
    val handler = new RecordingHandler()
    val _ = handler.failedDraftsFromJson(
      payload,
      ctx(),
      JobError.Permanent("bad request"),
      Instant.ofEpochMilli(2_000L),
      None,
      TypedDb.detached(emptyDb)
    )
    assertEquals(handler.seen, List("failed:r-1:bad request:None"))

  test("failedDraftsFromJson fails permanently on an undecodable payload"):
    val message = permanentMessage(
      new RecordingHandler().failedDraftsFromJson(
        undecodablePayload,
        ctx(),
        JobError.Retryable("x"),
        Instant.ofEpochMilli(2_000L),
        None,
        TypedDb.detached(emptyDb)
      )
    )
    assert(message.startsWith("payload decode failed for ReportJob: "), message)

  // terminalFailureDraftsFromJson

  test("terminalFailureDraftsFromJson returns the handler's compensation drafts"):
    val handler = new RecordingHandler()
    assertEquals(
      markersOf(
        handler.terminalFailureDraftsFromJson(
          payload,
          ctx(),
          JobError.Permanent("gave up"),
          finishedAt = Instant.ofEpochMilli(2_000L),
          TypedDb.detached(emptyDb)
        )
      ),
      List("terminal-r-1")
    )

  test("terminalFailureDraftsFromJson forwards the terminal error"):
    val handler = new RecordingHandler()
    val _ = handler.terminalFailureDraftsFromJson(
      payload,
      ctx(),
      JobError.Permanent("gave up"),
      Instant.ofEpochMilli(2_000L),
      TypedDb.detached(emptyDb)
    )
    assertEquals(handler.seen, List("terminal:r-1:gave up"))

  test("terminalFailureDraftsFromJson is separate from failedDrafts, not a wrapper around it"):
    // The worker degrades by retrying with `failedDrafts` alone when the terminal batch is
    // rejected, which only works if the two hooks are genuinely independent.
    val handler = new RecordingHandler()
    val _ = handler.terminalFailureDraftsFromJson(
      payload,
      ctx(),
      JobError.Permanent("gave up"),
      Instant.ofEpochMilli(2_000L),
      TypedDb.detached(emptyDb)
    )
    assertEquals(handler.seen.count(_.startsWith("failed:")), 0)

  test("terminalFailureDraftsFromJson fails permanently on an undecodable payload"):
    val message = permanentMessage(
      new RecordingHandler().terminalFailureDraftsFromJson(
        undecodablePayload,
        ctx(),
        JobError.Permanent("x"),
        Instant.ofEpochMilli(2_000L),
        TypedDb.detached(emptyDb)
      )
    )
    assert(message.startsWith("payload decode failed for ReportJob: "), message)

  test("terminalFailureDrafts defaults to no compensation"):
    assertEquals(
      new DefaultsHandler().terminalFailureDraftsFromJson(
        payload,
        ctx(),
        JobError.Permanent("x"),
        Instant.ofEpochMilli(2_000L),
        TypedDb.detached(emptyDb)
      ),
      Right(Nil)
    )

  // retryAtFromJson

  test("retryAtFromJson schedules the next attempt from the handler's retry policy"):
    val handler = new RecordingHandler(RetryPolicy.fixed(maxAttempts = 3, delayMs = 500L))
    assertEquals(
      handler.retryAtFromJson(
        payload,
        ctx(attemptNumber = 1),
        finishedAt = Instant.ofEpochMilli(2_000L),
        TypedDb.detached(emptyDb)
      ),
      Right(Some(Instant.ofEpochMilli(2_500L)))
    )

  test("retryAtFromJson stops scheduling once the attempt budget is spent"):
    val handler = new RecordingHandler(RetryPolicy.fixed(maxAttempts = 3, delayMs = 500L))
    assertEquals(
      handler.retryAtFromJson(
        payload,
        ctx(attemptNumber = 3),
        finishedAt = Instant.ofEpochMilli(2_000L),
        TypedDb.detached(emptyDb)
      ),
      Right(None)
    )

  test("a no-retry policy never schedules a next attempt"):
    val handler = new RecordingHandler(RetryPolicy.none)
    assertEquals(
      handler.retryAtFromJson(
        payload,
        ctx(attemptNumber = 1),
        finishedAt = Instant.ofEpochMilli(2_000L),
        TypedDb.detached(emptyDb)
      ),
      Right(None)
    )

  test("retryAtFromJson fails permanently on an undecodable payload"):
    val message = permanentMessage(
      new RecordingHandler()
        .retryAtFromJson(
          undecodablePayload,
          ctx(),
          Instant.ofEpochMilli(2_000L),
          TypedDb.detached(emptyDb)
        )
    )
    assert(message.startsWith("payload decode failed for ReportJob: "), message)

  // mandatoryStartedDrafts — the framework-owned subset that survives rejection
  // of app-authored preparation drafts.

  test("mandatoryStartedDrafts keeps this job's own skip event"):
    val handler = new DefaultsHandler()
    val skip = EventDraft.JobSkipped(trackedJobId, "already done", Instant.ofEpochMilli(1_000L))
    assertEquals(handler.mandatoryStartedDrafts(List(skip), ctx()), List(skip))

  test("mandatoryStartedDrafts drops app-authored drafts that are not job lifecycle"):
    val handler = new DefaultsHandler()
    val skip = EventDraft.JobSkipped(trackedJobId, "already done", Instant.ofEpochMilli(1_000L))
    assertEquals(
      handler.mandatoryStartedDrafts(List(draft("app-authored"), skip, draft("more")), ctx()),
      List(skip)
    )

  test("mandatoryStartedDrafts ignores a skip event belonging to a different job"):
    val handler = new DefaultsHandler()
    val otherJobSkip =
      EventDraft.JobSkipped(RefTo[TrackedJob]("job-2"), "other", Instant.ofEpochMilli(1_000L))
    assertEquals(handler.mandatoryStartedDrafts(List(otherJobSkip), ctx()), Nil)

  test("mandatoryStartedDrafts on an empty batch is empty"):
    assertEquals(new DefaultsHandler().mandatoryStartedDrafts(Nil, ctx()), Nil)

  // dataMode — how a handler's job type decides the persisted-payload contract

  test("an app job type is captured-at-request"):
    assertEquals(new DefaultsHandler().dataMode, PersistedAsyncDataMode.CapturedAtRequest)

  test("an app handler accepts only the captured-at-request persisted mode"):
    val handler = new DefaultsHandler()
    assertEquals(
      handler.acceptsPersistedDataMode(PersistedAsyncDataMode.CapturedAtRequest),
      true
    )
    assertEquals(handler.acceptsPersistedDataMode(PersistedAsyncDataMode.BuiltInJob), false)

  test("a job type spelled like a built-in job is still an app job"):
    // Provenance, not naming: choosing the reserved-looking prefix must not grant carrier status.
    final class LookalikeHandler
        extends SingleStepJobHandler[Any, Unit, ReportJob]("__marcel.NotReal"):
      def handle(job: ReportJob, jobCtx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: marcel.effects.IdempotentWriteEffect
      ): Either[JobError, List[EventDraft]] = Right(Nil)
    assertEquals(new LookalikeHandler().dataMode, PersistedAsyncDataMode.CapturedAtRequest)
