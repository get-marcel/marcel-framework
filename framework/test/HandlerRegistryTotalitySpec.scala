package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Codec, Json}
import io.circe.syntax.*
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.events.*
import marcel.evolution.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.effects.*
import marcel.events.{EventCtx, EventHandler}
import marcel.jobs.*
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import java.time.LocalDate
import scala.concurrent.duration.*
import marcel.test.ProviderPhase.withConstantCompletion

class HandlerRegistryTotalitySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 20.seconds

  case class PingRequested(value: String) extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[PingRequested] =
    EffectRequested.captured[PingRequested](EffectDeliveryMode.AtMostOnce)

  case class TestJob(value: String) derives Codec.AsObject

  case class TestEvent(value: String) extends AppEvent derives MarcelCodec
  given AppEventMeta[TestEvent] = AppEvent.derived[TestEvent]

  final class PingHandler extends EffectHandler[Any, Unit, PingRequested, TestRefusal]:
    def callProvider(req: PingRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] = withConstantCompletion(
      Right(Nil)
    )

    def onTerminalFailure(
        req: PingRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

    def onNeedsManualReconciliation(
        req: PingRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  final class TestJobHandler(overrideType: String = "TestJob")
      extends SingleStepJobHandler[Any, Unit, TestJob](overrideType):
    def handle(job: TestJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

  final class TestEventHandler extends EventHandler[Any, Unit, TestEvent]("test"):
    def handle(event: TestEvent, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

  private def options(
      path: Path,
      effectHandlers: List[EffectHandler[?, Unit, ?, ?]] = Nil,
      eventHandlers: List[EventHandler[?, Unit, ?]] = Nil,
      jobHandlers: List[JobHandler[?, Unit, ?]] = Nil,
      migrations: List[Migration[?]] = Nil
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = path,
      entities = Nil,
      commandPorts = CommandPortRegistry(()),
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      effectHandlers = effectHandlers,
      eventHandlers = eventHandlers,
      jobHandlers = jobHandlers,
      migrations = migrations
    )

  private def tempLog(prefix: String): IO[Path] = IO(JFiles.createTempFile(prefix, ".db"))

  private def bootFailure(opts: RuntimeOptions[Unit, Unit, Unit]): IO[Throwable] =
    Runtime.create(opts).use(_ => IO.unit).attempt.flatMap {
      case Left(error) => IO.pure(error)
      case Right(_) => IO.raiseError(new AssertionError("expected Runtime.create to fail"))
    }

  private def appendFailure(io: IO[?]): IO[CommandRejectedError] =
    io.attempt.flatMap {
      case Left(error: CommandRejectedError) => IO.pure(error)
      case Left(other) => IO.raiseError(new AssertionError(s"unexpected error: $other", other))
      case Right(_) => IO.raiseError(new AssertionError("expected append to fail"))
    }

  private def envelope(id: String, t: Long = 1000L): EventEnvelope =
    EventEnvelope(EventId(id), Instant.ofEpochMilli(t), TxnId(s"txn-$id"), None)

  private def seed(path: Path, events: List[Event]): IO[Unit] =
    EventStore.open(path).use(_.append(events).void)

  test("duplicate effect and app job types fail boot with actionable errors"):
    for
      effectPath <- tempLog("duplicate-effect-handler-")
      effectError <- bootFailure(
        options(effectPath, effectHandlers = List(new PingHandler, new PingHandler))
      )
      jobPath <- tempLog("duplicate-job-handler-")
      jobError <- bootFailure(
        options(jobPath, jobHandlers = List(new TestJobHandler, new TestJobHandler))
      )
    yield
      assert(effectError.getMessage.contains("PingRequested"), effectError.getMessage)
      assert(effectError.getMessage.contains("registered more than once"), effectError.getMessage)
      assert(jobError.getMessage.contains("TestJob"), jobError.getMessage)
      assert(jobError.getMessage.contains("registered more than once"), jobError.getMessage)

  test("app job types cannot collide with framework built-ins"):
    for
      path <- tempLog("built-in-job-collision-")
      error <- bootFailure(
        options(
          path,
          jobHandlers = List(new TestJobHandler(BuiltInJobTypes.EffectExecution))
        )
      )
    yield
      assert(error.getMessage.contains(BuiltInJobTypes.EffectExecution), error.getMessage)
      assert(error.getMessage.contains("framework built-in"), error.getMessage)

  test("duplicate event handler keys and EventHandling collisions fail boot"):
    for
      collisionPath <- tempLog("event-handling-collision-")
      collision <- bootFailure(
        options(
          collisionPath,
          jobHandlers = List(new TestJobHandler(BuiltInJobTypes.EventHandling))
        )
      )
      eventPath <- tempLog("duplicate-event-handler-")
      duplicateEvent <- bootFailure(
        options(eventPath, eventHandlers = List(new TestEventHandler, new TestEventHandler))
      )
    yield
      assert(collision.getMessage.contains("framework built-in"), collision.getMessage)
      assert(
        duplicateEvent.getMessage.contains("Duplicate EventHandler keys"),
        duplicateEvent.getMessage
      )

  test("worker registration ignores effect handlers stored under a noncanonical job key"):
    for
      path <- tempLog("wrong-effect-execution-key-")
      error <- Runtime.create(options(path)).use { runtime =>
        val effectHandlers = Map("PingRequested" -> new PingHandler)
        val wrongKeyHandler = new EffectExecutionJobHandler[Unit](
          EffectHandlerRegistry(effectHandlers.values.toList, FrameworkEffects.none),
          marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
        )
        val _ = new JobWorker[Unit](runtime, Map("wrong-key" -> wrongKeyHandler), ())
        appendFailure(runtime.append(EffectRequested.toDraft(PingRequested("x"))))
      }
    yield assertEquals(error.errors.map(OperationError.code), List("EFFECT_HANDLER_UNREGISTERED"))

  test("manual effect-worker registration exposes its delivery modes to append validation"):
    for
      path <- tempLog("manual-effect-mode-registry-")
      error <- Runtime.create(options(path)).use { runtime =>
        val effectHandlers = Map("PingRequested" -> new PingHandler)
        val effectJobHandler = new EffectExecutionJobHandler[Unit](
          EffectHandlerRegistry(effectHandlers.values.toList, FrameworkEffects.none),
          marcel.i18n.I18nCatalogs.sourceOnly(marcel.i18n.Locales.frameworkDefault)
        )
        val _ = new JobWorker[Unit](
          runtime,
          Map(BuiltInJobTypes.EffectExecution -> effectJobHandler),
          ()
        )
        appendFailure(
          runtime.append(
            EventDraft.EffectRequested(
              effectType = "PingRequested",
              payload = Json.obj(),
              context = Nil,
              deliveryMode = EffectDeliveryMode.ProviderIdempotent
            )
          )
        )
      }
    yield assertEquals(error.errors.map(OperationError.code), List("EFFECT_DELIVERY_MODE_MISMATCH"))

  test("append rejects unregistered effects and jobs"):
    for
      path <- tempLog("append-unregistered-work-")
      _ <- Runtime.create(options(path)).use { runtime =>
        for
          effectError <- appendFailure(
            runtime.append(EffectRequested.toDraft(PingRequested("x")))
          )
          jobError <- appendFailure(
            runtime.append(
              EventDraft.JobRequested(
                "MissingJob",
                Json.obj(),
                Nil,
                runAt = Instant.ofEpochMilli(Long.MaxValue)
              )
            )
          )
          directEffectJobError <- appendFailure(
            runtime.append(
              EventDraft.JobRequested(
                BuiltInJobTypes.EffectExecution,
                Json.obj(), // deliberately malformed, and no live effect worker exists
                Nil,
                runAt = Instant.ofEpochMilli(Long.MaxValue)
              )
            )
          )
          directEventJobError <- appendFailure(
            runtime.append(
              EventDraft.JobRequested(
                BuiltInJobTypes.EventHandling,
                Json.obj(),
                Nil,
                runAt = Instant.ofEpochMilli(Long.MaxValue)
              )
            )
          )
          directDelayedJobError <- appendFailure(
            runtime.append(
              EventDraft.JobRequested(
                BuiltInJobTypes.DelayedEmission,
                Json.obj(),
                Nil,
                runAt = Instant.ofEpochMilli(Long.MaxValue)
              )
            )
          )
          directCronJobError <- appendFailure(
            runtime.append(
              EventDraft.JobRequested(
                BuiltInJobTypes.CronExecution,
                Json.obj(),
                Nil,
                runAt = Instant.ofEpochMilli(Long.MaxValue)
              )
            )
          )
          directTemporalJobError <- appendFailure(
            runtime.append(
              EventDraft.JobRequested(
                BuiltInJobTypes.TemporalRuleExecution,
                Json.obj(),
                Nil,
                runAt = Instant.ofEpochMilli(Long.MaxValue)
              )
            )
          )
        yield
          assertEquals(
            effectError.errors.map(OperationError.code),
            List("EFFECT_HANDLER_UNREGISTERED")
          )
          assertEquals(
            jobError.errors.map(OperationError.code),
            List("JOB_HANDLER_UNREGISTERED")
          )
          assertEquals(
            directEffectJobError.errors.map(OperationError.code),
            List("JOB_TYPE_RESERVED")
          )
          assertEquals(
            List(
              directEventJobError,
              directDelayedJobError,
              directCronJobError,
              directTemporalJobError
            ).flatMap(_.errors.map(OperationError.code)),
            List.fill(4)("JOB_TYPE_RESERVED")
          )
      }
    yield ()

  test("raw reserved jobs report only the reserved-type error even with a mismatched data mode"):
    for
      path <- tempLog("reserved-job-data-mode-")
      _ <- Runtime.create(options(path)).use { runtime =>
        appendFailure(
          runtime.append(
            EventDraft.JobRequested(
              BuiltInJobTypes.EffectExecution,
              Json.obj(),
              Nil,
              runAt = Instant.ofEpochMilli(Long.MaxValue),
              dataMode = PersistedAsyncDataMode.LatestAtEachAttempt
            )
          )
        ).map { error =>
          assertEquals(error.errors.map(OperationError.code), List("JOB_TYPE_RESERVED"))
          assert(!error.errors.exists(OperationError.code(_) == "JOB_DATA_MODE_MISMATCH"))
        }
      }
    yield ()

  test("nested delayed and cron drafts are checked before scheduling"):
    val missing = EventDraft.JobRequested(
      "MissingJob",
      Json.obj(),
      Nil,
      runAt = Instant.ofEpochMilli(Long.MaxValue)
    )
    for
      path <- tempLog("nested-unregistered-work-")
      _ <- Runtime.create(options(path)).use { runtime =>
        for
          delayed <- appendFailure(
            runtime.append(
              EventDraft.DelayedEmission(List(missing), runAt = Instant.ofEpochMilli(Long.MaxValue))
            )
          )
          cron <- appendFailure(
            runtime.append(
              EventDraft.CronScheduled(
                List(missing),
                firstRunAt = Instant.ofEpochMilli(Long.MaxValue),
                intervalMs = 60000L
              )
            )
          )
        yield
          assert(delayed.errors.exists(OperationError.code(_) == "JOB_HANDLER_UNREGISTERED"))
          assert(cron.errors.exists(OperationError.code(_) == "JOB_HANDLER_UNREGISTERED"))
      }
    yield ()

  object MissingEffectMigration extends Migration[Any]:
    val date: LocalDate = LocalDate.of(2026, 7, 14)
    val slug: String = "missing_effect_handler"
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] = List(EffectRequested.toDraft(PingRequested("migration")))

  object ReservedJobMigration extends Migration[Any]:
    val date: LocalDate = LocalDate.of(2026, 7, 15)
    val slug: String = "reserved_job_type"
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft.JobRequested(
          BuiltInJobTypes.TemporalRuleExecution,
          Json.obj(),
          Nil,
          runAt = Instant.ofEpochMilli(Long.MaxValue)
        )
      )

  object OutOfScopeJobMigration extends Migration[Any]:
    val date: LocalDate = LocalDate.of(2026, 7, 15)
    val slug: String = "out_of_scope_job"
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft.JobRequested(
          "TestJob",
          TestJob("migration").asJson,
          Nil,
          runAt = Instant.ofEpochMilli(Long.MaxValue)
        )
      )

  test("migration output cannot append work without a handler"):
    for
      path <- tempLog("migration-unregistered-work-")
      error <- bootFailure(options(path, migrations = List(MissingEffectMigration)))
      reservedPath <- tempLog("migration-reserved-job-")
      reserved <- bootFailure(options(reservedPath, migrations = List(ReservedJobMigration)))
    yield
      assert(error.getMessage.contains("EFFECT_HANDLER_UNREGISTERED"), error.getMessage)
      assert(error.getMessage.contains("PingRequested"), error.getMessage)
      assert(reserved.getMessage.contains("JOB_TYPE_RESERVED"), reserved.getMessage)
      assert(reserved.getMessage.contains("framework-reserved"), reserved.getMessage)

  test("migration async scope bounds directly enqueued work"):
    for
      path <- tempLog("migration-async-scope-")
      error <- bootFailure(
        options(
          path,
          jobHandlers = List(new TestJobHandler),
          migrations = List(OutOfScopeJobMigration)
        )
      )
    yield
      assert(error.getMessage.contains("ASYNC_WRITE_SCOPE_DENIED"), error.getMessage)
      assert(error.getMessage.contains("TestJob"), error.getMessage)

  test("bounded system authority does not exempt app jobs using the framework prefix"):
    val handler = new TestJobHandler("__marcel.custom")
    for
      path <- tempLog("prefixed-app-job-scope-")
      error <- Runtime.create(options(path, jobHandlers = List(handler))).use { runtime =>
        appendFailure(
          runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobRequested(
                "__marcel.custom",
                TestJob("scoped").asJson,
                Nil,
                runAt = Instant.ofEpochMilli(Long.MaxValue)
              )
            ),
            principal = JobPrincipal.unprivilegedSystem
          )
        )
      }
    yield assert(error.errors.exists(OperationError.code(_) == "ASYNC_WRITE_SCOPE_DENIED"))

  test("boot fails when nonterminal persisted effects or jobs lost their handlers"):
    val effectId = RefTo[TrackedEffect]("effect-active")
    val jobId = RefTo[TrackedJob]("job-active")
    for
      effectPath <- tempLog("active-effect-missing-handler-")
      _ <- seed(
        effectPath,
        List(
          Event.EffectRequested(
            envelope("effect-active"),
            effectId,
            "RemovedEffect",
            EffectDeliveryMode.AtMostOnce,
            None,
            Json.obj("value" -> "x".asJson),
            Nil,
            principal = JobPrincipal.anonymous
          )
        )
      )
      effectError <- bootFailure(options(effectPath))
      jobPath <- tempLog("active-job-missing-handler-")
      _ <- seed(
        jobPath,
        List(
          Event.JobRequested(
            envelope("job-active"),
            jobId,
            "RemovedJob",
            Json.obj("value" -> "x".asJson),
            Nil,
            Instant.ofEpochMilli(Long.MaxValue),
            "",
            0,
            principal = JobPrincipal.anonymous
          )
        )
      )
      jobError <- bootFailure(options(jobPath))
    yield
      assert(effectError.getMessage.contains("RemovedEffect"), effectError.getMessage)
      assert(effectError.getMessage.contains("nonterminal TrackedEffect"), effectError.getMessage)
      assert(jobError.getMessage.contains("RemovedJob"), jobError.getMessage)
      assert(jobError.getMessage.contains("nonterminal TrackedJob"), jobError.getMessage)

  test("terminal historical work does not require removed handlers"):
    val effectId = RefTo[TrackedEffect]("effect-terminal")
    val jobId = RefTo[TrackedJob]("job-terminal")
    val events = List[Event](
      Event.EffectRequested(
        envelope("effect-terminal", 1000L),
        effectId,
        "RemovedEffect",
        EffectDeliveryMode.AtMostOnce,
        None,
        Json.obj("bad-old-payload" -> true.asJson),
        Nil,
        principal = JobPrincipal.anonymous
      ),
      Event.EffectAttempted(
        envelope("effect-attempt", 1001L),
        effectId,
        1,
        jobId,
        1,
        Instant.ofEpochMilli(1001L)
      ),
      Event.EffectAttemptSucceeded(
        envelope("effect-done", 1002L),
        effectId,
        1,
        Instant.ofEpochMilli(1002L)
      ),
      Event.JobRequested(
        envelope("job-terminal", 1003L),
        jobId,
        "RemovedJob",
        Json.obj("bad-old-payload" -> true.asJson),
        Nil,
        Instant.ofEpochMilli(1003L),
        "",
        0,
        principal = JobPrincipal.anonymous
      ),
      Event.JobAttempted(
        envelope("job-attempt", 1004L),
        jobId,
        1,
        None,
        Instant.ofEpochMilli(1004L),
        None
      ),
      Event.JobSucceeded(envelope("job-done", 1005L), jobId, 1, Instant.ofEpochMilli(1005L))
    )
    for
      path <- tempLog("terminal-handler-removal-")
      _ <- seed(path, events)
      _ <- Runtime.create(options(path)).use(_ => IO.unit)
    yield ()

  test("boot fails loudly on malformed payload for active registered work"):
    val jobId = RefTo[TrackedJob]("job-malformed")
    for
      path <- tempLog("active-malformed-payload-")
      _ <- seed(
        path,
        List(
          Event.JobRequested(
            envelope("job-malformed"),
            jobId,
            "TestJob",
            Json.obj("wrong" -> 1.asJson),
            Nil,
            Instant.ofEpochMilli(Long.MaxValue),
            "",
            0,
            principal = JobPrincipal.anonymous
          )
        )
      )
      error <- bootFailure(options(path, jobHandlers = List(new TestJobHandler)))
    yield
      assert(error.getMessage.contains("malformed payload"), error.getMessage)
      assert(error.getMessage.contains("job-malformed"), error.getMessage)

  test("active EventHandling work requires its exact handler key"):
    val jobId = RefTo[TrackedJob]("event-handling-active")
    val payload = EventHandling(
      EventId("app-event-1"),
      "SomeEvent",
      "SomeEvent:removed-handler",
      Json.obj()
    ).asJson
    for
      path <- tempLog("active-event-handler-missing-")
      _ <- seed(
        path,
        List(
          Event.JobRequested(
            envelope("event-handling-active"),
            jobId,
            BuiltInJobTypes.EventHandling,
            payload,
            Nil,
            Instant.ofEpochMilli(Long.MaxValue),
            "",
            0,
            principal = JobPrincipal.anonymous
          )
        )
      )
      error <- bootFailure(options(path))
    yield
      assert(error.getMessage.contains("missing event handler key"), error.getMessage)
      assert(error.getMessage.contains("SomeEvent:removed-handler"), error.getMessage)

  test("active EventHandling validates event type and inner payload against the selected handler"):
    val handler = new TestEventHandler
    val eventType = summon[AppEventMeta[TestEvent]].eventType
    val handlerKey = s"$eventType:${handler.handlerKey}"

    def eventJob(id: String, declaredType: String, inner: Json): Event =
      Event.JobRequested(
        envelope(id),
        RefTo[TrackedJob](id),
        BuiltInJobTypes.EventHandling,
        EventHandling(EventId(s"source-$id"), declaredType, handlerKey, inner).asJson,
        Nil,
        Instant.ofEpochMilli(Long.MaxValue),
        "",
        0,
        principal = JobPrincipal.anonymous
      )

    for
      mismatchPath <- tempLog("event-handling-type-mismatch-")
      _ <- seed(
        mismatchPath,
        List(eventJob("event-mismatch", "OtherEvent", TestEvent("ok").asJson))
      )
      mismatch <- bootFailure(options(mismatchPath, eventHandlers = List(handler)))
      malformedPath <- tempLog("event-handling-inner-malformed-")
      _ <- seed(
        malformedPath,
        List(eventJob("event-malformed", eventType, Json.obj("wrong" -> 1.asJson)))
      )
      malformed <- bootFailure(options(malformedPath, eventHandlers = List(handler)))
    yield
      assert(mismatch.getMessage.contains("registered for"), mismatch.getMessage)
      assert(mismatch.getMessage.contains("OtherEvent"), mismatch.getMessage)
      assert(malformed.getMessage.contains("malformed inner payload"), malformed.getMessage)
      assert(malformed.getMessage.contains(handlerKey), malformed.getMessage)

  test("active delayed and cron carriers revalidate nested work against current registries"):
    val nested = List(EffectRequested.toDraft(PingRequested("removed-after-enqueue")))
    val delayedId = RefTo[TrackedJob]("delayed-carrier")
    val cronId = RefTo[TrackedJob]("cron-carrier")
    val events = List[Event](
      Event.JobRequested(
        envelope(delayedId.value),
        delayedId,
        BuiltInJobTypes.DelayedEmission,
        DelayedEmission(nested).asJson,
        Nil,
        Instant.ofEpochMilli(Long.MaxValue),
        "",
        0,
        principal = JobPrincipal.anonymous
      ),
      Event.JobRequested(
        envelope(cronId.value),
        cronId,
        BuiltInJobTypes.CronExecution,
        CronExecution(nested, 60000L, None, "carrier", 0).asJson,
        Nil,
        Instant.ofEpochMilli(Long.MaxValue),
        "carrier",
        0,
        principal = JobPrincipal.anonymous
      )
    )
    for
      path <- tempLog("active-carrier-nested-work-")
      _ <- seed(path, events)
      error <- bootFailure(options(path))
    yield
      assert(error.getMessage.contains("delayed-carrier"), error.getMessage)
      assert(error.getMessage.contains("cron-carrier"), error.getMessage)
      assert(error.getMessage.contains("EFFECT_HANDLER_UNREGISTERED"), error.getMessage)

  test("active EffectExecution must reference an existing nonterminal effect"):
    val missingJobId = RefTo[TrackedJob]("effect-job-missing-ref")
    val missingEffectId = RefTo[TrackedEffect]("missing-effect")
    val terminalJobId = RefTo[TrackedJob]("effect-job-terminal-ref")
    val terminalEffectId = RefTo[TrackedEffect]("terminal-effect")

    def executionJob(jobId: RefTo[TrackedJob], effectId: RefTo[TrackedEffect]): Event =
      Event.JobRequested(
        envelope(jobId.value, 2000L),
        jobId,
        BuiltInJobTypes.EffectExecution,
        EffectExecution(effectId).asJson,
        Nil,
        Instant.ofEpochMilli(Long.MaxValue),
        "",
        0,
        principal = JobPrincipal.anonymous
      )

    for
      missingPath <- tempLog("effect-execution-missing-ref-")
      _ <- seed(missingPath, List(executionJob(missingJobId, missingEffectId)))
      missing <- bootFailure(options(missingPath, effectHandlers = List(new PingHandler)))
      terminalPath <- tempLog("effect-execution-terminal-ref-")
      _ <- seed(
        terminalPath,
        List(
          Event.EffectRequested(
            envelope(terminalEffectId.value, 1000L),
            terminalEffectId,
            "PingRequested",
            EffectDeliveryMode.AtMostOnce,
            None,
            PingRequested("done").asJson,
            Nil,
            principal = JobPrincipal.anonymous
          ),
          Event.EffectAttempted(
            envelope("terminal-effect-attempt", 1001L),
            terminalEffectId,
            1,
            terminalJobId,
            1,
            Instant.ofEpochMilli(1001L)
          ),
          Event.EffectAttemptSucceeded(
            envelope("terminal-effect-done", 1002L),
            terminalEffectId,
            1,
            Instant.ofEpochMilli(1002L)
          ),
          executionJob(terminalJobId, terminalEffectId)
        )
      )
      terminal <- bootFailure(options(terminalPath, effectHandlers = List(new PingHandler)))
    yield
      assert(missing.getMessage.contains("references missing TrackedEffect"), missing.getMessage)
      assert(missing.getMessage.contains(missingEffectId.value), missing.getMessage)
      assert(terminal.getMessage.contains("references terminal TrackedEffect"), terminal.getMessage)
      assert(terminal.getMessage.contains("repeat an already-settled"), terminal.getMessage)
