package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.auth.FrameworkPrincipal
import marcel.core.*
import marcel.effects.*
import marcel.jobs.{EffectJob, TrackedJob}
import munit.FunSuite

class AutoReconciliationRulesSpec extends FunSuite:

  private val at = Instant.ofEpochMilli(100L)

  test("only a park cause that names one call admits a lookup"):
    assertEquals(
      ParkCause.values.toList.map(cause => cause -> cause.canReconcileAutomatically).toMap,
      Map(
        ParkCause.NoAnswer -> true,
        ParkCause.CrashedMidAttempt -> true,
        ParkCause.RetriesEndedAfterNoAnswer -> true,
        ParkCause.KeyConflict -> false,
        ParkCause.MultipleUnsafeCalls -> false,
        ParkCause.CannotRunHandler -> false,
        ParkCause.Unrecorded -> false
      )
    )

  test("a park reason keeps why dispatch stopped, whatever happened after"):
    assertEquals(ManualParkReason.Unconsultable(ParkCause.KeyConflict).cause, ParkCause.KeyConflict)
    assertEquals(
      ManualParkReason.AutomaticGaveUp(ParkCause.NoAnswer, GaveUp.PolicyEnded).cause,
      ParkCause.NoAnswer
    )

  test("a start's trigger drops who confirmed the success"):
    assertEquals(
      AutoReconciliationStart.UnknownOutcome(ParkCause.CrashedMidAttempt).trigger,
      AutoReconciliationTrigger.UnknownOutcome(ParkCause.CrashedMidAttempt)
    )
    assertEquals(
      AutoReconciliationStart
        .OperatorConfirmedSuccess("checked the dashboard", FrameworkPrincipal.SupervisorAdmin)
        .trigger,
      AutoReconciliationTrigger.OperatorConfirmedSuccess("checked the dashboard")
    )

  test("only sent, failed and skipped effects are settled"):
    val statuses = List(
      EffectStatus.Queued,
      EffectStatus.Attempting,
      EffectStatus.Retrying(at),
      EffectStatus.AutoReconciling(
        AutoReconciliationTrigger.UnknownOutcome(ParkCause.NoAnswer),
        at
      ),
      EffectStatus.Sent(at),
      EffectStatus.Failed("declined", at),
      EffectStatus.Skipped("guard", at),
      EffectStatus.NeedsManualReconciliation(
        ManualParkReason.Unconsultable(ParkCause.NoAnswer),
        "unknown",
        at
      )
    )
    assertEquals(
      statuses.filter(_.isSettled),
      List(
        EffectStatus.Sent(at),
        EffectStatus.Failed("declined", at),
        EffectStatus.Skipped("guard", at)
      )
    )

  test("a hook principal keeps an actor and narrows a system scope to the handler's"):
    val actor = JobPrincipal.Actor(Some(RefTo("u-1")))
    val upstream = AsyncWriteScope.ofEntities(EntityName("order"), EntityName("wallet"))
    val handlerScope = AsyncWriteScope.ofEntities(EntityName("wallet"), EntityName("receipt"))
    assertEquals(actor.narrowedTo(handlerScope), actor)
    assertEquals(
      JobPrincipal.System(upstream).narrowedTo(handlerScope),
      JobPrincipal.System(AsyncWriteScope.ofEntities(EntityName("wallet")))
    )

  test("an effect job request is keyed by its envelope and grouped by the effect's context"):
    val effect = RefTo[TrackedEffect]("te-1")
    val envelope = EventEnvelope(EventId("job-1"), at, TxnId("txn-1"), Some(CausationId("te-1")))
    val principal = JobPrincipal.Actor(Some(RefTo("u-1")))
    assertEquals(
      EffectJob.Reconciliation(effect).requested(List(Ref("order-1")), principal, envelope),
      Event.JobRequested(
        eventEnvelope = envelope,
        trackedJobId = RefTo[TrackedJob]("job-1"),
        jobType = BuiltInJobTypes.EffectReconciliation,
        payload = Json.obj("trackedEffectId" -> Json.fromString("te-1")),
        context = List(Ref("order-1")),
        runAt = at,
        groupKey = "order-1",
        priority = 0,
        principal = principal,
        dataMode = PersistedAsyncDataMode.BuiltInJob
      )
    )
