package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.auth.FrameworkPrincipal
import marcel.core.*
import marcel.effects.*
import marcel.server.CommandReceipts.{EffectAwaitOutcome, EffectAwaitProgress}
import munit.FunSuite

import scala.concurrent.duration.*

class EffectAwaitProgressSpec extends FunSuite:

  private val effectId = RefTo[TrackedEffect]("effect-await-precedence")

  private def envelope(sequence: Int): EventEnvelope =
    EventEnvelope(
      EventId(s"event-$sequence"),
      t = Instant.ofEpochMilli(sequence.toLong),
      txn = TxnId(s"txn-$sequence"),
      causation = None
    )

  private val initial = EffectAwaitProgress(
    deadlines = Map(effectId -> 5.seconds),
    expired = Set.empty,
    outcomes = Map.empty,
    causalEvents = Vector.empty
  )

  private def rejection(sequence: Int, transaction: Int): Event =
    Event.EffectLocalCompletionRejected(
      envelope(sequence).copy(txn = envelope(transaction).txn),
      effectId,
      attemptNumber = 1,
      reason = "stale local completion",
      rejectedAt = Instant.ofEpochMilli(sequence.toLong)
    )

  test("failed plus local rejection reports the provider failure"):
    val progress = initial.absorb(
      List(
        Event.EffectAttemptFailed(
          envelope(1),
          effectId,
          attemptNumber = 1,
          error = "provider declined",
          finishedAt = Instant.ofEpochMilli(1L),
          retryAt = None,
          outcomeUnknown = false
        ),
        rejection(2, 1)
      )
    )

    assertEquals(
      progress.outcomes.get(effectId),
      Some(EffectAwaitOutcome.Failed("provider declined"))
    )

  test("needs reconciliation plus local rejection reports the reconciliation reason"):
    val progress = initial.absorb(
      List(
        Event.EffectNeedsManualReconciliation(
          envelope(1),
          effectId,
          attemptNumber = 1,
          parkReason = ManualParkReason.Unconsultable(ParkCause.NoAnswer),
          reason = "provider outcome unknown",
          detectedAt = Instant.ofEpochMilli(1L)
        ),
        rejection(2, 1)
      )
    )

    assertEquals(
      progress.outcomes.get(effectId),
      Some(EffectAwaitOutcome.NeedsManualReconciliation("provider outcome unknown"))
    )

  test("provider success plus local rejection reports local completion failure"):
    val progress = initial.absorb(
      List(
        Event.EffectAttemptSucceeded(
          envelope(1),
          effectId,
          attemptNumber = 1,
          finishedAt = Instant.ofEpochMilli(1L)
        ),
        rejection(2, 1)
      )
    )

    assertEquals(
      progress.outcomes.get(effectId),
      Some(EffectAwaitOutcome.LocalCompletionFailed("stale local completion"))
    )

  test("later-commit local rejection cannot mask failure or reconciliation"):
    val failed = initial
      .absorb(
        List(
          Event.EffectDispatchFailed(
            envelope(1),
            effectId,
            reason = "provider unavailable",
            failedAt = Instant.ofEpochMilli(1L)
          )
        )
      )
      .absorb(List(rejection(2, 2)))

    val reconciliation = initial
      .absorb(
        List(
          Event.EffectNeedsManualReconciliation(
            envelope(3),
            effectId,
            attemptNumber = 1,
            parkReason = ManualParkReason.Unconsultable(ParkCause.KeyConflict),
            reason = "manual decision required",
            detectedAt = Instant.ofEpochMilli(3L)
          )
        )
      )
      .absorb(List(rejection(4, 4)))

    assertEquals(
      failed.outcomes.get(effectId),
      Some(EffectAwaitOutcome.Failed("provider unavailable"))
    )
    assertEquals(
      reconciliation.outcomes.get(effectId),
      Some(EffectAwaitOutcome.NeedsManualReconciliation("manual decision required"))
    )

  test("a short effect can succeed after its deadline while a longer effect still blocks"):
    val short = RefTo[TrackedEffect]("short-effect")
    val long = RefTo[TrackedEffect]("long-effect")
    val awaiting = EffectAwaitProgress(
      deadlines = Map(short -> 1.second, long -> 5.seconds),
      expired = Set.empty,
      outcomes = Map.empty,
      causalEvents = Vector.empty
    )
    val shortPublication = List(
      Event.EffectAttemptSucceeded(envelope(1), short, 1, Instant.ofEpochSecond(2)),
      Event.FieldUpdated(
        envelope(2).copy(txn = envelope(1).txn),
        EntityName("activity"),
        Ref("completed-by-short-effect"),
        Map("title" -> io.circe.Json.fromString("Finished")),
        Version(2)
      )
    )
    val waitingForLong = awaiting.expire(1.second).absorb(shortPublication)
    assertEquals(waitingForLong.remaining, Set(long))
    assertEquals(waitingForLong.outcomes, Map(short -> EffectAwaitOutcome.Sent))

    val completed = waitingForLong.expire(5.seconds)
    assertEquals(completed.remaining, Set.empty[RefTo[TrackedEffect]])
    assertEquals(completed.outcomes, Map(short -> EffectAwaitOutcome.Sent))
    assertEquals(completed.causalEvents, shortPublication.toVector)

  private val failedUnknown: Event =
    Event.EffectAttemptFailed(
      envelope(1),
      effectId,
      attemptNumber = 1,
      error = "gateway timed out",
      finishedAt = Instant.ofEpochMilli(1L),
      retryAt = None,
      outcomeUnknown = true
    )

  private val reconciling: Event =
    Event.EffectAutoReconciliationStarted(
      envelope(2).copy(txn = envelope(1).txn),
      effectId,
      attemptNumber = 1,
      start = AutoReconciliationStart.UnknownOutcome(ParkCause.NoAnswer),
      reason = "gateway timed out",
      startedAt = Instant.ofEpochMilli(1L)
    )

  test("a failure that enters automatic reconciliation in the same write stays pending"):
    val progress = initial.absorb(List(failedUnknown, reconciling))

    assertEquals(progress.outcomes.get(effectId), None)
    assertEquals(progress.remaining, Set(effectId))

  test("a start after the shorter of two deadlines keeps the expired effect answered"):
    val long = RefTo[TrackedEffect]("long-effect")
    val awaiting = EffectAwaitProgress(
      deadlines = Map(effectId -> 1.second, long -> 5.seconds),
      expired = Set.empty,
      outcomes = Map.empty,
      causalEvents = Vector.empty
    )
    val progress = awaiting.expire(2.seconds).absorb(List(failedUnknown, reconciling))

    assertEquals(progress.remaining, Set(long))
    assertEquals(progress.outcomes, Map.empty[RefTo[TrackedEffect], EffectAwaitOutcome])
    assertEquals(progress.expire(5.seconds).remaining, Set.empty[RefTo[TrackedEffect]])

  private val parked: Event =
    Event.EffectNeedsManualReconciliation(
      envelope(1),
      effectId,
      attemptNumber = 1,
      parkReason = ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      reason = "provider outcome unknown",
      detectedAt = Instant.ofEpochMilli(1L)
    )

  private val personStartedLookup: Event =
    Event.EffectAutoReconciliationStarted(
      envelope(3),
      effectId,
      attemptNumber = 1,
      start = AutoReconciliationStart.OperatorConfirmedSuccess(
        "checked the dashboard",
        FrameworkPrincipal.SupervisorAdmin
      ),
      reason = "a person confirmed success",
      startedAt = Instant.ofEpochMilli(3L)
    )

  test("a person's lookup started from an answered park waits for its finding"):
    val other = RefTo[TrackedEffect]("other-effect")
    val awaiting = initial.copy(deadlines = initial.deadlines + (other -> 5.seconds))
    val answered = awaiting.absorb(List(parked))
    assertEquals(answered.remaining, Set(other))

    val restarted = answered.absorb(List(personStartedLookup))

    assertEquals(restarted.remaining, Set(effectId, other))
    assertEquals(restarted.outcomes.get(effectId), None)

  test("a person's lookup started after the effect's deadline leaves it unanswered"):
    val replayed = initial.absorb(List(parked)).expire(5.seconds).absorb(List(personStartedLookup))

    assertEquals(replayed.remaining, Set.empty[RefTo[TrackedEffect]])
    assertEquals(replayed.outcomes.get(effectId), None)

  test("a reconciliation finding answers the pending await"):
    def found(finding: ReconciliationFinding) =
      initial
        .absorb(List(failedUnknown, reconciling))
        .absorb(
          List(
            Event.EffectReconciled(
              envelope(3),
              effectId,
              attemptNumber = 1,
              finding = finding,
              reconciledAt = Instant.ofEpochMilli(3L)
            )
          )
        )

    assertEquals(
      found(ReconciliationFinding.ProviderSucceeded).outcomes.get(effectId),
      Some(EffectAwaitOutcome.Sent)
    )
    assertEquals(
      found(
        ReconciliationFinding.ProviderFailed("card declined", Json.fromString("declined"))
      ).outcomes.get(effectId),
      Some(EffectAwaitOutcome.Failed("card declined"))
    )
    assertEquals(found(ReconciliationFinding.ProviderSucceeded).remaining, Set.empty)
