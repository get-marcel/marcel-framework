package marcel.jobs

import io.circe.Json
import marcel.core.*
import marcel.effects.*
import marcel.read.TypedDb

/** The app hook a tracked effect runs as it settles `Failed` or parks for a person. */
private[marcel] enum OutcomeHook:
  case OnTerminalFailure(failure: TerminalFailure[Json])
  case OnNeedsManualReconciliation(required: ReconciliationRequired)

  /** The hook's drafts on `db`; `Left` when `handler` is missing or no longer decodes `effect`'s
    * stored request.
    */
  def drafts(
      effect: TrackedEffect,
      ctx: EffectCtx,
      handler: Option[EffectHandler[?, ?, ?, ?]],
      db: TypedDb[Any]
  ): Either[JobError, List[EventDraft]] =
    handler
      .toRight(JobError.Permanent(s"unknown effect handler: ${effect.effectType}"))
      .flatMap(handler =>
        val run = this match
          case OnTerminalFailure(failure) =>
            handler.onTerminalFailureFromJson(effect.payload, ctx, failure, db)
          case OnNeedsManualReconciliation(required) =>
            handler.onNeedsManualReconciliationFromJson(effect.payload, ctx, required, db)
        run.left.map(unrunnable => JobError.Permanent(unrunnable.detail))
      )

private[marcel] object OutcomeHook:
  def parked(effect: TrackedEffect, parkReason: ManualParkReason, reason: String): OutcomeHook =
    OnNeedsManualReconciliation(
      ReconciliationRequired(parkReason, reason, effect.attempts.size, effect.deliveryMode)
    )
