package marcel.jobs

import java.time.Instant

import cats.effect.IO
import cats.syntax.foldable.*
import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.User
import marcel.i18n.I18nCatalogs
import marcel.runtime.*

private[marcel] final case class OperatorResolution(
    decision: OperatorDecision,
    hook: DecisionHook,
    principal: JobPrincipal
)

private[marcel] object OperatorResolution:

  enum Confirmed:
    case Succeeded, Failed

  enum Refusal(val code: String):
    case EffectNotFound extends Refusal("EFFECT_NOT_FOUND")
    case NotAwaitingManualReconciliation
        extends Refusal(FrameworkErrors.EffectNotNeedsManualReconciliation)
    case HandlerUnavailableOrModeChanged
        extends Refusal("EFFECT_HANDLER_UNAVAILABLE_OR_MODE_CHANGED")
    case PrincipalUnavailable extends Refusal("EFFECT_PRINCIPAL_UNAVAILABLE")
    case Stale extends Refusal("EFFECT_RECONCILIATION_STALE")

  enum Resolved:
    case Settled
    case Reconciling
    case Refired(job: RefTo[TrackedJob])

  /** Records a person's `resolution` of the parked effect `effectId`.
    *
    *   - `Refire` resolves the effect and requests a new execution job in one write, while the
    *     effect's principal can act.
    *   - `ConfirmedFailed` settles `Failed` and runs `onTerminalFailure`.
    *   - `ConfirmedSucceeded` returns an effect whose handler can look the parked call up to
    *     `AutoReconciling` for one lookup. Otherwise the effect settles `Sent`, running
    *     `onSucceeded` only when `Result` carries no data.
    *
    * A hook that cannot run, or whose drafts are refused, leaves the settled outcome with a repair
    * mark and an incident. Refuses when the effect changed before the resolution committed. Raises,
    * after recording an incident, when the outcome could not be settled.
    */
  def resolve(
      effectId: RefTo[TrackedEffect],
      resolution: EffectReconciliationResolution,
      explanation: String,
      resolvedBy: RefTo[User],
      runtime: Runtime[IO, ?, ?, ?],
      handlers: EffectHandlerRegistry[?],
      i18n: I18nCatalogs
  ): IO[Either[Refusal, Resolved]] =
    runtime.currentDb.flatMap { db =>
      Carrier.effectRow(db.rawDb, effectId) match
        case None => IO.pure(Left(Refusal.EffectNotFound))
        case Some(effect) if !effect.status.isParkedForReconciliation =>
          IO.pure(Left(Refusal.NotAwaitingManualReconciliation))
        case Some(effect) =>
          val expected = ExpectedEffect.of(db.rawDb, effect)
          runtime.currentTransactionTime.flatMap { resolvedAt =>
            def confirm(confirmed: Confirmed) =
              val handler = handlers.handlerFor(effect.effectType)
              blockingAppCode(
                of(effect, confirmed, explanation, resolvedBy, resolvedAt, handler, i18n)
              ).flatMap(settle(effect, expected, _, runtime))
            resolution match
              case EffectReconciliationResolution.Refire =>
                refire(effect, expected, explanation, resolvedBy, resolvedAt, runtime)
              case EffectReconciliationResolution.ConfirmedSucceeded => confirm(Confirmed.Succeeded)
              case EffectReconciliationResolution.ConfirmedFailed => confirm(Confirmed.Failed)
          }
    }

  def of(
      effect: TrackedEffect,
      confirmed: Confirmed,
      explanation: String,
      resolvedBy: RefTo[User],
      resolvedAt: Instant,
      handler: Option[EffectHandler[?, ?, ?, ?]],
      i18n: I18nCatalogs
  ): OperatorResolution =
    val attempt = effect.unknownAttempt.orElse(effect.attempts.lastOption)
    val effectCtx = attempt.map(EffectCtx.forAttempt(effect, _, i18n))
    val principal = effect.principal.narrowedTo(
      handler.fold(AsyncWriteScope.none)(_.systemWriteScope)
    )
    def resolved(resolution: EffectReconciliationResolution): OperatorDecision =
      OperatorDecision.Resolved(
        EventDraft.EffectReconciliationResolved(
          effect.id,
          resolution,
          explanation,
          resolvedBy,
          resolvedAt
        ),
        effect.unknownAttempt.map(_.attemptNumber)
      )
    def withContext(run: EffectCtx => DecisionHook): DecisionHook =
      effectCtx.fold(DecisionHook.Unrunnable("the effect has no attempt to resolve"))(run)
    def confirmedSucceeded(hook: DecisionHook) =
      OperatorResolution(
        resolved(EffectReconciliationResolution.ConfirmedSucceeded),
        hook,
        principal
      )
    confirmed match
      case Confirmed.Failed =>
        val failure = TerminalFailure.ConfirmedByOperator(explanation)(effect.attempts.size)
        OperatorResolution(
          resolved(EffectReconciliationResolution.ConfirmedFailed),
          withContext(effectCtx =>
            DecisionHook.Compensation(db =>
              OutcomeHook.OnTerminalFailure(failure).drafts(effect, effectCtx, handler, db)
            )
          ),
          principal
        )
      case Confirmed.Succeeded =>
        val mode = handler.fold[ReconciliationMode[Nothing]](ReconciliationMode.Manual)(
          _.reconciliationMode(effect)
        )
        (effect.consultableUnknownAttempt, mode) match
          case (Some(unknown), _: ReconciliationMode.Automatic[?]) =>
            OperatorResolution(
              OperatorDecision.Reconciling(
                EventDraft.EffectAutoReconciliationStarted(
                  effect.id,
                  unknown.attemptNumber,
                  AutoReconciliationStart.OperatorConfirmedSuccess(explanation, resolvedBy),
                  s"a person confirmed success: $explanation",
                  resolvedAt
                )
              ),
              DecisionHook.NoHook,
              principal
            )
          case (Some(_), ReconciliationMode.Unrunnable(detail)) =>
            confirmedSucceeded(
              DecisionHook.Unrunnable(s"$ConfirmedResultUnknown; the lookup cannot run: $detail")
            )
          case _ =>
            confirmedSucceeded(handler match
              case None => DecisionHook.Unrunnable(s"unknown effect handler: ${effect.effectType}")
              case Some(handler) =>
                withContext(effectCtx =>
                  handler.confirmedSuccessTracked(effect, effectCtx) match
                    case Left(unrunnable) => DecisionHook.Unrunnable(unrunnable.detail)
                    case Right(None) => DecisionHook.Unrunnable(ConfirmedResultUnknown)
                    case Right(Some(completion)) => DecisionHook.Completion(completion.drafts)
                ))

  val ConfirmedResultUnknown: String =
    "a person confirmed success, and the provider's result is unknown; local completion " +
      "requires repair"

  private def settle(
      effect: TrackedEffect,
      expected: ExpectedEffect,
      chosen: OperatorResolution,
      runtime: Runtime[IO, ?, ?, ?]
  ): IO[Either[Refusal, Resolved]] =
    val clock = runtime.currentTransactionTime
    val settlement =
      new EffectSettlement(runtime, new InternalAppend(runtime, clock, _ => IO.unit), clock)
    def recordIncident(localFailure: LocalFailure): IO[Unit] =
      IO(
        runtime.incidents.record(
          kind = "effect-local-completion",
          name = effect.effectType,
          message = localFailure.reason,
          at = localFailure.at
        )
      )
    val resolved = chosen.decision match
      case _: OperatorDecision.Resolved => Resolved.Settled
      case _: OperatorDecision.Reconciling => Resolved.Reconciling
    settlement.settleDecision(chosen.decision, chosen.hook, expected, chosen.principal).flatMap {
      case Settlement.Settled(localFailure) =>
        localFailure.traverse_(recordIncident).as(Right(resolved))
      case Settlement.Unsettled | Settlement.Stale => IO.pure(Left(Refusal.Stale))
      case Settlement.Refused(localFailure, rejection) =>
        recordIncident(localFailure) *> IO.raiseError(rejection)
      case Settlement.Ambiguous(localFailure, cause) =>
        recordIncident(localFailure) *> IO.raiseError(cause)
    }

  private def refire(
      effect: TrackedEffect,
      expected: ExpectedEffect,
      explanation: String,
      resolvedBy: RefTo[User],
      resolvedAt: Instant,
      runtime: Runtime[IO, ?, ?, ?]
  ): IO[Either[Refusal, Resolved]] =
    if !runtime.declaredEffectMode(effect.effectType).contains(effect.deliveryMode) then
      IO.pure(Left(Refusal.HandlerUnavailableOrModeChanged))
    else
      val causation = Some(CausationId(effect.id.value))
      val resolved = (envelope: EventEnvelope) =>
        Event.EffectReconciliationResolved(
          eventEnvelope = envelope.copy(causation = causation),
          trackedEffectId = effect.id,
          resolution = EffectReconciliationResolution.Refire,
          explanation = explanation,
          resolvedBy = resolvedBy,
          resolvedAt = resolvedAt
        )
      val requested = (envelope: EventEnvelope) =>
        EffectJob
          .Execution(effect.id)
          .requested(effect.context, effect.principal, envelope.copy(causation = causation))
      runtime
        .appendInternalBatchWhen[Refusal, Unit](
          db =>
            IO.pure(
              if !expected.holdsIn(db.rawDb) then Left(Refusal.Stale)
              else if Runtime.asyncActorValidation(effect.principal, db).isLeft then
                Left(Refusal.PrincipalUnavailable)
              else Right(InternalBatch(List(resolved, requested), Nil, ()))
            ),
          principal = effect.principal,
          causation = causation
        )
        .flatMap {
          case Left(refusal) => IO.pure(Left(refusal))
          case Right(PreparedAppend(_, Left(rejection))) => IO.raiseError(rejection)
          case Right(PreparedAppend(_, Right(commit))) =>
            IO.fromOption(
              commit.events.collectFirst { case request: Event.JobRequested =>
                Right(Resolved.Refired(request.trackedJobId))
              }
            )(new IllegalStateException("a refire committed without its execution job"))
        }
