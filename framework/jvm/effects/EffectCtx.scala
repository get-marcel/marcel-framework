package marcel.effects

import java.time.Instant

import marcel.i18n.I18nCatalogs
import marcel.async.JobPrincipal
import marcel.core.RefTo

/** What `execute` and every `on*` hook know about the run that invokes them.
  *
  * @param attemptNumber
  *   the effect attempt the run acts on: the one it opened, or the open attempt an earlier run of
  *   the same job opened when it recovers that attempt. When the run acts on no attempt (a skip,
  *   `Preparation.Fail`, an unrunnable handler), it is the number the next attempt would take: one
  *   more than `TerminalFailure.attempts`.
  * @param startedAt
  *   when that attempt started; when the run acts on no attempt, when this run started.
  */
final case class EffectCtx(
    trackedEffectId: RefTo[TrackedEffect],
    attemptNumber: Int,
    startedAt: Instant,
    principal: JobPrincipal,
    providerIdempotencyKey: Option[String],
    i18n: I18nCatalogs
):

  /** A stable reference for one logical provider operation, to store on the call (as metadata, a
    * description or an external id) so a reconciliation lookup can find it. A provider-idempotent
    * effect's retries share its provider key; an at-most-once effect's names the effect and the
    * attempt.
    */
  def callReference: String =
    providerIdempotencyKey.getOrElse(s"${trackedEffectId.value}:$attemptNumber")

object EffectCtx:
  private[marcel] def forAttempt(
      effect: TrackedEffect,
      attempt: EffectAttempt,
      i18n: I18nCatalogs
  ): EffectCtx =
    EffectCtx(
      trackedEffectId = effect.id,
      attemptNumber = attempt.attemptNumber,
      startedAt = attempt.startedAt,
      principal = effect.principal,
      providerIdempotencyKey = effect.providerIdempotencyKey,
      i18n = i18n
    )
