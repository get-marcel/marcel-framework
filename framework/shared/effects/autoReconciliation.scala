package marcel.effects

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.User

enum AutoReconciliationTrigger derives MarcelCodec:
  case UnknownOutcome(cause: ParkCause)

  /** A person confirmed the parked effect succeeded; one lookup tries to obtain the result its
    * `onSucceeded` hook needs.
    */
  case OperatorConfirmedSuccess(explanation: String)

/** A start of automatic reconciliation as its event records it; only the event keeps who resolved
  * it, while the effect's status keeps its [[trigger]].
  */
enum AutoReconciliationStart derives MarcelCodec:
  case UnknownOutcome(cause: ParkCause)
  case OperatorConfirmedSuccess(explanation: String, resolvedBy: RefTo[User])

  def trigger: AutoReconciliationTrigger = this match
    case UnknownOutcome(cause) => AutoReconciliationTrigger.UnknownOutcome(cause)
    case OperatorConfirmedSuccess(explanation, _) =>
      AutoReconciliationTrigger.OperatorConfirmedSuccess(explanation)

enum ReconciliationFinding derives MarcelCodec:
  case ProviderSucceeded

  /** `knownError` is encoded with the effect's error codec. */
  case ProviderFailed(error: String, knownError: Json)

  /** A person confirmed success and the lookup found nothing or could not run; the person's answer
    * stands.
    */
  case OperatorConfirmedUnverified
