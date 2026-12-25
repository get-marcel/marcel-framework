package marcel.effects

import io.circe.Json

/** Why a tracked effect ended in `Failed`. Once an attempt since the last operator resolution has
  * an unknown outcome, only the provider's known answer to a call under the effect's provider key
  * ends it with a `TerminalFailure`. `attempts` is the number of provider attempts the effect
  * recorded; it sits outside each case's pattern and equality.
  */
enum TerminalFailure[+Err]:
  def attempts: Int

  /** The handler (its port, `execute` or `prepare`) ended the effect with a known error. */
  case Known(error: Err)(val attempts: Int)

  case RetriesExhausted(lastDetail: String)(val attempts: Int)

  /** The handler threw, or the framework could not run it or settle what it returned. */
  case Unrunnable(detail: String)(val attempts: Int)

  case ConfirmedByOperator(explanation: String)(val attempts: Int)

/** `reason` is the framework's English diagnostic for operators; `attempts` is the number of
  * provider attempts the effect recorded.
  */
final case class ReconciliationRequired(
    parkReason: ManualParkReason,
    reason: String,
    attempts: Int,
    deliveryMode: EffectDeliveryMode
)

private[marcel] enum HandlerFailure:
  case Port(failure: PortFailure[EncodedKnownError])
  case Unrunnable(detail: String)

private[marcel] final case class EncodedKnownError(json: Json, description: String)
