package marcel.effects

import marcel.codec.*
import marcel.core.*
import marcel.jobs.*

/** Only effect and job lifecycle events change a [[TrackedEffect]]'s link to its carrier. */
enum ExecutionLink derives MarcelCodec:
  /** No carrier is linked. */
  case Idle

  /** `carrier` was requested and holds no open provider attempt of the effect. */
  case Queued(carrier: RefTo[TrackedJob])

  /** `attempt` holds the effect's open provider attempt; it is that attempt's `carrierAttempt`. */
  case Attempting(attempt: CarrierAttempt)

  /** `lost` made the effect's open at-most-once provider attempt, but its carrier ended before the
    * outcome was known. `carrier` decides that attempt and never calls the provider.
    */
  case Recovering(lost: CarrierAttempt, carrier: RefTo[TrackedJob])

  /** `carrier` is the one reconciliation job of an `AutoReconciling` effect: it may query the
    * provider and never resends the operation.
    */
  case Reconciling(carrier: RefTo[TrackedJob])

  def linkedCarrier: Option[RefTo[TrackedJob]] = this match
    case Idle => None
    case Queued(carrier) => Some(carrier)
    case Attempting(attempt) => Some(attempt.carrier)
    case Recovering(_, carrier) => Some(carrier)
    case Reconciling(carrier) => Some(carrier)

  /** The carrier attempt that made the effect's open provider attempt. */
  def openAttemptMaker: Option[CarrierAttempt] = this match
    case Attempting(attempt) => Some(attempt)
    case Recovering(lost, _) => Some(lost)
    case Idle | _: Queued | _: Reconciling => None
