package marcel.effects

import marcel.codec.*

/** Why a tracked effect waits for a person to reconcile it.
  *
  * {{{
  * required.parkReason match
  *   case ManualParkReason.Unconsultable(ParkCause.KeyConflict) => "payload changed under its key"
  *   case ManualParkReason.Unconsultable(cause)                => s"unknown outcome: $cause"
  *   case ManualParkReason.AutomaticGaveUp(cause, why)          => s"$cause, then $why"
  * }}}
  */
enum ManualParkReason derives MarcelCodec:
  def cause: ParkCause

  /** The effect went straight to a person, without automatic reconciliation. */
  case Unconsultable(cause: ParkCause)

  case AutomaticGaveUp(cause: ParkCause, why: GaveUp)

/** Why automatic dispatch stopped with the provider outcome unresolved. */
enum ParkCause derives MarcelCodec:
  /** An `AtMostOnce` call ended without an answer from the provider. */
  case NoAnswer

  /** Recovery reached an `AtMostOnce` attempt that was still open, after a crash or a lost lease.
    */
  case CrashedMidAttempt

  /** Dispatch ended after an unanswered attempt since the last operator resolution. */
  case RetriesEndedAfterNoAnswer

  /** The provider already holds the idempotency key with different content. */
  case KeyConflict

  /** A second unsafe call was rejected and the first call's outcome could not be recorded. */
  case MultipleUnsafeCalls

  /** An attempt may have reached the provider, and the framework cannot run the handler or settle
    * what it returned.
    */
  case CannotRunHandler

  /** The stored park has no recorded cause. Only a person resolves it. */
  case Unrecorded

  /** Whether a lookup by the call's reference can find the outcome of the one call this cause
    * names. A key conflict would find the record made with the other content; the other causes name
    * no single call.
    */
  def canReconcileAutomatically: Boolean = this match
    case NoAnswer | CrashedMidAttempt | RetriesEndedAfterNoAnswer => true
    case KeyConflict | MultipleUnsafeCalls | CannotRunHandler | Unrecorded => false

/** Why automatic reconciliation handed an effect to a person. */
enum GaveUp derives MarcelCodec:
  /** The reconciliation policy ran out of lookups. */
  case PolicyEnded

  /** The account the effect runs as can no longer act. */
  case PrincipalGone

  /** The handler no longer declares automatic reconciliation. */
  case NoLongerAutomatic

  /** The lookup could not run: its declaration failed, the stored call no longer decodes, or the
    * attempt that would run it could not start.
    */
  case CannotRunLookup
