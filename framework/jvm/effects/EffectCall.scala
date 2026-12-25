package marcel.effects

import scala.util.{Failure, Success, Try}

object EffectCall:
  private val trackedAttempt = new ThreadLocal[TrackedAttemptScope]

  private final class TrackedAttemptScope:
    var firstUnsafeOperation: Option[ProviderOperation] = None
    var providerOutcome: Option[UnsafeProviderOutcome] = None
    var violation: Option[UnsafeOperationViolation] = None

  private final case class ProviderOperation(port: String, method: String):
    def rendered: String = s"$port.$method"

  private[marcel] final case class UnsafeOperationViolation(
      first: String,
      rejected: String
  ):
    def diagnostic: String =
      s"tracked effect crossed more than one unsafe registered-port boundary in one attempt: " +
        s"first=$first, rejected=$rejected; the second call was rejected before reaching its " +
        "provider"

  private[marcel] final case class TrackedAttemptResult[A](
      outcome: Try[A],
      providerOutcome: Option[UnsafeProviderOutcome],
      violation: Option[UnsafeOperationViolation]
  )

  private[marcel] enum UnsafeProviderOutcome:
    /** The call started and the attempt recorded no answer for it. */
    case Unrecorded
    case Succeeded
    case Known
    case NotSent(detail: String)
    case OutcomeUnknown(detail: String, cause: Option[Throwable] = None)
    case KeyConflict(detail: String)

  private[marcel] final class UnsafeOperationRejected(message: String)
      extends IllegalStateException(message)

  /** Allows one unsafe registered-port call per tracked attempt. */
  def unsafeProviderOperation[Err, A](port: String, method: String)(
      body: => Either[PortFailure[Err], A]
  ): Either[PortFailure[Err], A] =
    val attempt = trackedAttempt.get()
    if attempt == null then body
    else
      val operation = ProviderOperation(port, method)
      attempt.firstUnsafeOperation match
        case None =>
          attempt.firstUnsafeOperation = Some(operation)
          attempt.providerOutcome = Some(UnsafeProviderOutcome.Unrecorded)
          try
            val result = body
            attempt.providerOutcome = Some(
              result match
                case Right(_) => UnsafeProviderOutcome.Succeeded
                case Left(PortFailure.Known(_)) => UnsafeProviderOutcome.Known
                case Left(PortFailure.NotSent(detail)) => UnsafeProviderOutcome.NotSent(detail)
                case Left(PortFailure.OutcomeUnknown(detail)) =>
                  UnsafeProviderOutcome.OutcomeUnknown(detail)
                case Left(PortFailure.KeyConflict(detail)) =>
                  UnsafeProviderOutcome.KeyConflict(detail)
            )
            result
          catch
            case t: Throwable =>
              attempt.providerOutcome = Some(
                UnsafeProviderOutcome.OutcomeUnknown(
                  s"registered provider call threw: ${t.getClass.getSimpleName}: " +
                    Option(t.getMessage).getOrElse("(no message)"),
                  Some(t)
                )
              )
              throw t
        case Some(first) =>
          val violation = attempt.violation.getOrElse {
            val value = UnsafeOperationViolation(first.rendered, operation.rendered)
            attempt.violation = Some(value)
            value
          }
          throw new UnsafeOperationRejected(violation.diagnostic)

  private[marcel] def trackedEffectAttempt[A](body: => A): TrackedAttemptResult[A] =
    val previousAttempt = trackedAttempt.get()
    val attempt = new TrackedAttemptScope
    trackedAttempt.set(attempt)
    try
      // Try catches only NonFatal; preserve fatal throws in the outcome.
      val outcome =
        try Success(body)
        catch case t: Throwable => Failure(t)
      TrackedAttemptResult(outcome, attempt.providerOutcome, attempt.violation)
    finally
      if previousAttempt == null then trackedAttempt.remove()
      else trackedAttempt.set(previousAttempt)
