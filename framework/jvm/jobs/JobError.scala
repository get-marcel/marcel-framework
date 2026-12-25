package marcel.jobs

import cats.effect.IO
import marcel.core.{CommandRejectedError, EventDraft, OperationError}
import marcel.effects.{EncodedKnownError, ParkCause}
import marcel.read.{HistoryReadException, HistoryReadFailure}

import scala.util.Try

sealed trait JobError:
  def message: String
  def cause: Option[Throwable]
  def events: List[EventDraft] = Nil
  private[marcel] def knownError: Option[EncodedKnownError] = None

object JobError:
  /** A definite, ordinary retryable job failure. */
  final case class Retryable(
      message: String,
      cause: Option[Throwable] = None
  ) extends JobError

  /** Framework-internal retryable unknown outcome for a provider-idempotent tracked effect. */
  private[marcel] final case class ProviderOutcomeUnknown(
      message: String,
      cause: Option[Throwable] = None
  ) extends JobError

  // Automatic dispatch must never retry a park request.
  private[marcel] sealed trait ParkRequest extends JobError:
    def parkCause: ParkCause

  private[marcel] final case class NeedsReconciliation(
      parkCause: ParkCause,
      message: String,
      cause: Option[Throwable] = None
  ) extends ParkRequest

  /** A late provider success can settle this recovered `AtMostOnce` park. */
  private[marcel] final case class RecoveryNeedsReconciliation(message: String) extends ParkRequest:
    def parkCause: ParkCause = ParkCause.CrashedMidAttempt
    def cause: Option[Throwable] = None

  /** Framework-internal: the registered port returned provider success, but handler-local logic
    * then returned/threw a failure. The provider truth is irreversible, so JobWorker settles Sent
    * and records a local-completion failure instead of retrying or contradicting it.
    */
  private[marcel] final case class ProviderSucceededLocalFailure(
      message: String,
      cause: Option[Throwable] = None
  ) extends JobError

  private[marcel] final case class KnownFailure(error: EncodedKnownError) extends JobError:
    def message: String = error.description
    def cause: Option[Throwable] = None
    override private[marcel] def knownError: Option[EncodedKnownError] = Some(error)

  private[marcel] type DefiniteFailure = KnownFailure | Permanent

  /** Known answer of the keyed provider call; settles an earlier unknown. */
  private[marcel] final case class KeyedProviderAnswer(failure: DefiniteFailure) extends JobError:
    def message: String = failure.message
    def cause: Option[Throwable] = failure.cause
    override def events: List[EventDraft] = failure.events
    override private[marcel] def knownError: Option[EncodedKnownError] = failure.knownError

  /** A hook's throw or refusal becomes the failure reason, worded apart. */
  private[marcel] def terminalHookResult(
      run: IO[Either[JobError, List[EventDraft]]]
  ): IO[Either[String, List[EventDraft]]] =
    run.attempt.map {
      case Right(Right(drafts)) => Right(drafts)
      case Right(Left(problem)) =>
        Left(s"terminal or reconciliation hook failed: ${problem.message}")
      case Left(thrown) => Left(s"terminal or reconciliation hook threw: ${formatThrown(thrown)}")
    }

  /** The rejection errors without detail, joined by `; `; a fixed reason when that is blank. */
  private[marcel] def rejectionReason(rejected: CommandRejectedError): String =
    val rendered = rejected.errors.map(OperationError.lineWithoutDetail).mkString("; ")
    if rendered.trim.nonEmpty then rendered else "local completion drafts were rejected"

  private[marcel] def formatThrown(thrown: Throwable): String =
    val name = thrown.getClass.getSimpleName
    Try(Option(thrown.getMessage).getOrElse("")).fold(_ => name, detail => s"$name: $detail")

  private[marcel] def thrown(error: Throwable, context: String = ""): JobError =
    val message = context + formatThrown(error)
    error match
      case _: StackOverflowError => Permanent(message, Some(error))
      case _: InterruptedException | _: VirtualMachineError => Retryable(message, Some(error))
      case read: HistoryReadException if read.failure.isInstanceOf[HistoryReadFailure.Unreadable] =>
        Retryable(message, Some(error))
      case _ => Permanent(message, Some(error))

  /** A definite terminal job failure. Unknown provider outcomes use the internal variants above. */
  final case class Permanent(
      message: String,
      cause: Option[Throwable] = None,
      override val events: List[EventDraft] = Nil
  ) extends JobError
