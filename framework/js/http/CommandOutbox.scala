package marcel.http

import io.circe.Json
import marcel.codec.ArgsSignature
import marcel.core.{ClientReqId, CommandName}
import marcel.transport.SeenForm
import marcel.write.InteractiveWrite

import java.time.{Duration, Instant}

// A retained command can only be sent again by an explicit dispatch.
private[marcel] final case class CommandOutbox private (
    private val pending: Vector[CommandOutbox.Pending]
)

private[marcel] object CommandOutbox:
  private val Deadline = Duration.ofMillis(InteractiveWrite.Deadline.toMillis)
  private val Backoff = Vector(250L, 500L, 1000L, 2000L).map(Duration.ofMillis)

  val empty: CommandOutbox = CommandOutbox(Vector.empty)

  final case class OutgoingCommand(
      id: ClientReqId,
      name: CommandName,
      args: Json,
      signature: Option[ArgsSignature],
      seen: SeenForm = SeenForm.none
  )

  enum AppliedOnServer:
    /** No attempt reached the write: the command was not applied. */
    case No

    /** An attempt got no answer, or the app answered that the outcome is unknown: the command may
      * have been applied.
      */
    case Maybe

  enum Answer[+R]:
    /** A final answer; this command will not be sent again. */
    case Decided(result: R)

    /** The app refused the command before applying it. */
    case Refused

    /** The app answered that the command may still apply; it is not sent again. */
    case OutcomeUnknown

    /** The network failed before an answer arrived. */
    case Uncertain

    /** The shell stopped waiting at the deadline; it is not sent again. */
    case DeadlinePassed

  enum Event[+R]:
    case Dispatched(command: OutgoingCommand)
    case Answered(id: ClientReqId, answer: Answer[R])
    case Woke
    case ServerAnswering

  enum Outcome[+R]:
    case Decided(result: R)
    case GaveUp(appliedOnServer: AppliedOnServer)

  enum Directive[+R]:
    /** Every attempt uses the deadline set when the command was dispatched. */
    case Send(command: OutgoingCommand, abortAt: Instant)
    case Settled(id: ClientReqId, outcome: Outcome[R])

  final case class Result[+R](outbox: CommandOutbox, directives: List[Directive[R]])

  private enum Delivery:
    case InFlight(attempt: Int)
    case WaitingToRetry(attempt: Int, retryAt: Instant)
    case Retained

  private final case class Pending(
      command: OutgoingCommand,
      deadline: Instant,
      appliedOnServer: AppliedOnServer,
      delivery: Delivery
  )

  def transition[R](outbox: CommandOutbox, event: Event[R], now: Instant): Result[R] =
    event match
      case Event.Dispatched(requested) =>
        val retained = retryCommand(outbox, requested.id)
        val command = retained.getOrElse(requested)
        val sent = Pending(
          command,
          now.plus(Deadline),
          retained.fold(AppliedOnServer.No)(_ => AppliedOnServer.Maybe),
          Delivery.InFlight(1)
        )
        Result(
          outbox.copy(pending = outbox.pending.filterNot(_.command.id == command.id) :+ sent),
          List(Directive.Send(command, sent.deadline))
        )
      case Event.Answered(id, answer) =>
        outbox.pending.zipWithIndex
          .find((entry, _) => entry.command.id == id)
          .fold(Result(outbox, Nil)) { (current, index) =>
            (current.delivery, answer) match
              case (Delivery.InFlight(attempt), _) =>
                answered(outbox, index, current, attempt, answer, now)
              case (Delivery.Retained, Answer.Decided(result)) =>
                Result(
                  discard(outbox, Set(id)),
                  List(Directive.Settled(id, Outcome.Decided(result)))
                )
              case _ => Result(outbox, Nil)
          }
      case Event.Woke | Event.ServerAnswering => release(outbox, now)

  def retryCommand(outbox: CommandOutbox, id: ClientReqId): Option[OutgoingCommand] =
    outbox.pending.collectFirst {
      case Pending(command, _, _, Delivery.Retained) if command.id == id =>
        command
    }

  def isUnresolved(outbox: CommandOutbox, id: ClientReqId): Boolean =
    retryCommand(outbox, id).isDefined

  def discard(outbox: CommandOutbox, ids: Set[ClientReqId]): CommandOutbox =
    outbox.copy(pending = outbox.pending.filterNot(entry => ids(entry.command.id)))

  private def retained(entry: Pending, outcome: Outcome[?]): List[Pending] = outcome match
    case Outcome.GaveUp(AppliedOnServer.Maybe) => List(entry.copy(delivery = Delivery.Retained))
    case _ => Nil

  /** When the shell must deliver [[Event.Woke]]; `None` while no command waits to be re-sent. */
  def wakeAt(outbox: CommandOutbox): Option[Instant] =
    outbox.pending.collect { case Pending(_, _, _, Delivery.WaitingToRetry(_, retryAt)) =>
      retryAt
    }.minOption

  private def answered[R](
      outbox: CommandOutbox,
      index: Int,
      current: Pending,
      attempt: Int,
      answer: Answer[R],
      now: Instant
  ): Result[R] =
    val id = current.command.id
    def settle(outcome: Outcome[R]) =
      Result(
        outbox.copy(
          pending = outbox.pending.patch(index, retained(current, outcome), 1)
        ),
        List(Directive.Settled(id, outcome))
      )
    def retryRefusal() =
      if !now.isBefore(current.deadline) then settle(Outcome.GaveUp(current.appliedOnServer))
      else
        val backedOff = now.plus(Backoff(math.min(attempt, Backoff.size) - 1))
        val retryAt = if backedOff.isAfter(current.deadline) then current.deadline else backedOff
        val waiting = current.copy(delivery = Delivery.WaitingToRetry(attempt, retryAt))
        Result(outbox.copy(pending = outbox.pending.updated(index, waiting)), Nil)
    answer match
      case Answer.Decided(result) => settle(Outcome.Decided(result))
      case Answer.Refused => retryRefusal()
      case Answer.OutcomeUnknown | Answer.DeadlinePassed | Answer.Uncertain =>
        settle(Outcome.GaveUp(AppliedOnServer.Maybe))

  private def release[R](
      outbox: CommandOutbox,
      now: Instant
  ): Result[R] =
    val (kept, directives) =
      outbox.pending.foldLeft((Vector.empty[Pending], List.empty[Directive[R]])) {
        case ((kept, directives), current @ Pending(command, deadline, applied, delivery)) =>
          delivery match
            case Delivery.InFlight(_) | Delivery.Retained => (kept :+ current, directives)
            case Delivery.WaitingToRetry(_, _) if !now.isBefore(deadline) =>
              val outcome = Outcome.GaveUp(applied)
              (
                kept ++ retained(current, outcome),
                directives :+ Directive.Settled(command.id, outcome)
              )
            case Delivery.WaitingToRetry(attempt, retryAt) =>
              if !now.isBefore(retryAt) then
                val resent = current.copy(delivery = Delivery.InFlight(attempt + 1))
                (kept :+ resent, directives :+ Directive.Send(command, deadline))
              else (kept :+ current, directives)
      }
    Result(outbox.copy(pending = kept), directives)
