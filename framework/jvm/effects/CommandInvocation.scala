package marcel.effects

import marcel.core.{CommandName, Commit, Event}

import java.time.Instant
import java.util.UUID
import scala.util.Try

final case class SettledEvaluation(
    outcome: EffectTraceOutcome,
    at: Instant,
    calls: List[JournalEntry]
)

/** One command or webhook invocation. Every evaluation's `Clock` port returns the invocation
  * clock's instant, and each evaluation's k-th draw of a kind from its `Random` port returns the
  * same value, drawn once from the registry's own `Random`, so a `SeededRandom` fake still decides
  * it. A draw that threw throws again at the same position.
  */
final class CommandInvocation[Ports] private (
    val clock: Clock,
    journal: EffectJournal,
    pinnedPorts: JournalEvaluation => Ports
):
  // Mutable: survives a cancel that drops the commit result; synchronized.
  private var requestCommit = Option.empty[RequestCommit]

  def startEvaluation(): (JournalEvaluation, Ports) =
    val evaluation = journal.startEvaluation()
    (evaluation, pinnedPorts(evaluation))

  def recordCommit(evaluation: JournalEvaluation, commit: Commit): Unit = synchronized {
    requestCommit = Some(RequestCommit.ByEvaluation(evaluation, commit))
  }

  /** Records that another invocation with this request's `clientReqId` committed it. */
  def recordCommitByAnotherInvocation(): Unit = synchronized {
    requestCommit = Some(RequestCommit.ByAnotherInvocation)
  }

  /** Each evaluation's calls, settled by the recorded commit: the committing evaluation's calls
    * take its command's outcome and instant, every other evaluation's calls are superseded, and
    * with no commit every call is aborted. `now` dates the uncommitted ones.
    */
  def settle(now: Instant): List[SettledEvaluation] =
    val settledBy = synchronized(requestCommit)
    journal.entries
      .groupBy(_.evaluation)
      .toList
      .sortBy((evaluation, _) => evaluation.number)
      .map { (evaluation, calls) =>
        settledBy match
          case Some(RequestCommit.ByEvaluation(committing, commit)) if committing eq evaluation =>
            val head = commit.events.head
            SettledEvaluation(committedOutcome(head), head.envelope.t, calls)
          case Some(_) =>
            SettledEvaluation(EffectTraceOutcome.Superseded(evaluation.number), now, calls)
          case None => SettledEvaluation(EffectTraceOutcome.Aborted(evaluation.number), now, calls)
      }

  private def committedOutcome(head: Event): EffectTraceOutcome = head match
    case _: Event.CommandRejected =>
      EffectTraceOutcome.Rejected(head.envelope.id, head.envelope.txn)
    case _ => EffectTraceOutcome.Invoked(head.envelope.id, head.envelope.txn)

object CommandInvocation:

  def of[Ports](
      commandName: CommandName,
      commandPorts: CommandPortRegistry[Ports],
      clock: Clock,
      log: String => Unit = _ => ()
  ): CommandInvocation[Ports] =
    new CommandInvocation(clock, new EffectJournal(commandName, log), commandPorts.pinnedTo(clock))

private enum RequestCommit:
  case ByEvaluation(evaluation: JournalEvaluation, commit: Commit)
  case ByAnotherInvocation

private enum Draw[A]:
  case NextLong extends Draw[Long]
  case NextUuid extends Draw[UUID]
  case NextBytes(size: Int) extends Draw[Array[Byte]]

private final class RandomTape(source: Random):
  // Mutable: shared by every evaluation; guarded by this tape's monitor.
  private var outcomes = Map.empty[Draw[?], Vector[Try[Any]]]

  def replay(): Random = new Random:
    // Mutable: guarded by the owning RandomTape's monitor.
    private var positions = Map.empty[Draw[?], Int]

    def nextLong_!()(using ReadEffect): Long =
      draw(Draw.NextLong)(source.nextLong_!())

    def nextUuid_!()(using ReadEffect): UUID =
      draw(Draw.NextUuid)(source.nextUuid_!())

    def nextBytes_!(n: Int)(using ReadEffect): Array[Byte] =
      draw(Draw.NextBytes(n))(source.nextBytes_!(n).clone()).clone()

    private def draw[A](kind: Draw[A])(fresh: => A): A =
      RandomTape.this
        .synchronized {
          val position = positions.getOrElse(kind, 0)
          positions = positions.updated(kind, position + 1)
          val drawn = outcomes.getOrElse(kind, Vector.empty)
          if position == drawn.size then outcomes = outcomes.updated(kind, drawn :+ Try(fresh))
          outcomes(kind)(position)
        }
        .get
        .asInstanceOf[A]
