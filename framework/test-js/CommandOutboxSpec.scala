package marcel.test

import io.circe.Json
import marcel.codec.ArgsSignature
import marcel.core.{ClientReqId, CommandName}
import marcel.http.CommandOutbox
import marcel.http.CommandOutbox.{
  AppliedOnServer,
  Answer,
  Directive,
  Event,
  OutgoingCommand,
  Outcome
}
import munit.FunSuite

import java.time.Instant

class CommandOutboxSpec extends FunSuite:
  private val start = Instant.parse("2026-11-20T10:00:00Z")
  private def at(millis: Long): Instant = start.plusMillis(millis)

  private val save =
    OutgoingCommand(
      ClientReqId("save"),
      CommandName("saveTask"),
      Json.obj("title" -> Json.fromString("Bread")),
      Some(ArgsSignature("save-v1"))
    )
  private val markDone =
    OutgoingCommand(
      ClientReqId("done"),
      CommandName("markDone"),
      Json.obj("task" -> Json.fromString("t1")),
      Some(ArgsSignature("done-v1"))
    )

  private val refused = Answer.Refused
  private val unanswered = Answer.Uncertain

  private def sent(command: OutgoingCommand, now: Instant = start): CommandOutbox =
    CommandOutbox.transition(CommandOutbox.empty, Event.Dispatched(command), now).outbox

  test("a command is sent as soon as it is dispatched"):
    val result = CommandOutbox.transition(CommandOutbox.empty, Event.Dispatched(save), start)
    assertEquals(result.directives, List(Directive.Send(save, at(30_000))))
    assertEquals(CommandOutbox.wakeAt(result.outbox), None)

  test("commands are on the wire at once and settle in the order they are answered"):
    val both = CommandOutbox.transition(sent(save), Event.Dispatched(markDone), at(10))
    assertEquals(both.directives, List(Directive.Send(markDone, at(30_010))))
    val doneFirst = CommandOutbox.transition(
      both.outbox,
      Event.Answered(markDone.id, Answer.Decided("done")),
      at(20)
    )
    assertEquals(
      doneFirst.directives,
      List(Directive.Settled(markDone.id, Outcome.Decided("done")))
    )
    val saved = CommandOutbox.transition(
      doneFirst.outbox,
      Event.Answered(save.id, Answer.Decided("saved")),
      at(30)
    )
    assertEquals(saved.directives, List(Directive.Settled(save.id, Outcome.Decided("saved"))))

  test("a refused command is sent again with the same id and args, then delivered"):
    val firstRefusal =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, refused), at(100))
    assertEquals(firstRefusal.directives, Nil)
    assertEquals(CommandOutbox.wakeAt(firstRefusal.outbox), Some(at(350)))
    assertEquals(CommandOutbox.transition(firstRefusal.outbox, Event.Woke, at(349)).directives, Nil)
    val resent = CommandOutbox.transition(firstRefusal.outbox, Event.Woke, at(350))
    assertEquals(resent.directives, List(Directive.Send(save, at(30_000))))
    val delivered =
      CommandOutbox.transition(
        resent.outbox,
        Event.Answered(save.id, Answer.Decided("applied")),
        at(400)
      )
    assertEquals(delivered.directives, List(Directive.Settled(save.id, Outcome.Decided("applied"))))

  test("a command in flight is never sent again before its attempt answers"):
    val onTheWire = sent(save)
    assertEquals(CommandOutbox.wakeAt(onTheWire), None)
    assertEquals(CommandOutbox.transition(onTheWire, Event.Woke, at(29_000)).directives, Nil)
    assertEquals(
      CommandOutbox.transition(onTheWire, Event.ServerAnswering, at(100)).directives,
      Nil
    )

  test("the wait between attempts grows to two seconds"):
    val waits = (1 to 6)
      .scanLeft((sent(save), start)) { case ((outbox, now), _) =>
        val waiting = CommandOutbox.transition(outbox, Event.Answered(save.id, refused), now).outbox
        val retryAt = CommandOutbox.wakeAt(waiting).get
        (CommandOutbox.transition(waiting, Event.Woke, retryAt).outbox, retryAt)
      }
      .map(_._2)
      .sliding(2)
      .map { case Seq(before, after) => after.toEpochMilli - before.toEpochMilli }
      .toList
    assertEquals(waits, List(250L, 500L, 1000L, 2000L, 2000L, 2000L))

  test("a refusal after the deadline gives up knowing the command was not applied"):
    val result = CommandOutbox.transition(sent(save), Event.Answered(save.id, refused), at(30_000))
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.No)))
    )
    assertEquals(CommandOutbox.wakeAt(result.outbox), None)

  test("a refusal after an explicit retry does not rule out the original write"):
    val uncertain =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, unanswered), at(100)).outbox
    val explicit =
      CommandOutbox.transition(uncertain, Event.Dispatched(save), at(200)).outbox
    val result = CommandOutbox.transition(explicit, Event.Answered(save.id, refused), at(31_000))
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.Maybe)))
    )

  test("a command waiting at its deadline gives up instead of sending"):
    val waiting =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, refused), at(29_900)).outbox
    assertEquals(CommandOutbox.wakeAt(waiting), Some(at(30_000)))
    val result = CommandOutbox.transition(waiting, Event.Woke, at(30_000))
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.No)))
    )
    assertEquals(CommandOutbox.wakeAt(result.outbox), None)

  test("an unanswered attempt needs verification immediately and reconnect sends nothing"):
    val result =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, unanswered), at(100))
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.Maybe)))
    )
    assertEquals(CommandOutbox.retryCommand(result.outbox, save.id), Some(save))
    assertEquals(
      CommandOutbox.transition(result.outbox, Event.ServerAnswering, at(150)).directives,
      Nil
    )
    assertEquals(CommandOutbox.transition(result.outbox, Event.Woke, at(400)).directives, Nil)
    assertEquals(CommandOutbox.wakeAt(result.outbox), None)

  test("a refused command waits out its backoff when the server answers again"):
    val waiting =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, refused), at(20)).outbox
    val answering = CommandOutbox.transition(waiting, Event.ServerAnswering, at(30))
    assertEquals(answering.directives, Nil)
    assertEquals(CommandOutbox.wakeAt(answering.outbox), Some(at(270)))
    assertEquals(
      CommandOutbox.transition(answering.outbox, Event.Woke, at(270)).directives,
      List(Directive.Send(save, at(30_000)))
    )

  test("a server that answers again after the deadline gets nothing sent"):
    val waiting =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, refused), at(100)).outbox
    val result = CommandOutbox.transition(waiting, Event.ServerAnswering, at(30_000))
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.No)))
    )

  test("a resend is aborted at the deadline counted from dispatch"):
    val waiting =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, refused), at(20_000)).outbox
    val resent = CommandOutbox.transition(waiting, Event.Woke, at(20_250))
    assertEquals(resent.directives, List(Directive.Send(save, at(30_000))))

  test("an attempt aborted at the deadline gives up as possibly applied"):
    val result =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, unanswered), at(30_000))
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.Maybe)))
    )
    assertEquals(CommandOutbox.wakeAt(result.outbox), None)

  test("an answer for a command not in flight changes nothing"):
    val waiting =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, refused), at(100)).outbox
    val result =
      CommandOutbox.transition(waiting, Event.Answered(save.id, Answer.Decided("late")), at(120))
    assertEquals(result.directives, Nil)
    assertEquals(result.outbox, waiting)

  test("an app answer that the outcome is unknown gives up as possibly applied"):
    val result =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, Answer.OutcomeUnknown), at(100))
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.Maybe)))
    )
    assertEquals(CommandOutbox.wakeAt(result.outbox), None)

  test("a request the shell stopped waiting for at the deadline gives up as possibly applied"):
    val result = CommandOutbox.transition(
      sent(save),
      Event.Answered(save.id, Answer.DeadlinePassed),
      at(30_000)
    )
    assertEquals(
      result.directives,
      List(Directive.Settled(save.id, Outcome.GaveUp(AppliedOnServer.Maybe)))
    )
    assertEquals(CommandOutbox.wakeAt(result.outbox), None)

  test("an ambiguous deadline retains the original encoded payload for explicit retry only"):
    val stopped = CommandOutbox.transition(
      sent(save),
      Event.Answered(save.id, Answer.DeadlinePassed),
      at(30_000)
    )
    assert(CommandOutbox.isUnresolved(stopped.outbox, save.id))
    assertEquals(
      CommandOutbox.transition(stopped.outbox, Event.ServerAnswering, at(31_000)).directives,
      Nil
    )
    val changed = save.copy(args = Json.obj("title" -> Json.fromString("Replacement")))
    val retry = CommandOutbox.transition(stopped.outbox, Event.Dispatched(changed), at(32_000))
    assertEquals(retry.directives, List(Directive.Send(save, at(62_000))))
    val done = CommandOutbox.transition(
      retry.outbox,
      Event.Answered(save.id, Answer.Decided("saved")),
      at(32_100)
    )
    assertEquals(done.directives, List(Directive.Settled(save.id, Outcome.Decided("saved"))))
    assertEquals(CommandOutbox.retryCommand(done.outbox, save.id), None)

  test("a recovered receipt prevents later timers from sending the retained command"):
    val stopped =
      CommandOutbox.transition(sent(save), Event.Answered(save.id, Answer.OutcomeUnknown), at(100))
    val recovered = CommandOutbox.discard(stopped.outbox, Set(save.id))
    assertEquals(CommandOutbox.retryCommand(recovered, save.id), None)
    val fresh = CommandOutbox.transition(recovered, Event.Dispatched(markDone), at(300))
    assertEquals(fresh.directives, List(Directive.Send(markDone, at(30_300))))
