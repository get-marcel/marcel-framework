package marcel.test

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.entity.*
import marcel.effects.{
  CallArgument,
  EffectJournal,
  EffectTraceOutcome,
  EffectTraceRecord,
  JournalEntry,
  PortCall,
  SettledEvaluation
}
import munit.FunSuite

import java.io.IOException
import java.time.Instant

class EffectTraceRecordSpec extends FunSuite:

  private val evaluation = new EffectJournal(CommandName("Send")).startEvaluation()

  private val email =
    PortCall(
      "email",
      "send_!",
      "Receipt",
      List(CallArgument.encoded("to", Json.fromString("a@b.c")))
    )

  private val sent =
    JournalEntry(evaluation, 0, email, Right(Json.obj("id" -> Json.fromString("msg-1"))), 12L)

  private val sentWithoutResult = JournalEntry(evaluation, 1, email, Right(Json.Null), 3L)

  private val reset =
    JournalEntry(evaluation, 0, email, Left(new IOException("connection reset")), 30L)

  private val at = Instant.ofEpochMilli(1754042400000L)

  private def lineOf(
      outcome: EffectTraceOutcome,
      actor: Option[RefTo[User]],
      calls: List[JournalEntry]
  ): String =
    EffectTraceRecord
      .of(CommandName("Send"), ClientReqId("req-1"), actor, SettledEvaluation(outcome, at, calls))
      .asJson
      .noSpaces

  private val invokedLine =
    """{"v":1,"cmdEventId":"evt-1","cmd":"Send","clientReqId":"req-1","txn":"txn-1",""" +
      """"actor":"user-7","t":1754042400000,"effects":[{"seq":0,"port":"email",""" +
      """"method":"send_!","resultType":"Receipt","ms":12,"args":{"to":"a@b.c"},""" +
      """"result":{"id":"msg-1"},"outcome":"ok"},{"seq":1,"port":"email","method":"send_!",""" +
      """"resultType":"Receipt","ms":3,"args":{"to":"a@b.c"},"result":null,"outcome":"ok"}],""" +
      """"outcome":"invoked"}"""

  private val rejectedLine =
    """{"v":1,"cmdEventId":"evt-1","cmd":"Send","clientReqId":"req-1","txn":"txn-1",""" +
      """"actor":null,"t":1754042400000,"effects":[{"seq":0,"port":"email","method":"send_!",""" +
      """"resultType":"Receipt","ms":30,"args":{"to":"a@b.c"},"error":""" +
      """{"class":"java.io.IOException","message":"connection reset"},"outcome":"threw"}],""" +
      """"outcome":"rejected"}"""

  private val supersededLine =
    """{"v":1,"cmdEventId":null,"cmd":"Send","clientReqId":"req-1","txn":null,""" +
      """"actor":null,"t":1754042400000,"effects":[],"round":2,"outcome":"superseded"}"""

  private val abortedLine =
    """{"v":1,"cmdEventId":null,"cmd":"Send","clientReqId":"req-1","txn":null,""" +
      """"actor":"user-7","t":1754042400000,"effects":[{"seq":0,"port":"email",""" +
      """"method":"send_!","resultType":"Receipt","ms":30,"args":{"to":"a@b.c"},"error":""" +
      """{"class":"java.io.IOException","message":"connection reset"},"outcome":"threw"}],""" +
      """"round":1,"outcome":"aborted"}"""

  test("each settled outcome encodes as its frozen trace line") {
    assertEquals(
      lineOf(
        EffectTraceOutcome.Invoked(EventId("evt-1"), TxnId("txn-1")),
        Some(RefTo[User]("user-7")),
        List(sent, sentWithoutResult)
      ),
      invokedLine
    )
    assertEquals(
      lineOf(EffectTraceOutcome.Rejected(EventId("evt-1"), TxnId("txn-1")), None, List(reset)),
      rejectedLine
    )
    assertEquals(lineOf(EffectTraceOutcome.Superseded(2), None, Nil), supersededLine)
    assertEquals(
      lineOf(EffectTraceOutcome.Aborted(1), Some(RefTo[User]("user-7")), List(reset)),
      abortedLine
    )
  }

  test("a frozen trace line decodes back to the record that wrote it") {
    val written = EffectTraceRecord.of(
      CommandName("Send"),
      ClientReqId("req-1"),
      Some(RefTo[User]("user-7")),
      SettledEvaluation(EffectTraceOutcome.Aborted(1), at, List(reset))
    )
    assertEquals(decode[EffectTraceRecord](abortedLine), Right(written))
    assertEquals(
      List(invokedLine, rejectedLine, supersededLine, abortedLine)
        .map(line => decode[EffectTraceRecord](line).map(_.asJson.noSpaces)),
      List(invokedLine, rejectedLine, supersededLine, abortedLine).map(Right(_))
    )
  }
