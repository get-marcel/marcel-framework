package marcel.test

import io.circe.Json
import marcel.core.*
import marcel.effects.{CallArgument, EffectJournal, JournalEntry, JournalEvaluation, PortCall}
import munit.FunSuite

import java.util.concurrent.{CompletableFuture, CountDownLatch, TimeUnit}

class EffectJournalSpec extends FunSuite:

  private def freshJournal(): EffectJournal =
    new EffectJournal(CommandName("ChargeOrder"))

  private def portCall(port: String, method: String, resultType: String)(
      arguments: (String, Json)*
  ): PortCall =
    PortCall(
      port,
      method,
      resultType,
      arguments.toList.map((name, json) => CallArgument.encoded(name, json))
    )

  private final class Vendor:
    var liveCalls = 0

    def lookup(evaluation: JournalEvaluation, id: String): Int =
      evaluation.call(portCall("vendor", "lookup_!", "Int")("id" -> Json.fromString(id))) {
        liveCalls += 1
        liveCalls
      }(Json.fromInt)

  private def callsOf(journal: EffectJournal, evaluation: JournalEvaluation): List[JournalEntry] =
    journal.entries.filter(_.evaluation eq evaluation)

  test("records evaluation, seq, port, method, args, result and duration"):
    val journal = freshJournal()
    val evaluation = journal.startEvaluation()
    val out =
      evaluation.call(portCall("stripe", "charge_!", "Int")("amount" -> Json.fromInt(5)))(42)(
        Json.fromInt
      )
    assertEquals(out, 42)
    val entry = callsOf(journal, evaluation) match
      case List(e) => e
      case other => fail(s"expected exactly one call, got $other")
    assertEquals(entry.evaluation.number, 1)
    assertEquals(entry.seq, 0)
    assertEquals(
      (entry.call.port, entry.call.method, entry.call.resultType),
      ("stripe", "charge_!", "Int")
    )
    assertEquals(entry.argsJson, Json.obj("amount" -> Json.fromInt(5)))
    assertEquals(entry.outcome, Right(Json.fromInt(42)))
    assertEquals(entry.outcomeLabel, "ok")
    assert(entry.durationMs >= 0)

  test("a throwing call is recorded and rethrown"):
    val journal = freshJournal()
    val evaluation = journal.startEvaluation()
    val thrown = intercept[IllegalStateException] {
      evaluation.call[Int](portCall("stripe", "charge_!", "Int")()) {
        throw new IllegalStateException("boom")
      }(_ => Json.Null)
    }
    assertEquals(thrown.getMessage, "boom")
    val entry = callsOf(journal, evaluation).head
    assertEquals(entry.outcomeLabel, "threw")
    assert(entry.outcome.left.exists(_ eq thrown))

  test("a call that recurses endlessly is recorded"):
    val journal = freshJournal()
    val evaluation = journal.startEvaluation()
    val thrown = intercept[AppCodeFailure](
      evaluation.call(portCall("vendor", "lookup_!", "Int")())(EndlessRecursion.depth(0))(
        Json.fromInt
      )
    )
    assertEquals(callsOf(journal, evaluation).map(_.outcome), List(Left(thrown)))

  test("a result whose encoder throws is recorded as an encoding failure"):
    val journal = freshJournal()
    val evaluation = journal.startEvaluation()
    val out =
      evaluation.call(portCall("vendor", "store_!", "Int")())(7)(_ =>
        throw new RuntimeException("result encoder")
      )
    assertEquals(out, 7)
    assertEquals(
      journal.entries.map(_.outcome),
      List(Right(Json.fromString("<result-encoding-failed>")))
    )

  test("encoded payloads above 16 KB are truncated to a preview stub"):
    val journal = freshJournal()
    val evaluation = journal.startEvaluation()
    val big = "x" * (20 * 1024)
    val _ =
      evaluation.call(portCall("llm", "complete_!", "String")("prompt" -> Json.fromString(big)))(
        big
      )(Json.fromString)
    val entry = callsOf(journal, evaluation).head
    for json <- List(entry.argsJson) ++ entry.outcome.toOption do
      assertEquals(json.hcursor.get[Boolean]("_truncated"), Right(true))
      assertEquals(json.hcursor.get[String]("preview").map(_.length), Right(2000))

  test("every evaluation runs every call live and numbers its own calls from 0"):
    val journal = freshJournal()
    val vendor = Vendor()
    def evaluate(evaluation: JournalEvaluation): List[Int] =
      List("a", "b").map(vendor.lookup(evaluation, _))
    val first = journal.startEvaluation()
    assertEquals(evaluate(first), List(1, 2))
    val second = journal.startEvaluation()
    assertEquals(evaluate(second), List(3, 4))
    assertEquals(vendor.liveCalls, 4)
    assertEquals(
      callsOf(journal, second).map(entry => (entry.seq, entry.outcome)),
      List(0 -> Right(Json.fromInt(3)), 1 -> Right(Json.fromInt(4)))
    )
    assertEquals(callsOf(journal, first).map(_.seq), List(0, 1))

  test("one evaluation's live call does not block another evaluation's call"):
    val journal = freshJournal()
    val first = journal.startEvaluation()
    val second = journal.startEvaluation()
    val firstStarted = new CountDownLatch(1)
    val secondRan = new CountDownLatch(1)
    val firstResult = new CompletableFuture[Boolean]()
    val firstThread = new Thread(() =>
      val waited = first.call(portCall("vendor", "await_!", "Boolean")()) {
        firstStarted.countDown()
        secondRan.await(5, TimeUnit.SECONDS)
      }(Json.fromBoolean)
      val _ = firstResult.complete(waited)
    )
    firstThread.start()
    assert(firstStarted.await(5, TimeUnit.SECONDS))
    val _ = second.call(portCall("vendor", "ping_!", "Int")()) {
      secondRan.countDown()
      1
    }(Json.fromInt)
    assertEquals(firstResult.get(10, TimeUnit.SECONDS), true)
    assertEquals(callsOf(journal, first).map(_.call.method), List("await_!"))
    assertEquals(callsOf(journal, second).map(_.call.method), List("ping_!"))
