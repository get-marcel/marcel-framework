package marcel.test

import java.util.concurrent.atomic.AtomicReference

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.policy.*
import marcel.read.*
import marcel.sync.*
import marcel.page.*
import marcel.runtime.*
import marcel.runtime.LiveQueryRuntime.Report
import munit.FunSuite

class LiveSpec extends FunSuite:

  final case class StockArgs(day: String) derives MarcelCodec
  final case class Stock(count: Int) derives MarcelCodec

  object StockLevel extends LiveQuerySpec[Any, Unit, StockArgs, Unit, Stock]:
    def access: AccessRule[Any, Unit, StockArgs, Unit] = AccessRule.public[Any, StockArgs]

  private val session = ClientSync.SessionGeneration(0)
  private val monday = StockArgs("monday")

  override def beforeEach(context: BeforeEach): Unit = LiveQueryRuntime.reset(session)

  override def afterEach(context: AfterEach): Unit = LiveQueryRuntime.reset(session)

  private def hold(value: Json): Unit =
    val key = StockLevel.key(monday)
    LiveQueryRuntime.sync(session, Set(key), Map(key -> ClientSync.LiveValue.Ready(value)))

  private def passReporting[A](pageView: => A): (A, List[Report]) =
    val reports = new AtomicReference(List.empty[Report])
    val deliver: Report => Unit = report =>
      val _ = reports.updateAndGet(_ :+ report)
    LiveQueryRuntime.listen(deliver)
    try (LiveQueryRuntime.pass(pageView), reports.get())
    finally LiveQueryRuntime.unlisten(deliver)

  test("fold answers the pending value for Pending without running the ready branch"):
    val pending: Live[Stock] = Live.Pending
    assertEquals(pending.fold("pending")(_ => fail("ready branch ran")), "pending")

  test("fold applies the ready branch to the held value without evaluating the pending one"):
    val ready: Live[Stock] = Live.Ready(Stock(3))
    assertEquals(ready.fold(fail("pending value evaluated"))(_.count), 3)

  test("watch reads Pending while no result is held for the arguments"):
    hold(Stock(3).asJson)
    assertEquals(StockLevel.watch(StockArgs("tuesday")), Live.Pending)

  test("watch reads Ready with the decoded result held for the arguments"):
    hold(Stock(3).asJson)
    assertEquals(StockLevel.watch(monday), Live.Ready(Stock(3)))

  test("watch reports the key it read for the page-view pass"):
    val (read, reports) = passReporting(StockLevel.watch(monday))
    assertEquals(read, Live.Pending)
    assertEquals(reports, List(Report(session, Set(StockLevel.key(monday)), Map.empty)))

  test("watch reads Pending for a held result that does not decode and reports why"):
    hold(Json.fromString("not a stock"))
    val (read, reports) = passReporting(StockLevel.watch(monday))
    val key = StockLevel.key(monday)
    val failure =
      StockLevel.resultDecoder.decodeJson(Json.fromString("not a stock")).swap.toOption.get
    assertEquals(read, Live.Pending)
    assertEquals(
      reports,
      List(Report(session, Set(key), Map(key -> LiveQueryUnavailability.Undecodable(failure))))
    )

  test("watch keeps the last result of a failed query and reports it unavailable"):
    val key = StockLevel.key(monday)
    LiveQueryRuntime.sync(
      session,
      Set(key),
      Map(key -> ClientSync.LiveValue.Failed(Some(Stock(3).asJson)))
    )
    val (read, reports) = passReporting(StockLevel.watch(monday))
    assertEquals(read, Live.Ready(Stock(3)))
    assertEquals(
      reports,
      List(Report(session, Set(key), Map(key -> LiveQueryUnavailability.Failed)))
    )
