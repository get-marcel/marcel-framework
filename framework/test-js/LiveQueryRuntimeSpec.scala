package marcel.test

import java.util.concurrent.atomic.AtomicReference

import io.circe.{Decoder, Json}
import marcel.core.*
import marcel.read.*
import marcel.sync.*
import marcel.runtime.*
import marcel.runtime.LiveQueryRuntime.Report
import munit.FunSuite

class LiveQueryRuntimeSpec extends FunSuite:

  private val session = ClientSync.SessionGeneration(0)
  private val monday =
    LiveQueryKey.of(QueryName("StockLevel"), Json.obj("day" -> Json.fromString("monday")))
  private val tuesday =
    LiveQueryKey.of(QueryName("StockLevel"), Json.obj("day" -> Json.fromString("tuesday")))
  private val count = Decoder[Int]

  override def beforeEach(context: BeforeEach): Unit = LiveQueryRuntime.reset(session)

  override def afterEach(context: AfterEach): Unit = LiveQueryRuntime.reset(session)

  private def collector: (AtomicReference[List[Report]], Report => Unit) =
    val reports = new AtomicReference(List.empty[Report])
    val deliver: Report => Unit = report =>
      val _ = reports.updateAndGet(_ :+ report)
    (reports, deliver)

  private def listening(scenario: (() => List[Report]) => Unit): Unit =
    val (reports, deliver) = collector
    LiveQueryRuntime.listen(deliver)
    try scenario(() => reports.get())
    finally LiveQueryRuntime.unlisten(deliver)

  private def readKeys(keys: LiveQueryKey*): Unit =
    keys.foreach(key => LiveQueryRuntime.read(key, count))

  private def ready(value: Int): ClientSync.LiveValue =
    ClientSync.LiveValue.Ready(Json.fromInt(value))

  private def reads(keys: LiveQueryKey*): Report = Report(session, keys.toSet, Map.empty)

  test("read answers the result of a ready key and the last result of a failed one"):
    LiveQueryRuntime.sync(
      session,
      Set(monday, tuesday),
      Map(monday -> ready(3), tuesday -> ClientSync.LiveValue.Failed(Some(Json.fromInt(5))))
    )
    assertEquals(LiveQueryRuntime.read(monday, count), Some(3))
    assertEquals(LiveQueryRuntime.read(tuesday, count), Some(5))

  test("read answers nothing for an unknown, denied or never-answered failed key"):
    LiveQueryRuntime.sync(
      session,
      Set(monday, tuesday),
      Map(monday -> ClientSync.LiveValue.Denied, tuesday -> ClientSync.LiveValue.Failed(None))
    )
    assertEquals(LiveQueryRuntime.read(monday, count), None)
    assertEquals(LiveQueryRuntime.read(tuesday, count), None)
    assertEquals(
      LiveQueryRuntime.read(LiveQueryKey.of(QueryName("Other"), Json.obj()), count),
      None
    )

  test("a pass awaits an answer while a query it read has none"):
    val answers = List(
      Map(tuesday -> ready(3)),
      Map(monday -> ready(3)),
      Map(monday -> ClientSync.LiveValue.Denied),
      Map(monday -> ClientSync.LiveValue.Failed(None))
    )
    LiveQueryRuntime.pass(())
    assert(!LiveQueryRuntime.isAwaitingAnswer)
    LiveQueryRuntime.pass(readKeys(monday))
    assertEquals(
      answers.map { liveValues =>
        LiveQueryRuntime.sync(session, Set(monday), liveValues)
        LiveQueryRuntime.isAwaitingAnswer
      },
      List(true, false, false, false)
    )

  test("answers stop at the first query without a result and leave the page's own results"):
    LiveQueryRuntime.sync(session, Set(monday), Map(monday -> ready(3)))
    val asked = AtomicReference(List.empty[LiveQueryKey])
    def answered(resultOf: LiveQueryKey => Option[Json]): Option[List[Option[Int]]] =
      LiveQueryRuntime.answered { key =>
        val _ = asked.updateAndGet(_ :+ key)
        resultOf(key)
      }(List(tuesday, monday).map(LiveQueryRuntime.read(_, count)))
    assertEquals(answered(_ => None), None)
    assertEquals(asked.getAndSet(Nil), List(monday))
    assertEquals(answered(_ => Some(Json.fromInt(5))), Some(List(Some(5), Some(5))))
    assertEquals(asked.get, List(monday, tuesday))
    assertEquals(LiveQueryRuntime.read(monday, count), Some(3))

  test("a completed pass returns the view's value and reports its keys once while they hold"):
    listening: reports =>
      val rendered = LiveQueryRuntime.pass {
        readKeys(monday, tuesday)
        "rendered"
      }
      LiveQueryRuntime.pass(readKeys(tuesday, monday))
      assertEquals(rendered, "rendered")
      assertEquals(reports(), List(reads(monday, tuesday)))

  test("a read outside a pass and a sync report nothing"):
    listening: reports =>
      LiveQueryRuntime.pass(readKeys(monday))
      readKeys(tuesday)
      LiveQueryRuntime.sync(session, Set.empty, Map.empty)
      assertEquals(reports(), List(reads(monday)))

  test("a pass that throws reports nothing and keeps the keys of the last completed pass"):
    listening: reports =>
      LiveQueryRuntime.pass(readKeys(monday))
      val _ = intercept[IllegalStateException]:
        LiveQueryRuntime.pass {
          readKeys(tuesday)
          throw IllegalStateException("page view failed")
        }
      LiveQueryRuntime.pass(readKeys(monday))
      assertEquals(reports(), List(reads(monday)))

  test("a pass that throws discards the unavailable results it read"):
    listening: reports =>
      LiveQueryRuntime.sync(
        session,
        Set(monday, tuesday),
        Map(monday -> ClientSync.LiveValue.Ready(Json.fromString("three")), tuesday -> ready(3))
      )
      val _ = intercept[IllegalStateException]:
        LiveQueryRuntime.pass {
          readKeys(monday, tuesday)
          throw IllegalStateException("page view failed")
        }
      LiveQueryRuntime.pass(readKeys(tuesday))
      assertEquals(reports(), List(reads(tuesday)))

  test("a pass inside an open pass joins it"):
    listening: reports =>
      val rendered = LiveQueryRuntime.pass {
        readKeys(monday)
        val inner = LiveQueryRuntime.pass {
          readKeys(tuesday)
          "inner"
        }
        readKeys(monday)
        inner
      }
      assertEquals(rendered, "inner")
      assertEquals(reports(), List(reads(monday, tuesday)))

  test("a key one pass omits answers nothing and is reported again once the model drops it"):
    listening: reports =>
      LiveQueryRuntime.pass(readKeys(monday))
      LiveQueryRuntime.sync(session, Set(monday), Map(monday -> ready(3)))
      val answered = LiveQueryRuntime.pass(LiveQueryRuntime.read(monday, count))
      LiveQueryRuntime.pass(())
      val returned = LiveQueryRuntime.pass(LiveQueryRuntime.read(monday, count))
      LiveQueryRuntime.sync(session, Set(monday), Map(monday -> ready(3)))
      val beforeUnwatch = LiveQueryRuntime.pass(LiveQueryRuntime.read(monday, count))
      val beforeUnwatchReports = reports()
      LiveQueryRuntime.sync(session, Set.empty, Map.empty)
      val unwatchedReports = reports()
      val rewatched = LiveQueryRuntime.pass(LiveQueryRuntime.read(monday, count))
      LiveQueryRuntime.sync(session, Set(monday), Map(monday -> ready(4)))
      assertEquals(
        List(answered, returned, beforeUnwatch, rewatched),
        List(Some(3), None, None, None)
      )
      assertEquals(beforeUnwatchReports, List(reads(monday), reads()))
      assertEquals(unwatchedReports, beforeUnwatchReports)
      assertEquals(reports(), List(reads(monday), reads(), reads(monday)))
      assertEquals(LiveQueryRuntime.read(monday, count), Some(4))

  test("a key the model never watched is reported again as soon as a pass reads it"):
    listening: reports =>
      LiveQueryRuntime.pass(readKeys(monday))
      LiveQueryRuntime.pass(())
      LiveQueryRuntime.pass(readKeys(monday))
      assertEquals(reports(), List(reads(monday), reads(), reads(monday)))

  test("a pass completed before anyone listens is reported to the next listener"):
    LiveQueryRuntime.pass(readKeys(monday))
    listening: reports =>
      assertEquals(reports(), List(reads(monday)))

  test("unlisten removes only the listener it names"):
    val (stale, staleListener) = collector
    LiveQueryRuntime.listen(staleListener)
    listening: reports =>
      LiveQueryRuntime.unlisten(staleListener)
      LiveQueryRuntime.pass(readKeys(monday))
      assertEquals(reports(), List(reads(monday)))
    LiveQueryRuntime.pass(readKeys(tuesday))
    LiveQueryRuntime.listen(staleListener)
    LiveQueryRuntime.unlisten(staleListener)
    assertEquals(stale.get(), List(reads(tuesday)))

  test("a denied or failed read is reported with its cause once while its key stays watched"):
    listening: reports =>
      val denied = ClientSync.LiveValue.Denied
      val failed = ClientSync.LiveValue.Failed(Some(Json.fromInt(5)))
      LiveQueryRuntime.sync(session, Set(monday, tuesday), Map(monday -> denied, tuesday -> failed))
      val first = LiveQueryRuntime.pass(
        (LiveQueryRuntime.read(monday, count), LiveQueryRuntime.read(tuesday, count))
      )
      LiveQueryRuntime.pass(readKeys(monday, tuesday))
      LiveQueryRuntime.sync(
        session,
        Set(monday, tuesday),
        Map(monday -> denied, tuesday -> ready(6))
      )
      LiveQueryRuntime.pass(readKeys(monday, tuesday))
      LiveQueryRuntime.sync(session, Set(monday, tuesday), Map(monday -> denied, tuesday -> failed))
      LiveQueryRuntime.pass(readKeys(monday, tuesday))
      val reportedWhileWatched = reports()
      LiveQueryRuntime.sync(session, Set(monday), Map(monday -> denied))
      LiveQueryRuntime.sync(session, Set(monday, tuesday), Map(monday -> denied, tuesday -> failed))
      LiveQueryRuntime.pass(readKeys(monday, tuesday))
      assertEquals(first, (None, Some(5)))
      assertEquals(
        reportedWhileWatched,
        List(
          Report(
            session,
            Set(monday, tuesday),
            Map(
              monday -> LiveQueryUnavailability.Denied,
              tuesday -> LiveQueryUnavailability.Failed
            )
          )
        )
      )
      assertEquals(
        reports().drop(1),
        List(Report(session, Set(monday, tuesday), Map(tuesday -> LiveQueryUnavailability.Failed)))
      )

  test("an undecodable result answers nothing and is reported with its failure while watched"):
    listening: reports =>
      val unreadable = Map(monday -> ClientSync.LiveValue.Ready(Json.fromString("three")))
      val failure = count.decodeJson(Json.fromString("three")).swap.toOption.get
      LiveQueryRuntime.sync(session, Set(monday), unreadable)
      val first = LiveQueryRuntime.pass(LiveQueryRuntime.read(monday, count))
      val again = LiveQueryRuntime.pass(LiveQueryRuntime.read(monday, count))
      LiveQueryRuntime.sync(session, Set.empty, Map.empty)
      LiveQueryRuntime.sync(session, Set(monday), unreadable)
      val rewatched = LiveQueryRuntime.pass(LiveQueryRuntime.read(monday, count))
      val undecodable = Report(
        session,
        Set(monday),
        Map(monday -> LiveQueryUnavailability.Undecodable(failure))
      )
      assertEquals(List(first, again, rewatched), List(None, None, None))
      assertEquals(reports(), List(undecodable, undecodable))

  test("sync with another session starts that session over"):
    listening: reports =>
      LiveQueryRuntime.sync(session, Set(monday), Map(monday -> ready(3)))
      LiveQueryRuntime.pass(readKeys(monday))
      LiveQueryRuntime.sync(session.next, Set.empty, Map.empty)
      val afterSessionChange = LiveQueryRuntime.read(monday, count)
      LiveQueryRuntime.pass(readKeys(monday))
      assertEquals(afterSessionChange, None)
      assertEquals(
        reports(),
        List(reads(monday), Report(session.next, Set(monday), Map.empty))
      )

  test("reset drops the held results and the reported keys"):
    listening: reports =>
      LiveQueryRuntime.sync(session, Set(monday), Map(monday -> ready(3)))
      LiveQueryRuntime.pass(readKeys(monday))
      LiveQueryRuntime.reset(session)
      val afterReset = LiveQueryRuntime.read(monday, count)
      LiveQueryRuntime.pass(readKeys(monday))
      assertEquals(afterReset, None)
      assertEquals(reports(), List(reads(monday), reads(monday)))
