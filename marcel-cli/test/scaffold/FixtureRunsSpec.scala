package marcel.cli.scaffold

import java.util.concurrent.ConcurrentLinkedQueue
import munit.FunSuite

class FixtureRunsSpec extends FunSuite:

  test("runs every item") {
    val seen = ConcurrentLinkedQueue[Int]()
    FixtureRuns.runInParallel(List(1, 2, 3, 4, 5))(item => seen.add(item): Unit)
    assertEquals(seen.toArray.toList.map(_.asInstanceOf[Int]).sorted, List(1, 2, 3, 4, 5))
  }

  test("does nothing for an empty list") {
    FixtureRuns.runInParallel(List.empty[Int])(_ => fail("must not run"))
  }

  test("reports every failed item and still runs the rest") {
    val seen = ConcurrentLinkedQueue[String]()
    val thrown = intercept[FixtureRuns.FixturesFailed] {
      FixtureRuns.runInParallel(List("a", "b", "c", "d")) { item =>
        seen.add(item): Unit
        if item == "b" || item == "d" then throw IllegalStateException(s"boom $item")
      }
    }
    assertEquals(seen.size, 4)
    assertEquals(thrown.failures.map(_.item).toSet, Set[Any]("b", "d"))
    assert(thrown.getMessage.contains("b: boom b"), thrown.getMessage)
    assert(thrown.getMessage.contains("d: boom d"), thrown.getMessage)
  }

  test("is bounded by parallelism") {
    val active = java.util.concurrent.atomic.AtomicInteger(0)
    val peak = java.util.concurrent.atomic.AtomicInteger(0)
    FixtureRuns.runInParallel(List.range(0, 8), parallelism = 2) { _ =>
      peak.accumulateAndGet(active.incrementAndGet(), math.max): Unit
      Thread.sleep(20)
      active.decrementAndGet(): Unit
    }
    assert(peak.get <= 2, peak.get)
  }
