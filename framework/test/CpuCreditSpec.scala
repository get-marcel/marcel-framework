package marcel.runtime

import cats.effect.IO
import cats.effect.testkit.TestControl
import munit.CatsEffectSuite

import scala.concurrent.duration.*

class CpuCreditSpec extends CatsEffectSuite:
  private val idle = CpuTimes(worked = 10.seconds, withheld = 1.second, cpus = 1)

  test("reads the times of all CPUs from /proc/stat"):
    val stat =
      """cpu  994 1 28 200 7 2 3 50 0 0
        |cpu0 500 1 14 100 4 1 1 25 0 0
        |cpu1 494 0 14 100 3 1 2 25 0 0
        |intr 12 0
        |""".stripMargin
    assertEquals(
      CpuTimes.parse(stat),
      Some(CpuTimes(worked = 10280.millis, withheld = 500.millis, cpus = 2))
    )

  test("does not read other text as CPU times"):
    assertEquals(CpuTimes.parse(""), None)
    assertEquals(CpuTimes.parse("cpu  1 2 x 4 5 6 7 8\ncpu0 1 2 3 4 5 6 7 8"), None)
    assertEquals(CpuTimes.parse("cpu  1 2 3\ncpu0 1 2 3"), None)

  test("the credit is spent once the host withholds the CPU for seconds"):
    assert(!CpuCredit.isSpent(idle, idle.copy(withheld = 5900.millis)))
    assert(CpuCredit.isSpent(idle, idle.copy(withheld = 6.seconds)))

  test("a machine saves its share of each CPU, less what it uses"):
    val now = idle.copy(worked = 11.seconds)
    assertEquals(CpuCredit.saved(idle, now, 32.seconds), 1.second)
    assertEquals(
      CpuCredit.saved(idle.copy(cpus = 2), now.copy(cpus = 2), 32.seconds),
      3.seconds
    )

  test("saves until the cost of a handoff is there, or for the longest wait"):
    for
      idleWait <- timeToSave(_ => idle)
      busyWait <- timeToSave(at => idle.copy(worked = idle.worked + at / 10))
    yield
      assertEquals(idleWait, CpuCredit.HandoffCost * 16)
      assertEquals(busyWait, CpuCredit.MaxWait)

  test("credit whose times cannot be read counts as not spent, and saving it ends"):
    val credit = CpuCredit(None, IO.raiseError(RuntimeException("no /proc")))
    for
      wasSpent <- credit.mark.flatMap(credit.wasSpentSince)
      _ <- credit.save
    yield assert(!wasSpent)

  private def timeToSave(timesAt: FiniteDuration => CpuTimes): IO[FiniteDuration] =
    TestControl.executeEmbed(
      CpuCredit(None, IO.monotonic.map(timesAt)).save.timed.map((waited, _) => waited)
    )
