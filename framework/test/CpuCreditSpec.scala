package marcel.runtime

import cats.effect.{IO, Ref}
import cats.effect.testkit.TestControl
import munit.CatsEffectSuite

import scala.concurrent.duration.*

class CpuCreditSpec extends CatsEffectSuite:
  private val idle = CpuTimes(worked = 10.seconds, withheld = 1.second, cpus = 1)
  private val spent = CpuTimes(worked = 60.seconds, withheld = 55.seconds, cpus = 1)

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

  test("the credit is spent once the host withholds a good part of the wanted CPU time"):
    assert(isSpentAfter(worked = 50.seconds, withheld = 54.seconds))
    assert(isSpentAfter(worked = 50.seconds, withheld = 3.seconds))
    assert(isSpentAfter(worked = 1.second, withheld = 15.seconds))

  test("the little that a busy host withholds leaves the credit unspent, over minutes too"):
    assert(!isSpentAfter(worked = 50.seconds, withheld = 450.millis))
    assert(!isSpentAfter(worked = 8.minutes, withheld = 10.seconds))
    assert(!isSpentAfter(worked = 2.seconds, withheld = 900.millis))
    assert(!isSpentAfter(worked = 0.seconds, withheld = 0.seconds))

  test("a machine saves its share of each CPU, less what it uses"):
    val now = idle.copy(worked = 11.seconds)
    assertEquals(CpuCredit.saved(idle, now, 32.seconds), 1.second)
    assertEquals(
      CpuCredit.saved(idle.copy(cpus = 2), now.copy(cpus = 2), 32.seconds),
      3.seconds
    )

  test("saves the cost of a handoff at a sixteenth of each second, for 4 minutes at most"):
    for
      idleWait <- timeToSave(_ => spent)
      busyWait <- timeToSave(at => spent.copy(worked = spent.worked + at / 10))
    yield
      assertEquals(idleWait, (96.seconds, true))
      assertEquals(busyWait, (4.minutes, true))

  test("stops saving when a round says so"):
    TestControl
      .executeEmbed(
        creditSpentBy(_ => spent)
          .flatMap(save => save(IO.sleep(2.seconds).as(false)))
          .timed
      )
      .assertEquals((2.seconds, false))

  test("credit that is left, or whose times cannot be read, needs no saving"):
    val noRound = IO.raiseError[Boolean](AssertionError("saved"))
    for
      withCredit <- CpuCredit(None, IO.pure(idle)).track.flatMap(_(noRound))
      unreadable <- CpuCredit(None, IO.raiseError(RuntimeException("no /proc"))).track
        .flatMap(_(noRound))
    yield
      assert(withCredit)
      assert(unreadable)

  private def isSpentAfter(worked: FiniteDuration, withheld: FiniteDuration): Boolean =
    CpuCredit.isSpent(
      idle,
      idle.copy(worked = idle.worked + worked, withheld = idle.withheld + withheld)
    )

  private def creditSpentBy(
      timesAt: FiniteDuration => CpuTimes
  ): IO[IO[Boolean] => IO[Boolean]] =
    Ref[IO].of(false).flatMap { isTracked =>
      val times = isTracked
        .getAndSet(true)
        .ifM(IO.monotonic.map(timesAt), IO.pure(idle))
      CpuCredit(None, times).track
    }

  private def timeToSave(
      timesAt: FiniteDuration => CpuTimes
  ): IO[(FiniteDuration, Boolean)] =
    TestControl.executeEmbed(
      creditSpentBy(timesAt).flatMap(save => save(IO.sleep(2.seconds).as(true))).timed
    )
