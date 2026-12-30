package marcel.runtime

import cats.effect.IO
import cats.syntax.all.*

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import scala.util.Try

/** What the CPUs of a Linux machine did since it started, all of them added up. `withheld` is the
  * time in which work was ready and the host did not run it.
  */
private[marcel] final case class CpuTimes(
    worked: FiniteDuration,
    withheld: FiniteDuration,
    cpus: Int
)

private[marcel] object CpuTimes:
  // The kernel counts in this unit on every architecture it supports.
  private val Tick = 10.millis

  /** `None` when `stat` is not the text of a `/proc/stat`. */
  def parse(stat: String): Option[CpuTimes] =
    val lines = stat.linesIterator.map(_.split(' ').filter(_.nonEmpty).toList).toList
    val cpus = lines.count(_.headOption.exists(_.matches("cpu\\d+")))
    lines
      .collectFirst { case "cpu" :: counts => counts }
      .flatMap(_.traverse(count => Try(count.toLong).toOption))
      .collect {
        case user :: nice :: system :: _ :: _ :: irq :: softIrq :: steal :: _ if cpus > 0 =>
          CpuTimes(Tick * (user + nice + system + irq + softIrq), Tick * steal, cpus)
      }

  val read: IO[CpuTimes] =
    IO.blocking(Files.readString(Path.of("/proc/stat"), UTF_8))
      .flatMap(stat => parse(stat).liftTo[IO](IllegalStateException("/proc/stat has no CPU times")))

/** The CPU time that a shared Fly machine may use above its share. Once it is spent, the machine
  * runs at a sixteenth of its speed: https://docs.fly.io/machines/cpu-performance
  */
private[marcel] final class CpuCredit(appName: Option[String], times: IO[CpuTimes] = CpuTimes.read):
  import CpuCredit.*

  /** To pass to `wasSpentSince`, once the work that may spend the credit is done. */
  def mark: IO[Mark] = times.attempt

  /** False when the times cannot be read, which is logged. */
  def wasSpentSince(mark: Mark): IO[Boolean] =
    times.attempt
      .map((mark, _).mapN(isSpent))
      .flatMap(_.fold(error => logUnknown(error).as(false), IO.pure))

  /** Needs a machine without credit. Ends when the machine, almost idle meanwhile, has saved enough
    * to take an app over, or after `MaxWait`.
    */
  def save: IO[Unit] =
    val saving =
      line("standby: the preparation spent the CPU credit; saving some for the handoff") *>
        (times, IO.monotonic).tupled.flatMap(waitUntilSaved)
    saving.handleErrorWith(logUnknown)

  private def waitUntilSaved(from: CpuTimes, startedAt: FiniteDuration): IO[Unit] =
    (IO.sleep(LookEvery) *> (times, IO.monotonic).tupled).flatMap { (now, at) =>
      val waited = at - startedAt
      val credit = saved(from, now, waited)
      if credit >= HandoffCost || waited >= MaxWait then
        line(s"standby: saved ${credit.toMillis}ms of CPU in ${waited.toMillis}ms")
      else waitUntilSaved(from, startedAt)
    }

  private def logUnknown(error: Throwable): IO[Unit] =
    line(s"standby: the CPU credit is unknown: $error")

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)

private[marcel] object CpuCredit:
  type Mark = Either[Throwable, CpuTimes]

  private val LookEvery = 2.seconds

  /** What a machine of one CPU used from the free lease to its first answer. */
  val HandoffCost: FiniteDuration = 6.seconds

  /** Screens and writes stay on the previous machine meanwhile. */
  val MaxWait: FiniteDuration = 4.minutes

  // A busy host also withholds a little from a machine that has credit.
  private val WithheldWhenSpent = 5.seconds

  private val SharesPerCpu = 16

  def isSpent(start: CpuTimes, end: CpuTimes): Boolean =
    end.withheld - start.withheld >= WithheldWhenSpent

  /** The credit after `elapsed`, for a machine that had none at `from`. */
  def saved(from: CpuTimes, now: CpuTimes, elapsed: FiniteDuration): FiniteDuration =
    elapsed * now.cpus.toLong / SharesPerCpu - (now.worked - from.worked)
