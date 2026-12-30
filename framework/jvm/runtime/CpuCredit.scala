package marcel.runtime

import cats.effect.IO
import cats.syntax.all.*

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.concurrent.duration.*

/** What the CPUs of a Linux machine did since it started, all of them added up. `withheld` is the
  * time in which work was ready and the host did not run it.
  */
private[marcel] final case class CpuTimes(
    worked: FiniteDuration,
    withheld: FiniteDuration,
    cpus: Int
)

private[marcel] object CpuTimes:
  // The kernel counts in this unit on x86 and ARM.
  private val Tick = 10.millis

  /** `None` when `stat` is not the text of a `/proc/stat`. */
  def parse(stat: String): Option[CpuTimes] =
    val lines = stat.linesIterator.map(_.split(' ').filter(_.nonEmpty).toList).toList
    val cpus = lines.count(_.headOption.exists(_.matches("cpu\\d+")))
    lines
      .collectFirst { case "cpu" :: counts => counts }
      .flatMap(_.traverse(count => count.toLongOption))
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

  /** Starts to count what the work that follows spends. The returned action, run after that work,
    * saves the CPU time of a handoff if the work spent the credit: it repeats `round`, which must
    * leave the CPU almost idle, until enough is saved or `MaxWait` is over. False at once when a
    * `round` is. Without a readable `/proc/stat` nothing is saved, which is logged.
    */
  def track: IO[IO[Boolean] => IO[Boolean]] =
    times.attempt.map(start =>
      round =>
        times.attempt.flatMap(end =>
          (start, end).mapN((from, to) => Option.when(isSpent(from, to))(to)) match
            case Left(error) => logUnknown(error).as(true)
            case Right(None) => IO.pure(true)
            case Right(Some(spentAt)) =>
              line("standby: the preparation spent the CPU credit; saving some for the handoff") *>
                IO.monotonic.flatMap(saveUntilEnough(round, spentAt, _))
        )
    )

  private def saveUntilEnough(
      round: IO[Boolean],
      from: CpuTimes,
      startedAt: FiniteDuration
  ): IO[Boolean] =
    val look = (times.attempt, IO.monotonic).flatMapN {
      case (Left(error), _) => logUnknown(error).as(true)
      case (Right(now), at) =>
        val waited = at - startedAt
        val credit = saved(from, now, waited)
        if credit >= HandoffCost then
          line(s"standby: saved ${credit.toMillis}ms of CPU in ${waited.toMillis}ms").as(true)
        else if waited >= MaxWait then
          line(
            s"standby: too busy to save CPU for the handoff in ${waited.toMillis}ms; " +
              "writes can wait long or fail during it"
          ).as(true)
        else saveUntilEnough(round, from, startedAt)
    }
    round.ifM(look, IO.pure(false))

  private def logUnknown(error: Throwable): IO[Unit] =
    line(s"standby: the CPU credit is unknown: $error")

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)

private[marcel] object CpuCredit:
  /** The CPU time that lets a machine of one CPU take an app over at full speed. */
  val HandoffCost: FiniteDuration = 6.seconds

  /** The wait limit of `marcel deploy` must cover the longest preparation and this. */
  val MaxWait: FiniteDuration = 4.minutes

  // In a short preparation, a few withheld ticks are a large share.
  private val MinWithheld = 1.second

  // A host withholds about 1% while credit is left, and over 90% without.
  private val WithheldShareWhenSpent = 0.05

  private val SharesPerCpu = 16

  def isSpent(start: CpuTimes, end: CpuTimes): Boolean =
    val withheld = end.withheld - start.withheld
    val wanted = withheld + (end.worked - start.worked)
    withheld >= MinWithheld && withheld / wanted >= WithheldShareWhenSpent

  /** The credit after `elapsed`, for a machine that had none at `from`. */
  def saved(from: CpuTimes, now: CpuTimes, elapsed: FiniteDuration): FiniteDuration =
    elapsed * now.cpus.toLong / SharesPerCpu - (now.worked - from.worked)
