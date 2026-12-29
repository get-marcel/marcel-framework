package marcel.jobs

import java.time.{Duration as JavaDuration, Instant}

import cats.effect.IO
import cats.syntax.apply.*
import marcel.codec.*

import scala.concurrent.duration.{Duration, DurationInt, FiniteDuration}
import scala.jdk.DurationConverters.*

object JobScheduling:

  private[marcel] val ImmediatelyDue: Instant = EpochMillis.Earliest

  // Capped: a distant deadline overflows FiniteDuration.
  private[marcel] def waitBefore(dueAt: Instant, now: Instant): FiniteDuration =
    val untilDue = JavaDuration.between(now, dueAt)
    if untilDue.isNegative then Duration.Zero
    else if untilDue.compareTo(LongestWait.toJava) > 0 then LongestWait
    else untilDue.toScala

  // Suspending the machine pauses IO.sleep but not the wall clock.
  private val LongestWait: FiniteDuration = 10.seconds

  /** Result of atomically closing worker admission and waiting for process-local lanes. */
  enum DrainForStopResult:
    /** No local lane remains and no wake is imminent. Claims remain fenced until `holdUntil`. */
    case Ready(nextWakeAt: Option[Instant], holdUntil: Instant)

    /** Existing lanes/writes did not finish within the bounded wait. Admission has been reopened.
      */
    case Busy(activeWork: Int)

    /** Work is due inside the supervisor horizon. Admission has been reopened. */
    case Imminent(nextWakeAt: Instant)

    /** Reload quiesce permanently owns admission; automatic stop must fail closed. */
    case Quiesced

  /** Independent facts the external supervisor needs before automatically stopping an app.
    * `activeAttempts` must remain separate from `nextWakeAt`: an in-flight handler has no honest
    * future wake timestamp; reporting it separately lets the supervisor veto a stop.
    */
  final case class SupervisorStatus(nextWakeAt: Option[Instant], activeAttempts: Int)

  /** The earliest moment the app must be awake to run a pending scheduled job (a cron occurrence or
    * a delayed one-shot): the minimum over every `Queued` job's `runAt` and every `Retrying` job's
    * `retryAt`. `None` means there is no pending scheduled work. A past value means "wake now".
    * `Attempting` jobs are excluded: the next boot recovers an interrupted attempt.
    */
  def nextWakeAt(jobs: List[TrackedJob]): Option[Instant] =
    jobs.flatMap { job =>
      job.status match
        case JobStatus.Queued => Some(job.runAt)
        case JobStatus.Retrying(retryAt) => Some(retryAt)
        case _: JobStatus.Attempting => None
        case _: JobStatus.Succeeded => None
        case _: JobStatus.Failed => None
        case _: JobStatus.Skipped => None
        case _: JobStatus.Cancelled => None
    }.minOption

  /** Work status exposed to the app supervisor. This is a projection-only read and deliberately
    * does not alter the worker's existing crash-recovery semantics for `Attempting` jobs.
    */
  def supervisorStatus(jobs: List[TrackedJob]): SupervisorStatus =
    SupervisorStatus(
      nextWakeAt = nextWakeAt(jobs),
      activeAttempts = jobs.count(_.status.isAttempting)
    )

  /** Whole seconds until the next job is due, 0 while one is running or overdue. `None` means there
    * is no pending or running job.
    */
  def secondsUntilNextJob(jobs: List[TrackedJob], now: Instant): Option[Long] =
    val status = supervisorStatus(jobs)
    if status.activeAttempts > 0 then Some(0L)
    else status.nextWakeAt.map(wakeAt => JavaDuration.between(now, wakeAt).toSeconds.max(0L))

  private val AlmostDue: FiniteDuration = 30.seconds

  // Below the kill_timeout of infra/app-image/fly.toml, so a stop outlasts it.
  private val LongestHold: FiniteDuration = 20.seconds

  /** [[secondsUntilNextJob]], answered at once unless a job is running or due within 30 seconds.
    * Then the answer waits for that to end, for at most 20 seconds, because hosts such as Fly count
    * only an open request as work.
    */
  def holdForNextJob(pendingJobs: IO[List[TrackedJob]]): IO[Option[Long]] =
    def answerBy(deadline: FiniteDuration): IO[Option[Long]] =
      (pendingJobs, IO.realTimeInstant, IO.monotonic).flatMapN { (jobs, now, monotonicNow) =>
        val seconds = secondsUntilNextJob(jobs, now)
        if seconds.exists(_ <= AlmostDue.toSeconds) && monotonicNow < deadline then
          IO.sleep(1.second) *> answerBy(deadline)
        else IO.pure(seconds)
      }
    IO.monotonic.flatMap(startedAt => answerBy(startedAt + LongestHold))

  /** Earliest durable deadline that must wake a stopped process. Unlike the legacy next-wake read,
    * this is computed only after local lanes have drained and therefore includes recovery of a
    * leased attempt. A legacy attempt without an expiry is immediately due, keeping the app warm.
    */
  def stopWakeAt(jobs: List[TrackedJob]): Option[Instant] =
    jobs.flatMap { job =>
      job.status match
        case JobStatus.Queued => Some(job.runAt)
        case JobStatus.Retrying(retryAt) => Some(retryAt)
        case JobStatus.Attempting(_, Some(leaseUntil)) => Some(leaseUntil)
        case JobStatus.Attempting(_, None) => Some(ImmediatelyDue)
        case _: JobStatus.Succeeded => None
        case _: JobStatus.Failed => None
        case _: JobStatus.Skipped => None
        case _: JobStatus.Cancelled => None
    }.minOption
