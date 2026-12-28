package marcel.test

import java.time.Instant

import cats.effect.IO
import cats.effect.testkit.TestControl
import io.circe.Json
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.jobs.*
import munit.CatsEffectSuite

import scala.concurrent.duration.{Duration, DurationInt, FiniteDuration}

class JobSchedulingSpec extends CatsEffectSuite:

  private def job(status: JobStatus, runAt: Long): TrackedJob =
    TrackedJob(
      id = RefTo[TrackedJob]("j"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      jobType = "T",
      payload = Json.obj(),
      context = Nil,
      runAt = Instant.ofEpochMilli(runAt),
      groupKey = "",
      priority = 0,
      status = status,
      attempts = Nil,
      principalKind = JobPrincipalKind.System,
      principalActorId = None,
      principalSystemScope = AsyncWriteScope.none
    )

  test("nextWakeAt is None when there are no jobs"):
    assertEquals(JobScheduling.nextWakeAt(Nil), None)

  test("nextWakeAt is the minimum Queued runAt"):
    val jobs =
      List(job(JobStatus.Queued, 100L), job(JobStatus.Queued, 50L), job(JobStatus.Queued, 200L))
    assertEquals(JobScheduling.nextWakeAt(jobs), Some(Instant.ofEpochMilli(50L)))

  test("nextWakeAt uses Retrying.retryAt, not the stale runAt"):
    val jobs =
      List(job(JobStatus.Retrying(Instant.ofEpochMilli(30L)), 999L), job(JobStatus.Queued, 100L))
    assertEquals(JobScheduling.nextWakeAt(jobs), Some(Instant.ofEpochMilli(30L)))

  test("nextWakeAt ignores Attempting / Succeeded / Failed / Cancelled jobs"):
    val jobs = List(
      job(JobStatus.Attempting(None, None), 10L),
      job(JobStatus.Succeeded(Instant.ofEpochMilli(20L)), 20L),
      job(JobStatus.Failed("boom", Instant.ofEpochMilli(30L)), 30L),
      job(JobStatus.Cancelled("nope", Instant.ofEpochMilli(40L)), 40L)
    )
    assertEquals(JobScheduling.nextWakeAt(jobs), None)

  test("nextWakeAt returns a past runAt (wake-now hint), not filtered out"):
    val jobs =
      List(job(JobStatus.Succeeded(Instant.ofEpochMilli(5L)), 5L), job(JobStatus.Queued, -100L))
    assertEquals(JobScheduling.nextWakeAt(jobs), Some(Instant.ofEpochMilli(-100L)))

  test("supervisorStatus reports queued/retrying wake and active attempts independently"):
    val jobs = List(
      job(JobStatus.Queued, 100L),
      job(JobStatus.Retrying(Instant.ofEpochMilli(30L)), 999L),
      job(JobStatus.Attempting(None, None), 10L),
      job(JobStatus.Attempting(Some("worker"), Some(Instant.ofEpochMilli(500L))), 20L)
    )
    assertEquals(
      JobScheduling.supervisorStatus(jobs),
      JobScheduling.SupervisorStatus(
        nextWakeAt = Some(Instant.ofEpochMilli(30L)),
        activeAttempts = 2
      )
    )

  test("secondsUntilNextJob counts down to the next job, and is 0 while one is overdue or running"):
    val now = Instant.ofEpochSecond(100L)
    def seconds(jobs: TrackedJob*) = JobScheduling.secondsUntilNextJob(jobs.toList, now)
    assertEquals(seconds(), None)
    assertEquals(seconds(job(JobStatus.Queued, 190_000L)), Some(90L))
    assertEquals(seconds(job(JobStatus.Queued, 40_000L)), Some(0L))
    assertEquals(
      seconds(job(JobStatus.Queued, 190_000L), job(JobStatus.Attempting(None, None), 10L)),
      Some(0L)
    )

  private def heldAnswer(pendingJobs: IO[List[TrackedJob]]): IO[(FiniteDuration, Option[Long])] =
    TestControl.executeEmbed(JobScheduling.holdForNextJob(pendingJobs).timed)

  test("holdForNextJob answers at once with no job, or one due in more than 30 seconds"):
    for
      idle <- heldAnswer(IO.pure(Nil))
      later <- heldAnswer(IO.pure(List(job(JobStatus.Queued, 31_000L))))
    yield
      assertEquals(idle, (Duration.Zero, None))
      assertEquals(later, (Duration.Zero, Some(31L)))

  test("holdForNextJob answers after 20 seconds while a job still runs or is almost due"):
    for
      running <- heldAnswer(IO.pure(List(job(JobStatus.Attempting(None, None), 0L))))
      almostDue <- heldAnswer(IO.pure(List(job(JobStatus.Queued, 30_000L))))
    yield
      assertEquals(running, (20.seconds, Some(0L)))
      assertEquals(almostDue, (20.seconds, Some(10L)))

  test("holdForNextJob answers when the job ends, and counts slow reads as part of the hold"):
    val running = List(job(JobStatus.Attempting(None, None), 0L))
    for
      ended <- heldAnswer(IO.monotonic.map(now => if now < 5.seconds then running else Nil))
      slowReads <- heldAnswer(IO.sleep(9.seconds).as(running))
    yield
      assertEquals(ended, (5.seconds, None))
      assertEquals(slowReads, (29.seconds, Some(0L)))

  test("supervisorStatus is empty when there are no jobs"):
    assertEquals(
      JobScheduling.supervisorStatus(Nil),
      JobScheduling.SupervisorStatus(nextWakeAt = None, activeAttempts = 0)
    )

  test("stopWakeAt includes queued, retry, and leased-attempt recovery deadlines"):
    val jobs = List(
      job(JobStatus.Queued, 100L),
      job(JobStatus.Retrying(Instant.ofEpochMilli(80L)), 999L),
      job(JobStatus.Attempting(Some("worker"), Some(Instant.ofEpochMilli(40L))), 10L)
    )
    assertEquals(JobScheduling.stopWakeAt(jobs), Some(Instant.ofEpochMilli(40L)))

  test("stopWakeAt treats a legacy unleased attempt as immediately due"):
    assertEquals(
      JobScheduling.stopWakeAt(List(job(JobStatus.Attempting(None, None), 10L))),
      Some(Instant.ofEpochMilli(Long.MinValue))
    )

  test("waitBefore is the time left until a future deadline"):
    assertEquals(
      JobScheduling.waitBefore(Instant.ofEpochMilli(1_500L), Instant.ofEpochMilli(1_000L)),
      500.millis
    )

  test("waitBefore is zero for a deadline that is already due, however far back"):
    assertEquals(
      JobScheduling.waitBefore(JobScheduling.ImmediatelyDue, Instant.ofEpochMilli(1_000L)),
      0.millis
    )

  test("waitBefore caps a far deadline at ten seconds"):
    assertEquals(
      JobScheduling.waitBefore(EpochMillis.Latest, Instant.ofEpochMilli(1_000L)),
      10.seconds
    )
