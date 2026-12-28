package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.jobs.*
import munit.FunSuite

import scala.concurrent.duration.DurationInt

class JobSchedulingSpec extends FunSuite:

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
