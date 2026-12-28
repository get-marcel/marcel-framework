package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.jobs.*
import munit.FunSuite

import scala.concurrent.duration.*

class AppCronPlanSpec extends FunSuite:
  private val now = Instant.parse("2026-05-18T10:00:00Z")
  private val nineLocal = Instant.parse("2026-05-18T12:00:00Z")
  private val draft = EventDraft.AppEventProduced("Tick", Json.obj(), Nil)
  private val dailyAtNine = AppCron.dailyAt(9, 0, key = "report")(draft)

  private def run(
      runAt: Instant,
      interval: FiniteDuration = 1.day,
      remainingRuns: Option[Int] = None
  ): AppCronPlan.ActiveRun =
    val execution = CronExecution(List(draft), interval.toMillis, remainingRuns, "report", 0)
    AppCronPlan.ActiveRun(
      TrackedJob(
        id = RefTo[TrackedJob]("job"),
        createdAt = now,
        updatedAt = now,
        jobType = BuiltInJobTypes.CronExecution,
        payload = execution.asJson,
        context = Nil,
        runAt = runAt,
        groupKey = "report",
        priority = 0,
        status = JobStatus.Queued,
        attempts = Nil,
        principalKind = JobPrincipalKind.System,
        principalActorId = None,
        principalSystemScope = AsyncWriteScope.none
      ),
      execution
    )

  test("a cron without an active run is scheduled"):
    assertEquals(AppCronPlan.of(List(dailyAtNine), Nil, now), AppCronPlan(Nil, List(dailyAtNine)))

  test("a run queued at the declared time is kept"):
    assertEquals(
      AppCronPlan.of(List(dailyAtNine), List(run(nineLocal)), now),
      AppCronPlan(Nil, Nil)
    )

  test("a run queued at another time is replaced and keeps its remaining runs"):
    val queued = run(nineLocal.plusSeconds(3600), remainingRuns = Some(2))
    val limited = dailyAtNine.copy(remainingRuns = Some(5))
    assertEquals(
      AppCronPlan.of(List(limited), List(queued), now),
      AppCronPlan(List(queued.job), List(limited.copy(remainingRuns = Some(2))))
    )

  test("a replaced run follows a limit that was added or removed with the new schedule"):
    val later = nineLocal.plusSeconds(3600)
    val limited = dailyAtNine.copy(remainingRuns = Some(5))
    assertEquals(
      AppCronPlan.of(List(limited), List(run(later)), now).toSchedule,
      List(limited)
    )
    assertEquals(
      AppCronPlan.of(List(dailyAtNine), List(run(later, remainingRuns = Some(2))), now).toSchedule,
      List(dailyAtNine)
    )

  test("a run already due is kept so that it still fires"):
    assertEquals(
      AppCronPlan.of(List(dailyAtNine), List(run(now)), now),
      AppCronPlan(Nil, Nil)
    )

  test("an outdated run beside a kept one is only cancelled"):
    val outdated = run(nineLocal.plusSeconds(3600))
    assertEquals(
      AppCronPlan.of(List(dailyAtNine), List(run(now), outdated), now),
      AppCronPlan(List(outdated.job), Nil)
    )

  test("an interval cron is replaced only when its interval changes"):
    val hourly = AppCron.every(1.hour, key = "report")(draft)
    val sameInterval = run(now.plusSeconds(60), interval = 1.hour)
    val otherInterval = run(now.plusSeconds(60), interval = 2.hours)
    assertEquals(AppCronPlan.of(List(hourly), List(sameInterval), now), AppCronPlan(Nil, Nil))
    assertEquals(
      AppCronPlan.of(List(hourly), List(otherInterval), now),
      AppCronPlan(List(otherInterval.job), List(hourly))
    )

  test("a run whose key is not declared is left alone"):
    assertEquals(AppCronPlan.of(Nil, List(run(nineLocal)), now), AppCronPlan(Nil, Nil))
