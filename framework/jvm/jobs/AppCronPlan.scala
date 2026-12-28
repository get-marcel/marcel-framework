package marcel.jobs

import java.time.Instant

private[marcel] final case class AppCronPlan(toCancel: List[TrackedJob], toSchedule: List[AppCron])

private[marcel] object AppCronPlan:
  final case class ActiveRun(job: TrackedJob, execution: CronExecution)

  def of(crons: List[AppCron], activeRuns: List[ActiveRun], now: Instant): AppCronPlan =
    val runsByKey = activeRuns.groupBy(_.job.groupKey)
    val changes = crons.map { cron =>
      val (outdated, kept) =
        runsByKey.getOrElse(cron.key, Nil).partition(isOutdated(_, cron.schedule, now))
      val cronToSchedule = outdated.headOption.fold(cron)(run =>
        cron.copy(remainingRuns = run.execution.remainingRuns)
      )
      AppCronPlan(outdated.map(_.job), Option.when(kept.isEmpty)(cronToSchedule).toList)
    }
    AppCronPlan(changes.flatMap(_.toCancel), changes.flatMap(_.toSchedule))

  // A due run still fires once, and an interval has no fixed time of day.
  private def isOutdated(run: ActiveRun, declared: AppCronSchedule, now: Instant): Boolean =
    run.job.runAt.isAfter(now) &&
      (run.execution.intervalMs != declared.intervalMs || (declared match
        case AppCronSchedule.Every(_) => false
        case AppCronSchedule.DailyAt(_, _) | AppCronSchedule.WeeklyOn(_, _, _) =>
          run.job.runAt != declared.nextRunAt(now)))
