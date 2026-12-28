package marcel.jobs

import java.time.Instant

/** The jobs to cancel and the crons to schedule so that queued runs follow `AppMain.crons`. */
private[marcel] final case class AppCronPlan(toCancel: List[TrackedJob], toSchedule: List[AppCron])

private[marcel] object AppCronPlan:
  final case class ActiveRun(job: TrackedJob, execution: CronExecution)

  /** Replaces a run queued under another schedule, keeping its remaining runs. A run already due is
    * left to fire once: its successor follows the declared schedule.
    */
  def of(crons: List[AppCron], activeRuns: List[ActiveRun], now: Instant): AppCronPlan =
    val runsByKey = activeRuns.groupBy(_.job.groupKey)
    val changes = crons.map { cron =>
      val (outdated, kept) = runsByKey
        .getOrElse(cron.key, Nil)
        .partition(run =>
          run.job.runAt.isAfter(now) &&
            !cron.schedule.couldHaveQueued(run.job.runAt, run.execution.intervalMs, now)
        )
      val replacement = outdated.headOption.fold(cron)(run =>
        cron.copy(remainingRuns =
          cron.remainingRuns.map(declared => run.execution.remainingRuns.getOrElse(declared))
        )
      )
      AppCronPlan(outdated.map(_.job), Option.when(kept.isEmpty)(replacement).toList)
    }
    AppCronPlan(changes.flatMap(_.toCancel), changes.flatMap(_.toSchedule))
