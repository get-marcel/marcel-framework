package marcel.jobs

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.resolve
import marcel.read.*

import java.time.{Duration, Instant}

final case class CronExecution(
    drafts: List[EventDraft],
    intervalMs: Long,
    remainingRuns: Option[Int],
    groupKey: String,
    priority: Int
)

object CronExecution:
  val jobType: String = BuiltInJobTypes.CronExecution

  /** The first occurrence of the schedule anchored at `scheduledFor` that is still ahead of
    * `startedAt`. Occurrences missed in between are skipped, and a late start never moves the
    * schedule.
    */
  def nextRunAt(scheduledFor: Instant, intervalMs: Long, startedAt: Instant): Instant =
    val lateness = Duration.between(scheduledFor, startedAt)
    val elapsedIntervals =
      if lateness.isNegative then 0L else lateness.dividedBy(Duration.ofMillis(intervalMs))
    scheduledFor.plus(Duration.ofMillis(intervalMs).multipliedBy(elapsedIntervals + 1L))

  given Encoder[CronExecution] = Encoder.instance { value =>
    import Codecs.given
    Json.obj(
      "drafts" -> value.drafts.asJson,
      "intervalMs" -> value.intervalMs.asJson,
      "remainingRuns" -> value.remainingRuns.asJson,
      "groupKey" -> value.groupKey.asJson,
      "priority" -> value.priority.asJson
    )
  }

  given Decoder[CronExecution] = Decoder.instance { cursor =>
    import Codecs.given
    for
      drafts <- cursor.get[List[EventDraft]]("drafts")
      intervalMs <- cursor.get[Long]("intervalMs")
      remainingRuns <- cursor.get[Option[Int]]("remainingRuns")
      groupKey <- cursor.get[Option[String]]("groupKey").map(_.getOrElse(""))
      priority <- cursor.get[Option[Int]]("priority").map(_.getOrElse(0))
    yield CronExecution(drafts, intervalMs, remainingRuns, groupKey, priority)
  }

final class CronExecutionJobHandler(appCrons: List[AppCron])
    extends SingleStepJobHandler[Any, Any, CronExecution](
      CronExecution.jobType
    ):
  private val declaredSchedules: Map[String, AppCronSchedule] =
    appCrons.map(cron => cron.key -> cron.schedule).toMap

  override private[marcel] def preservesPersistedSystemScope: Boolean = true
  override def retryPolicy: marcel.effects.RetryPolicy = marcel.effects.RetryPolicy.none

  def handle(job: CronExecution, ctx: JobCtx, ports: Any)(using
      db: TypedDb[Any],
      cap: marcel.effects.IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    val nextRemaining = job.remainingRuns.map(_ - 1)
    val shouldScheduleNext = nextRemaining.forall(_ > 0)
    val intervalMs = declaredSchedules.get(job.groupKey).fold(job.intervalMs)(_.intervalMs)
    val nextDrafts =
      if shouldScheduleNext then
        List(
          EventDraft.CronScheduled(
            drafts = job.drafts,
            firstRunAt = nextRunAt(job.groupKey, intervalMs, ctx),
            intervalMs = intervalMs,
            remainingRuns = nextRemaining,
            groupKey = job.groupKey,
            priority = job.priority
          )
        )
      else Nil
    Right(job.drafts ++ nextDrafts)

  // A queued job stores no schedule, so its run time may have drifted.
  private def nextRunAt(groupKey: String, intervalMs: Long, ctx: JobCtx)(using
      db: TypedDb[Any]
  ): Instant =
    declaredSchedules.get(groupKey) match
      case Some(schedule @ (AppCronSchedule.DailyAt(_, _) | AppCronSchedule.WeeklyOn(_, _, _))) =>
        schedule.nextRunAt(ctx.startedAt)
      case Some(AppCronSchedule.Every(_)) | None =>
        CronExecution.nextRunAt(scheduledFor(ctx), intervalMs, ctx.startedAt)

  // An admin retry runs under a new job; its original holds the scheduled time.
  private def scheduledFor(ctx: JobCtx)(using db: TypedDb[Any]): Instant =
    val job = ctx.trackedJobId.resolve.getOrElse(
      throw new IllegalStateException(s"cron job ${ctx.trackedJobId.value} is not in the database")
    )
    job.originalJob.getOrElse(job).runAt
