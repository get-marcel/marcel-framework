package marcel.jobs

import marcel.async.*
import marcel.core.*

import java.time.{DayOfWeek, Instant, LocalDateTime, LocalTime}
import scala.concurrent.duration.{DurationInt, FiniteDuration}

final case class AppCron(
    key: String,
    schedule: AppCronSchedule,
    drafts: List[EventDraft],
    priority: Int = 0,
    remainingRuns: Option[Int] = None,
    systemWriteScope: AsyncWriteScope = AsyncWriteScope.none
):
  require(key.nonEmpty, "AppCron key must be non-empty")
  require(drafts.nonEmpty, "AppCron must emit at least one EventDraft")
  require(remainingRuns.forall(_ > 0), "AppCron remainingRuns must be positive when provided")
  // Floor guards the raw-schedule path too (AppCron(key, Every(ms), ...)) — the
  // AppCron.every factory has its own require, but nothing forces callers through it.
  schedule match
    case AppCronSchedule.Every(everyMs) =>
      require(
        everyMs >= 60000L,
        "cron interval must be >= 1 minute — if you are polling for a known instant, schedule it once with EventDraft.emitAt instead (see the scheduling skill)"
      )
    case _ => ()

  private[marcel] def toDraft(now: Instant): EventDraft =
    EventDraft.CronScheduled(
      drafts = drafts,
      firstRunAt = schedule.nextRunAt(now),
      intervalMs = schedule.intervalMs,
      remainingRuns = remainingRuns,
      groupKey = key,
      priority = priority
    )

enum AppCronSchedule:
  case Every(everyMs: Long)
  case DailyAt(hour: Int, minute: Int)
  case WeeklyOn(day: DayOfWeek, hour: Int, minute: Int)

  def intervalMs: Long =
    this match
      case Every(everyMs) => everyMs
      case DailyAt(_, _) => AppCronSchedule.DayMs
      case WeeklyOn(_, _, _) => AppCronSchedule.WeekMs

  def nextRunAt(now: Instant): Instant =
    this match
      case Every(everyMs) =>
        now.plusMillis(everyMs)
      case DailyAt(hour, minute) =>
        val localNow = LocalDateTime.ofInstant(now, AppTime.zone)
        val candidate = localNow.toLocalDate.atTime(LocalTime.of(hour, minute))
        val next = if candidate.isAfter(localNow) then candidate else candidate.plusDays(1)
        next.toInstant(AppTime.zone)
      case WeeklyOn(day, hour, minute) =>
        val localNow = LocalDateTime.ofInstant(now, AppTime.zone)
        val todayOffset = Math.floorMod(day.getValue - localNow.getDayOfWeek.getValue, 7)
        val candidate =
          localNow.toLocalDate.plusDays(todayOffset).atTime(LocalTime.of(hour, minute))
        val next = if candidate.isAfter(localNow) then candidate else candidate.plusWeeks(1)
        next.toInstant(AppTime.zone)

  /** Whether a run still ahead of `now` is one this schedule would have queued. An interval has no
    * fixed time of day, so only its length can tell.
    */
  private[marcel] def couldHaveQueued(
      runAt: Instant,
      queuedIntervalMs: Long,
      now: Instant
  ): Boolean =
    queuedIntervalMs == intervalMs && (this match
      case Every(_) => true
      case DailyAt(_, _) | WeeklyOn(_, _, _) => runAt == nextRunAt(now))

object AppCronSchedule:
  private val DayMs: Long = 24L * 60L * 60L * 1000L
  private val WeekMs: Long = 7L * DayMs

object AppCron:
  def every(
      interval: FiniteDuration,
      key: String,
      priority: Int = 0,
      remainingRuns: Option[Int] = None,
      systemWriteScope: AsyncWriteScope = AsyncWriteScope.none
  )(drafts: EventDraft*): AppCron =
    require(
      interval >= 1.minute,
      "cron interval must be >= 1 minute — if you are polling for a known instant, schedule it once with EventDraft.emitAt instead (see the scheduling skill)"
    )
    AppCron(
      key = key,
      schedule = AppCronSchedule.Every(interval.toMillis),
      drafts = drafts.toList,
      priority = priority,
      remainingRuns = remainingRuns,
      systemWriteScope = systemWriteScope
    )

  def dailyAt(
      hour: Int,
      minute: Int,
      key: String,
      priority: Int = 0,
      remainingRuns: Option[Int] = None,
      systemWriteScope: AsyncWriteScope = AsyncWriteScope.none
  )(drafts: EventDraft*): AppCron =
    validateTime(hour, minute)
    AppCron(
      key = key,
      schedule = AppCronSchedule.DailyAt(hour, minute),
      drafts = drafts.toList,
      priority = priority,
      remainingRuns = remainingRuns,
      systemWriteScope = systemWriteScope
    )

  def weeklyOn(
      day: DayOfWeek,
      hour: Int,
      minute: Int,
      key: String,
      priority: Int = 0,
      remainingRuns: Option[Int] = None,
      systemWriteScope: AsyncWriteScope = AsyncWriteScope.none
  )(drafts: EventDraft*): AppCron =
    validateTime(hour, minute)
    AppCron(
      key = key,
      schedule = AppCronSchedule.WeeklyOn(day, hour, minute),
      drafts = drafts.toList,
      priority = priority,
      remainingRuns = remainingRuns,
      systemWriteScope = systemWriteScope
    )

  // Schedules are interpreted in `AppTime.zone` (São Paulo, -03:00), not UTC, so
  // "daily at 9" fires at 09:00 local — see AppTime for the zone rationale.
  private def validateTime(hour: Int, minute: Int): Unit =
    require(hour >= 0 && hour <= 23, "hour must be in 0..23")
    require(minute >= 0 && minute <= 59, "minute must be in 0..59")
