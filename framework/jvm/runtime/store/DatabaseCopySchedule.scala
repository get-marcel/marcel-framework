package marcel.runtime.store

import scala.concurrent.duration.*

/** When a writer copies its database file to S3. The first look comes `firstCheck` after promotion,
  * and the next ones `checkEvery` after the last ended.
  */
final case class DatabaseCopySchedule(
    minEvents: Long = 5_000L,
    firstCheck: FiniteDuration = 1.minute,
    checkEvery: FiniteDuration = 10.minutes
):
  /** Whether the events after the last copy, which the next boot replays, are worth a new one. They
    * are when they reach `minEvents` and a 20th of what the copy holds. A copy that is ahead of the
    * log is of a log that was wiped.
    */
  def isDue(eventCount: Long, copiedSeq: Option[Long]): Boolean =
    val copied = copiedSeq.filter(_ <= eventCount).getOrElse(0L)
    eventCount - copied >= math.max(minEvents, copied / DatabaseCopySchedule.CopiedPerNewEvent)

  /** Whether a log is long enough for its app to have a copy at all. */
  def isLongEnough(eventCount: Long): Boolean = eventCount >= minEvents

object DatabaseCopySchedule:
  private val CopiedPerNewEvent = 20L

  val Default: DatabaseCopySchedule = DatabaseCopySchedule()
