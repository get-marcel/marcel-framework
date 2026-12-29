package marcel.runtime.store

import marcel.runtime.db.EntityTables

import scala.concurrent.duration.*

/** When a writer copies its database file to S3. The first look comes `firstCheck` after promotion,
  * and the next ones `checkEvery` after the last ended. An app with fewer than `minEvents` events
  * has no copy. The file is written, and then sent, at no more than `bytesPerSecond`, so that the
  * writes of a small machine keep most of its disk and CPU.
  */
final case class DatabaseCopySchedule(
    minEvents: Long = 5_000L,
    firstCheck: FiniteDuration = 1.minute,
    checkEvery: FiniteDuration = 10.minutes,
    bytesPerSecond: Long = 4L * 1024 * 1024
):
  /** Whether a log of `eventCount` events, with tables of the code `stamp`, is worth a copy in the
    * place of `latest`, a copy of the same log. Without a stamp, nothing says that other code
    * computed the tables of `latest`.
    */
  private[marcel] def isDue(
      eventCount: Long,
      stamp: Option[EntityTables.Stamp],
      latest: Option[DatabaseCopy]
  ): Boolean =
    eventCount >= minEvents && latest.forall(copy =>
      (stamp.isDefined && copy.stamp != stamp) || isFarBehind(copy.anchor.seq, eventCount)
    )

  /** Whether the events from `seq` to `laterSeq` cost a boot more than a newer file: they reach
    * `minEvents` and a 20th of what comes before them.
    */
  def isFarBehind(seq: Long, laterSeq: Long): Boolean =
    laterSeq - seq >= math.max(minEvents, seq / DatabaseCopySchedule.HeldPerNewEvent)

object DatabaseCopySchedule:
  private val HeldPerNewEvent = 20L

  val Default: DatabaseCopySchedule = DatabaseCopySchedule()
