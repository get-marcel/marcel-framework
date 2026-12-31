package marcel.runtime.store

import scala.concurrent.duration.*

/** When a writer merges the small segments of its log in S3 while the app runs: once after
  * promotion, and again each time a look, one every `checkEvery`, finds `everyEvents` new events or
  * that the last pass did not end.
  */
final case class CompactionSchedule(
    everyEvents: Long = S3EventLog.DefaultCompactionMaxEvents,
    checkEvery: FiniteDuration = 1.minute
):
  require(everyEvents > 0, s"everyEvents ($everyEvents) must be > 0")
  require(checkEvery > Duration.Zero, s"checkEvery ($checkEvery) must be > 0")

object CompactionSchedule:
  val Default: CompactionSchedule = CompactionSchedule()
