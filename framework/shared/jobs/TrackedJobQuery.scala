package marcel.jobs

import marcel.core.*
import marcel.read.*

import java.time.Instant
import scala.math.Ordering.Implicits.infixOrderingOps

/** Query surface over framework-owned `TrackedJob` rows. This is intentionally untyped at the
  * payload level because built-in jobs and app jobs share one operational table; callers can filter
  * by `jobType`, `groupKey`, `context`, and lifecycle state for admin/debug UI.
  */
final class TrackedJobQuery private (
    rows: Iterable[TrackedJobKey] => List[TrackedJob],
    keys: Set[TrackedJobKey]
):
  private lazy val found: List[TrackedJob] =
    rows(keys).filter(job => keys.subsetOf(TrackedJobKey.keysOf(job)))

  private def under(key: TrackedJobKey): TrackedJobQuery = new TrackedJobQuery(rows, keys + key)

  def ofType(jobType: String): TrackedJobQuery = under(TrackedJobKey.OfType(jobType))

  def forGroup(groupKey: String): TrackedJobQuery = under(TrackedJobKey.InGroup(groupKey))

  def forEntity(ref: Ref): TrackedJobQuery = under(TrackedJobKey.About(ref))

  @scala.annotation.targetName("forEntityRefTo")
  def forEntity[X](ref: RefTo[X]): TrackedJobQuery = forEntity(ref.toRef)

  /** Every matching job, oldest first. Without a narrowing call it reads the whole job history. */
  def all: List[TrackedJob] = found

  def latest: Option[TrackedJob] = found.maxByOption(_.updatedAt)

  def pending: List[TrackedJob] = under(TrackedJobKey.Pending).found

  def due(now: Instant): List[TrackedJob] = pending.filter(isDue(_, now))

  def succeeded: List[TrackedJob] =
    found.filter(_.status.isSucceeded)

  def failed: List[TrackedJob] =
    found.filter(_.status.isFailed)

  def cancelled: List[TrackedJob] =
    found.filter(_.status.isCancelled)

  private def isDue(job: TrackedJob, now: Instant): Boolean = job.status match
    case JobStatus.Queued => job.runAt <= now
    case JobStatus.Attempting(_, leaseUntil) => leaseUntil.forall(_ <= now)
    case JobStatus.Retrying(retryAt) => retryAt <= now
    case _: JobStatus.Succeeded => false
    case _: JobStatus.Failed => false
    case _: JobStatus.Skipped => false
    case _: JobStatus.Cancelled => false

private[marcel] object TrackedJobQuery:
  def over(db: RawDb): TrackedJobQuery =
    // Look the entity up now, so that a tracked read counts when it starts.
    val rows = TrackedJobKey.rowsOf(db)
    new TrackedJobQuery(keys => decoded(narrowest(rows, keys)), Set.empty)

  private def narrowest(
      rows: Map[Ref, EntityInstance],
      keys: Iterable[TrackedJobKey]
  ): Iterator[EntityInstance] =
    keys
      .maxByOption(_.ordinal)
      .fold(rows.valuesIterator)(key =>
        EntityRows.foundBy(rows, TrackedJobKey.lookup, key).iterator.map(_._2)
      )

  private def decoded(rows: Iterator[EntityInstance]): List[TrackedJob] =
    rows
      .flatMap { row =>
        TrackedJobCodec.decodeFromMap(row) match
          case Right(job) => Some(job)
          case Left(err) =>
            QueryDiagnostics.report(
              s"db.trackedJobs: TrackedJob row decode failed: ${err.getMessage}"
            )
            None
      }
      .toList
      .sortBy(job => (job.createdAt, job.id.value))

  def timersOf(db: RawDb, refs: Set[Ref]): List[TrackedJob] =
    val rows = TrackedJobKey.rowsOf(db)
    val found =
      refs.toList.flatMap(ref =>
        EntityRows.foundBy(rows, TrackedJobKey.lookup, TrackedJobKey.TimerOf(ref))
      )
    decoded(found.distinctBy(_._1).iterator.map(_._2))

extension (db: RawDb)
  def trackedJobs: TrackedJobQuery = TrackedJobQuery.over(db)

  /** The jobs of the temporal rules of the rows `refs`. */
  def temporalJobsFor(refs: Set[Ref]): List[TrackedJob] = TrackedJobQuery.timersOf(db, refs)

extension [S](db: TypedDb[S]) def trackedJobs: TrackedJobQuery = db.rawDb.trackedJobs
