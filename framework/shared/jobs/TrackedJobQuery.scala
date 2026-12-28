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
    rows: Map[Ref, EntityInstance],
    criteria: Set[TrackedJobKey.Criterion]
):
  private lazy val found: List[TrackedJob] =
    matching(TrackedJobKey.narrowest(criteria).fold(rows.valuesIterator)(rowsFoundBy))

  private def rowsFoundBy(key: TrackedJobKey): Iterator[EntityInstance] =
    EntityRows.foundBy(rows, TrackedJobKey.lookup, key).iterator.map(_._2)

  private def matching(candidates: Iterator[EntityInstance]): List[TrackedJob] =
    TrackedJobQuery
      .decoded(candidates)
      .filter(job => criteria.subsetOf(TrackedJobKey.criteriaOf(job)))

  private def having(criterion: TrackedJobKey.Criterion): TrackedJobQuery =
    new TrackedJobQuery(rows, criteria + criterion)

  def ofType(jobType: String): TrackedJobQuery = having(TrackedJobKey.OfType(jobType))

  def forGroup(groupKey: String): TrackedJobQuery = having(TrackedJobKey.InGroup(groupKey))

  def forEntity(ref: Ref): TrackedJobQuery = having(TrackedJobKey.About(ref))

  @scala.annotation.targetName("forEntityRefTo")
  def forEntity[X](ref: RefTo[X]): TrackedJobQuery = forEntity(ref.toRef)

  /** Every matching job, oldest first. Without a narrowing call it reads the whole job history. */
  def all: List[TrackedJob] = found

  def latest: Option[TrackedJob] = found.maxByOption(_.updatedAt)

  def pending: List[TrackedJob] =
    matching(rowsFoundBy(TrackedJobKey.narrowestPending(criteria)))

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
  // Looks the entity up now, so that a tracked read counts when it starts.
  def over(db: RawDb): TrackedJobQuery = new TrackedJobQuery(TrackedJobKey.rowsOf(db), Set.empty)

  private[jobs] def decoded(rows: Iterator[EntityInstance]): List[TrackedJob] =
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

extension (db: RawDb)
  def trackedJobs: TrackedJobQuery = TrackedJobQuery.over(db)

  def temporalJobsFor(refs: Set[Ref]): List[TrackedJob] =
    val rows = TrackedJobKey.rowsOf(db)
    val found = refs.toList.flatMap(ref =>
      EntityRows.foundBy(rows, TrackedJobKey.lookup, TrackedJobKey.TimerOf(ref))
    )
    TrackedJobQuery.decoded(found.distinctBy(_._1).iterator.map(_._2))

extension [S](db: TypedDb[S]) def trackedJobs: TrackedJobQuery = db.rawDb.trackedJobs
