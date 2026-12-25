package marcel.jobs

import marcel.core.*
import marcel.read.*

import java.time.Instant
import scala.math.Ordering.Implicits.infixOrderingOps

import io.circe.{Decoder, Json}

/** Query surface over framework-owned `TrackedJob` rows. This is intentionally untyped at the
  * payload level because built-in jobs and app jobs share one operational table; callers can filter
  * by `jobType`, `groupKey`, `context`, and lifecycle state for admin/debug UI.
  */
final class TrackedJobQuery private[marcel] (rows: List[TrackedJob]):

  def ofType(jobType: String): TrackedJobQuery =
    new TrackedJobQuery(rows.filter(_.jobType == jobType))

  def forGroup(groupKey: String): TrackedJobQuery =
    new TrackedJobQuery(rows.filter(_.groupKey == groupKey))

  def forEntity(ref: Ref): TrackedJobQuery =
    new TrackedJobQuery(rows.filter(_.context.contains(ref)))

  @scala.annotation.targetName("forEntityRefTo")
  def forEntity[X](ref: RefTo[X]): TrackedJobQuery = forEntity(ref.toRef)

  def all: List[TrackedJob] = rows

  def latest: Option[TrackedJob] =
    if rows.isEmpty then None else Some(rows.maxBy(_.updatedAt))

  def pending: List[TrackedJob] =
    rows.filterNot(_.status.isTerminal)

  def due(now: Instant): List[TrackedJob] =
    rows.filter(isDue(_, now))

  def succeeded: List[TrackedJob] =
    rows.filter(_.status.isSucceeded)

  def failed: List[TrackedJob] =
    rows.filter(_.status.isFailed)

  def cancelled: List[TrackedJob] =
    rows.filter(_.status.isCancelled)

  private def isDue(job: TrackedJob, now: Instant): Boolean = job.status match
    case JobStatus.Queued => job.runAt <= now
    case JobStatus.Attempting(_, leaseUntil) => leaseUntil.forall(_ <= now)
    case JobStatus.Retrying(retryAt) => retryAt <= now
    case _: JobStatus.Succeeded => false
    case _: JobStatus.Failed => false
    case _: JobStatus.Skipped => false
    case _: JobStatus.Cancelled => false

private case class TemporalJobIndex(jobType: String, context: List[Ref]) derives Decoder

private object TemporalJobIndex:
  def decode(instance: EntityInstance): Either[QueryDecodeFailure, TemporalJobIndex] =
    decodeInstance[TemporalJobIndex](
      Map(
        "jobType" -> instance.getOrElse("jobType", Json.Null),
        "context" -> instance.getOrElse("context", Json.Null)
      )
    )

extension (db: RawDb)

  /** Decodes only the small temporal-job index because this runs under the writer lock. */
  def temporalJobsFor(refs: Set[Ref]): List[TrackedJob] =
    db.getOrElse(EntityName("trackedJob"), Map.empty)
      .values
      .toList
      .flatMap { inst =>
        TemporalJobIndex.decode(inst) match
          case Right(index)
              if index.jobType == BuiltInJobTypes.TemporalRuleExecution &&
                index.context.exists(refs.contains) =>
            Some(inst)
          case Right(_) => None
          case Left(failure) =>
            QueryDiagnostics.report(
              s"db.temporalJobsFor: job index decode failed: ${failure.toString}"
            )
            None
      }
      .flatMap { inst =>
        TrackedJobCodec.decodeFromMap(inst) match
          case Right(job) => Some(job)
          case Left(err) =>
            QueryDiagnostics.report(
              s"db.temporalJobsFor: TrackedJob row decode failed: ${err.getMessage}"
            )
            None
      }

  def trackedJobs: TrackedJobQuery =
    val entityName = EntityName("trackedJob")
    val rows = db
      .getOrElse(entityName, Map.empty)
      .values
      .toList
      .flatMap { inst =>
        TrackedJobCodec.decodeFromMap(inst) match
          case Right(job) => Some(job)
          case Left(err) =>
            QueryDiagnostics.report(
              s"db.trackedJobs: TrackedJob row decode failed: ${err.getMessage}"
            )
            None
      }
      .sortBy(_.createdAt)
    new TrackedJobQuery(rows)

extension [S](db: TypedDb[S])
  def trackedJobs: TrackedJobQuery =
    db.rawDb.trackedJobs
