package marcel.jobs

import java.time.Instant

import marcel.core.*
import marcel.policy.RowKey
import marcel.write.Projection

import scala.annotation.tailrec
import scala.math.Ordering.Implicits.infixOrderingOps
import scala.collection.immutable.TreeSet

/** Rebuildable selection cache for the bounded-lane job worker. The event log/projected
  * `TrackedJob` rows remain authoritative; this value only avoids decoding historical terminal rows
  * on every dispatch.
  */
private[marcel] object JobReadyIndex:

  final case class Metrics(
      bootRowsDecoded: Long,
      deltaRowsDecoded: Long,
      selectionCalls: Long
  )

  private[jobs] final case class ReadyKey(
      negativePriority: Long,
      runAt: Instant,
      updatedAt: Instant,
      id: String
  )

  private object ReadyKey:
    given Ordering[ReadyKey] = Ordering.by(k => (k.negativePriority, k.runAt, k.updatedAt, k.id))

  private[jobs] final case class ScheduledKey(dueAt: Instant, id: String)

  private object ScheduledKey:
    given Ordering[ScheduledKey] = Ordering.by(k => (k.dueAt, k.id))

  private[jobs] final case class Indexed(job: TrackedJob, dueAt: Instant)

  final case class State(
      private val entries: Map[String, Indexed],
      private val ready: TreeSet[ReadyKey],
      private val scheduled: TreeSet[ScheduledKey],
      /** Cursor already represented by the boot/resync snapshot. Stream overlap at or below this
        * point is ignored.
        */
      private val snapshotFloor: String,
      /** False until the ordered stream reaches the snapshot commit, or its first successor. Commit
        * chaining uses exact cursor equality rather than assuming EventId strings are sortable:
        * replay can contain legacy/user-seeded ids alongside UUIDv7 ids.
        */
      private val snapshotCaughtUp: Boolean,
      /** Highest stream commit applied after the snapshot. Topic delivery is ordered; this makes
        * duplicate delivery idempotent and rejects stale notifications by `baseCursor` chaining.
        */
      private val lastStreamCursor: String,
      /** A worker may directly apply its own durable commit before the ordered subscriber reaches
        * it. These per-row fences prevent older stream commits from regressing those rows without
        * skipping unrelated rows. They are removed as soon as the stream reaches their cursor, so
        * terminal history is not retained.
        */
      private val directRowCursors: Map[String, String],
      metrics: Metrics
  ):

    def nextDueAt: Option[Instant] = scheduled.headOption.map(_.dueAt)

    def pendingSize: Int = entries.size

    /** Promote every elapsed deadline, then select in the established priority/runAt order. No row
      * decoding or historical table access occurs here.
      */
    def select(now: Instant, blockedGroups: Set[String] = Set.empty): (State, Option[TrackedJob]) =
      val promoted = promote(now)
      val selected = promoted.ready.iterator
        .flatMap(k => promoted.entries.get(k.id).map(_.job))
        .find(job => !blockedGroups.contains(job.groupKey))
      (
        promoted.copy(metrics =
          promoted.metrics.copy(selectionCalls = promoted.metrics.selectionCalls + 1L)
        ),
        selected
      )

    /** Apply one durable commit. Only ids touched by job lifecycle events are decoded from the
      * commit's after-state. Exact duplicates are ignored; a post-snapshot chain gap fails before
      * any decode so the subscriber recovery loop replaces the disposable index.
      */
    def applyCommit(commit: Commit, handledTypes: Set[String]): Either[String, State] =
      val cursor = commit.cursor.value
      val baseCursor = commit.baseCursor.value
      val reachesSnapshot = cursor == snapshotFloor || baseCursor == snapshotFloor
      val isNext = baseCursor == lastStreamCursor
      if !snapshotCaughtUp && !reachesSnapshot then Right(this)
      else if snapshotCaughtUp && cursor == lastStreamCursor then Right(this)
      else if snapshotCaughtUp && !isNext then
        Left(
          s"job ready-index commit gap: expected base cursor '$lastStreamCursor', " +
            s"got '$baseCursor' -> '$cursor'"
        )
      else if !snapshotCaughtUp && cursor == snapshotFloor then
        Right(
          copy(
            snapshotCaughtUp = true,
            lastStreamCursor = cursor,
            directRowCursors = directRowCursors.filter((_, direct) => direct != cursor)
          )
        )
      else
        val ids = JobReadyIndex.affectedJobIds(commit.events)
        ids.toList.sorted
          .foldLeft[Either[String, State]](Right(this)) { (acc, id) =>
            acc.flatMap { current =>
              current.directRowCursors.get(id) match
                // Ordered delivery means every stream commit for this row is older than (or equal
                // to) its directly-applied fence until the exact fence cursor arrives.
                case Some(_) => Right(current)
                case None =>
                  current.refreshFromRaw(id, commit.after, handledTypes, countDelta = true)
            }
          }
          .map(
            _.copy(
              snapshotCaughtUp = true,
              lastStreamCursor = cursor,
              directRowCursors = directRowCursors.filter((_, direct) => direct != cursor)
            )
          )

    /** Apply this worker's own durable commit without advancing ordered stream progress. An older
      * unrelated commit may still be queued in the subscriber and must remain applicable.
      */
    def applyDirectCommit(commit: Commit, handledTypes: Set[String]): Either[String, State] =
      val cursor = commit.cursor.value
      val streamAlreadyAhead =
        snapshotCaughtUp && commit.baseCursor.value != lastStreamCursor
      if snapshotCaughtUp && cursor == lastStreamCursor then Right(this)
      else if streamAlreadyAhead then Right(this)
      else
        val ids = JobReadyIndex.affectedJobIds(commit.events)
        ids.toList.sorted
          .foldLeft[Either[String, State]](Right(this)) { (acc, id) =>
            acc.flatMap { current =>
              if current.directRowCursors.get(id).contains(cursor) then Right(current)
              else
                current
                  .refreshFromRaw(id, commit.after, handledTypes, countDelta = true)
                  .map(next =>
                    next.copy(directRowCursors = next.directRowCursors.updated(id, cursor))
                  )
            }
          }

    private def refreshFromRaw(
        id: String,
        raw: RawDb,
        handledTypes: Set[String],
        countDelta: Boolean
    ): Either[String, State] =
      val maybeRaw = raw.getOrElse(JobReadyIndex.entityName, Map.empty).get(Ref(id))
      maybeRaw match
        case None => Right(remove(id))
        case Some(data) =>
          TrackedJobCodec
            .decodeFromMap(data)
            .left
            .map(err =>
              s"TrackedJob '$id' failed to decode while updating ready index: ${err.getMessage}"
            )
            .map { job =>
              val counted =
                if countDelta then
                  copy(metrics = metrics.copy(deltaRowsDecoded = metrics.deltaRowsDecoded + 1L))
                else this
              counted.remove(id).insertIfPending(job, handledTypes)
            }

    private[jobs] def insertIfPending(job: TrackedJob, handledTypes: Set[String]): State =
      if !handledTypes.contains(job.jobType) then this
      else
        dueAt(job) match
          case None => this
          case Some(due) =>
            val indexed = Indexed(job, due)
            copy(
              entries = entries.updated(job.id.value, indexed),
              scheduled = scheduled + ScheduledKey(due, job.id.value)
            )

    private def remove(id: String): State =
      entries.get(id) match
        case None => this
        case Some(indexed) =>
          copy(
            entries = entries - id,
            ready = ready - readyKey(indexed.job),
            scheduled = scheduled - ScheduledKey(indexed.dueAt, id)
          )

    @tailrec
    private def promote(now: Instant): State =
      scheduled.headOption match
        case Some(key) if key.dueAt <= now =>
          entries.get(key.id) match
            case Some(indexed) =>
              copy(
                ready = ready + readyKey(indexed.job),
                scheduled = scheduled - key
              ).promote(now)
            case None => copy(scheduled = scheduled - key).promote(now)
        case _ => this

  def fromActiveSnapshot(
      active: Map[RefTo[TrackedJob], TrackedJob],
      cursor: EventId,
      handledTypes: Set[String],
      bootRowsDecoded: Long
  ): State =
    val empty = State(
      entries = Map.empty,
      ready = TreeSet.empty[ReadyKey],
      scheduled = TreeSet.empty[ScheduledKey],
      snapshotFloor = cursor.value,
      snapshotCaughtUp = false,
      lastStreamCursor = cursor.value,
      directRowCursors = Map.empty,
      metrics = Metrics(bootRowsDecoded, deltaRowsDecoded = 0L, selectionCalls = 0L)
    )
    active.values.toList.sortBy(_.id.value).foldLeft(empty)(_.insertIfPending(_, handledTypes))

  /** Runtime-side active-only projection. Called once at boot; terminal history is decoded once
    * here and never retained. Stream recovery reads this bounded map instead of rescanning history.
    */
  def activeFromRaw(raw: RawDb): Either[String, (Map[RefTo[TrackedJob], TrackedJob], Long)] =
    val rows = raw.getOrElse(entityName, Map.empty).values.toList
    rows
      .foldLeft[Either[String, Map[RefTo[TrackedJob], TrackedJob]]](Right(Map.empty)) {
        (acc, data) =>
          for
            out <- acc
            job <- TrackedJobCodec
              .decodeFromMap(data)
              .left
              .map(err =>
                s"TrackedJob failed to decode while building active index: ${err.getMessage}"
              )
          yield if dueAt(job).isDefined then out.updated(job.id, job) else out
      }
      .map(_ -> rows.size.toLong)

  def applyActiveCommit(
      active: Map[RefTo[TrackedJob], TrackedJob],
      commit: Commit
  ): Either[String, Map[RefTo[TrackedJob], TrackedJob]] =
    affectedJobIds(commit.events).toList.sorted
      .foldLeft[Either[String, Map[RefTo[TrackedJob], TrackedJob]]](Right(active)) { (acc, id) =>
        acc.flatMap { out =>
          commit.after.getOrElse(entityName, Map.empty).get(Ref(id)) match
            case None => Right(out - RefTo[TrackedJob](id))
            case Some(data) =>
              TrackedJobCodec
                .decodeFromMap(data)
                .left
                .map(err =>
                  s"TrackedJob '$id' failed to decode for active cache: ${err.getMessage}"
                )
                .map(job =>
                  if dueAt(job).isDefined then out.updated(job.id, job)
                  else out - job.id
                )
        }
      }

  def affectedJobIds(events: List[Event]): Set[String] =
    events
      .flatMap(Projection.changedRows)
      .collect { case RowKey(`entityName`, ref) =>
        ref.value
      }
      .toSet

  def dueAt(job: TrackedJob): Option[Instant] = job.status match
    case JobStatus.Queued => Some(job.runAt)
    case JobStatus.Attempting(_, leaseUntil) =>
      Some(leaseUntil.getOrElse(JobScheduling.ImmediatelyDue))
    case JobStatus.Retrying(retryAt) => Some(retryAt)
    case _: JobStatus.Succeeded => None
    case _: JobStatus.Failed => None
    case _: JobStatus.Skipped => None
    case _: JobStatus.Cancelled => None

  private def readyKey(job: TrackedJob): ReadyKey =
    ReadyKey(-job.priority.toLong, job.runAt, job.updatedAt, job.id.value)

  private val entityName = EntityName("trackedJob")
