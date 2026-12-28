package marcel.jobs

import marcel.core.{BuiltInJobTypes, EntityInstance, RawDb, Ref}
import marcel.entity.MarcelEntity
import marcel.read.{EntityRows, RowLookup}

import io.circe.DecodingFailure

private[marcel] enum TrackedJobKey:
  case OfType(jobType: String)
  case InGroup(groupKey: String)
  case About(ref: Ref)

  /** Of the temporal rules of the row `ref`. */
  case TimerOf(ref: Ref)

  /** Not terminal. */
  case Pending

  case PendingAnd(key: TrackedJobKey.Criterion)

private[marcel] object TrackedJobKey:
  /** What a query asks of a job, whether it is pending or not. */
  type Criterion = OfType | InGroup | About

  private val entity = MarcelEntity.of[TrackedJob].name

  val lookup: RowLookup[TrackedJobKey] =
    RowLookup[TrackedJob, TrackedJobKey](keysOf)(partsOf)

  private def partsOf(key: TrackedJobKey): List[String] = key match
    case OfType(jobType) => List("type", jobType)
    case InGroup(groupKey) => List("group", groupKey)
    case About(ref) => List("about", ref.value)
    case TimerOf(ref) => List("timer", ref.value)
    case Pending => List("pending")
    case PendingAnd(key) => "pending" :: partsOf(key)

  def criteriaOf(job: TrackedJob): Set[Criterion] =
    Set[Criterion](OfType(job.jobType), InGroup(job.groupKey)) ++ job.context.map[Criterion](
      About(_)
    )

  def keysOf(job: TrackedJob): Set[TrackedJobKey] =
    val criteria = criteriaOf(job)
    val timerKeys =
      if job.jobType == BuiltInJobTypes.TemporalRuleExecution then job.context.map(TimerOf(_))
      else Nil
    // Combined keys go once the job ends, so a pending search reads no history.
    val pendingKeys = if job.status.isTerminal then Nil else criteria.map(PendingAnd(_)) + Pending
    criteria ++ timerKeys ++ pendingKeys

  /** The one of `criteria` that the fewest jobs are likely to have. */
  def narrowest(criteria: Set[Criterion]): Option[Criterion] =
    criteria.minByOption {
      case About(_) => 0
      case InGroup(_) => 1
      case OfType(_) => 2
    }

  def narrowestPending(criteria: Set[Criterion]): TrackedJobKey =
    narrowest(criteria).fold(Pending)(PendingAnd(_))

  def rowsOf(db: RawDb): Map[Ref, EntityInstance] = db.getOrElse(entity, Map.empty)

  /** The jobs under one of `keys`, and those that do not decode. */
  def jobsIn(
      db: RawDb,
      keys: TrackedJobKey*
  ): List[(Ref, Either[DecodingFailure, TrackedJob])] =
    val rows = rowsOf(db)
    keys.toList
      .flatMap(EntityRows.foundBy(rows, lookup, _))
      .distinctBy(_._1)
      .map((ref, row) => ref -> TrackedJobCodec.decodeFromMap(row))
