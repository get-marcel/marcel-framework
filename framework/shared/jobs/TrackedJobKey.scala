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

  /** Not terminal, and found by `key`. */
  case PendingAnd(key: TrackedJobKey.Trait)

private[marcel] object TrackedJobKey:
  /** What a query asks of a job, whether it is pending or not. */
  type Trait = OfType | InGroup | About

  private val entity = MarcelEntity.of[TrackedJob].name

  val lookup: RowLookup[TrackedJobKey] =
    RowLookup(entity, TrackedJobCodec.decodeFromMap(_).toOption.map(keysOf))(partsOf)

  private def partsOf(key: TrackedJobKey): List[String] = key match
    case OfType(jobType) => List("type", jobType)
    case InGroup(groupKey) => List("group", groupKey)
    case About(ref) => List("about", ref.value)
    case TimerOf(ref) => List("timer", ref.value)
    case Pending => List("pending")
    case PendingAnd(key) => "pending" :: partsOf(key)

  def traitsOf(job: TrackedJob): Set[Trait] =
    Set[Trait](OfType(job.jobType), InGroup(job.groupKey)) ++ job.context.map[Trait](About(_))

  def keysOf(job: TrackedJob): Set[TrackedJobKey] =
    val traits = traitsOf(job)
    val timerKeys =
      if job.jobType == BuiltInJobTypes.TemporalRuleExecution then job.context.map(TimerOf(_))
      else Nil
    // Combined keys go once the job ends, so a pending search reads no history.
    val pendingKeys = if job.status.isTerminal then Nil else traits.map(PendingAnd(_)) + Pending
    traits ++ timerKeys ++ pendingKeys

  /** The one of `traits` that the fewest jobs are likely to have. */
  def narrowest(traits: Set[Trait]): Option[Trait] =
    traits.minByOption {
      case About(_) => 0
      case InGroup(_) => 1
      case OfType(_) => 2
    }

  /** The key to search by for the pending jobs that have all of `traits`. */
  def narrowestPending(traits: Set[Trait]): TrackedJobKey =
    narrowest(traits).fold(Pending)(PendingAnd(_))

  def rowsOf(db: RawDb): Map[Ref, EntityInstance] = db.getOrElse(entity, Map.empty)

  /** The jobs that are not terminal, and those that do not decode. */
  def pendingIn(db: RawDb): List[(Ref, Either[DecodingFailure, TrackedJob])] =
    EntityRows
      .foundBy(rowsOf(db), lookup, Pending)
      .map((ref, row) => ref -> TrackedJobCodec.decodeFromMap(row))
