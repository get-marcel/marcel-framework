package marcel.jobs

import marcel.core.{BuiltInJobTypes, EntityInstance, EntityName, RawDb, Ref}
import marcel.read.{EntityRows, RowLookup}

import io.circe.DecodingFailure

private[marcel] enum TrackedJobKey:
  case OfType(jobType: String)

  /** Not terminal. */
  case Pending
  case InGroup(groupKey: String)
  case About(ref: Ref)

  /** Of the temporal rules of the row `ref`. */
  case TimerOf(ref: Ref)

private[marcel] object TrackedJobKey:
  private val entity = EntityName("trackedJob")

  val lookup: RowLookup[TrackedJobKey] =
    RowLookup(entity, TrackedJobCodec.decodeFromMap(_).toOption.map(keysOf)) {
      case OfType(jobType) => List("type", jobType)
      case Pending => List("pending")
      case InGroup(groupKey) => List("group", groupKey)
      case About(ref) => List("about", ref.value)
      case TimerOf(ref) => List("timer", ref.value)
    }

  def keysOf(job: TrackedJob): Set[TrackedJobKey] =
    val isTimer = job.jobType == BuiltInJobTypes.TemporalRuleExecution
    Set(OfType(job.jobType), InGroup(job.groupKey)) ++
      Option.when(!job.status.isTerminal)(Pending) ++
      job.context.map(About(_)) ++
      (if isTimer then job.context.map(TimerOf(_)) else Nil)

  /** The key to search by for the jobs that have all of `keys`. */
  def narrowest(keys: Set[TrackedJobKey]): Option[TrackedJobKey] =
    // Only pending jobs stay few as the history grows.
    keys.minByOption {
      case Pending => 0
      case TimerOf(_) => 1
      case About(_) => 2
      case InGroup(_) => 3
      case OfType(_) => 4
    }

  def rowsOf(db: RawDb): Map[Ref, EntityInstance] = db.getOrElse(entity, Map.empty)

  /** The jobs that are not terminal, and those that do not decode. */
  def pendingIn(db: RawDb): List[(Ref, Either[DecodingFailure, TrackedJob])] =
    EntityRows
      .foundBy(rowsOf(db), lookup, Pending)
      .map((ref, row) => ref -> TrackedJobCodec.decodeFromMap(row))
