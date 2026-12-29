package marcel.read

import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.jobs.*
import marcel.policy.*
import marcel.rules.*
import marcel.write.*

import java.time.Instant

import cats.data.NonEmptyList
import cats.syntax.all.*
import scala.util.control.NonFatal

/** One committed transaction's effect on one record. `event` is the record's last event in that
  * transaction; `at` is the transaction's commit time; `transitions` are the workflow transitions
  * the transaction recorded on the record, in log order.
  */
final case class HistoryEntry[E](
    event: EventId,
    txn: TxnId,
    at: Instant,
    origin: ChangeOrigin,
    change: EntityChange[E],
    transitions: List[RecordedTransition[E]]
)

object HistoryEntry:
  extension [E](history: List[HistoryEntry[E]])
    /** Every committed state of the record, oldest first. */
    def versions: List[E] = history.flatMap(_.change match
      case EntityChange.Created(after) => Some(after)
      case EntityChange.Updated(_, after) => Some(after)
      case EntityChange.Deleted(_) => None)

/** A record's whole state around one transaction, decoded with the entity's current definition, so
  * migrations and defaults are already applied to `before` and `after`.
  */
enum EntityChange[E]:
  case Created(after: E)
  case Updated(before: E, after: E)
  case Deleted(before: E)

  /** The field's values around an `Updated` that changed it; `None` for every other change.
    *
    * {{{
    * entry.change.changed(_.assigneeId) // Some(FieldChange(None, Some(alice)))
    * }}}
    */
  def changed[A](field: E => A): Option[FieldChange[A]] = this match
    case Updated(before, after) =>
      val (beforeValue, afterValue) = (field(before), field(after))
      Option.when(beforeValue != afterValue)(FieldChange(beforeValue, afterValue))
    case Created(_) | Deleted(_) => None

final case class FieldChange[A](before: A, after: A)

/** A workflow transition the log recorded. `Undeclared` keeps a name the entity no longer declares,
  * such as a transition renamed after it was written.
  */
enum RecordedTransition[E]:
  case Declared(transition: WorkflowTransition[E, ?])
  case Undeclared(name: String)

object RecordedTransition:

  private[marcel] def named[E](entityDef: EntityDef[E], name: String): RecordedTransition[E] =
    entityDef.transitionsTyped
      .flatMap(_.named(name))
      .fold(RecordedTransition.Undeclared[E](name))(RecordedTransition.Declared(_))

/** Who caused a transaction, as the log records it. `DirectAppend`: the record's events name no
  * cause and the transaction records no migration.
  */
enum ChangeOrigin:
  case Command(name: CommandName, actor: Option[RefTo[User]])
  case Async(principal: JobPrincipal)
  case Migration(name: String)
  case DirectAppend

enum EntityHistoryError:
  /** A record event's causation names no command or job the input holds. */
  case MissingOrigin(txn: TxnId, causation: CausationId)
  case UndecodableVersion(event: EventId, cause: QueryDecodeFailure)
  case UndecodableMigrationRecord(event: EventId, cause: QueryDecodeFailure)
  case UndecodableJobRecord(causation: CausationId, cause: QueryDecodeFailure)

  /** Folding threw, e.g. replay's projection on a renamed field's collision. */
  case FoldFailed(cause: Throwable)

/** The log rows `EntityHistory.of` reads for one record: the events that write `record`, the
  * commands and job requests that `causes` name (a job by its tracked job id), and the
  * `MigrationRecord` creations in `migrationTxns`.
  */
private[marcel] final case class HistoryRows(
    record: RowKey,
    causes: Set[CausationId],
    migrationTxns: Set[TxnId]
):
  def selects(event: Event): Boolean =
    import HistoryLog.*
    Projection.changedRows(event).contains(record) || (event match
      case Event.EntityCreated(envelope, MigrationRecordDef.name, _, _, _) =>
        migrationTxns.contains(envelope.txn)
      case other => causeOf(other).exists((causation, _) => causes.contains(causation)))

private[marcel] object EntityHistory:
  import HistoryLog.*

  /** Folds one record's committed history with replay's `Projection.applyEvent`: one entry per
    * transaction that leaves the record present before or after it. Job and effect rows have none.
    *
    * `events` is in log order and holds at least the events `rows` selects for the record. Other
    * events are ignored, so the whole log is valid input. `migrations` must be replay's registry.
    */
  def of[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      events: List[Event],
      migrations: MigrationRegistry
  )(using HasHistory[E]): Either[EntityHistoryError, List[HistoryEntry[E]]] =
    folded(entityDef, ref, None, events, OriginIndex(events, migrations, Map.empty), migrations)

  /** The entries `commit`'s events append to `ref`'s history: when `commit.before` is the state
    * `prefix` replays to, `of(prefix ++ commit.events) == of(prefix) ++ ofCommit(commit)`, except
    * that an event caused by an earlier commit's command is `MissingOrigin`; `of` resolves it.
    * `migrations` must be replay's registry.
    */
  def ofCommit[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      commit: Commit,
      migrations: MigrationRegistry
  )(using HasHistory[E]): Either[EntityHistoryError, List[HistoryEntry[E]]] =
    folded(
      entityDef,
      ref,
      commit.before.get(entityDef.name).flatMap(_.get(ref.toRef)),
      commit.events,
      OriginIndex(commit.events, migrations, commit.before),
      migrations
    )

  private def folded[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      start: Option[EntityInstance],
      events: List[Event],
      origins: OriginIndex,
      migrations: MigrationRegistry
  ): Either[EntityHistoryError, List[HistoryEntry[E]]] =
    try AppCodeFailure.contained(fold(entityDef, ref, start, events, origins, migrations))
    catch case NonFatal(cause) => Left(EntityHistoryError.FoldFailed(cause))

  private def fold[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      start: Option[EntityInstance],
      events: List[Event],
      origins: OriginIndex,
      migrations: MigrationRegistry
  ): Either[EntityHistoryError, List[HistoryEntry[E]]] =
    val row = RowKey(entityDef.name, ref.toRef)
    val defs: Map[EntityName, EntityDef[?]] = Map(entityDef.name -> entityDef)
    val transactions = byTransaction(events.filter(Projection.changedRows(_).contains(row)))
    val initial: RawDb =
      start.fold(Map.empty)(instance => Map(row.entity -> Map(row.ref -> instance)))
    val states = transactions
      .scanLeft(initial)((state, txn) =>
        txn.foldLeft(state)(Projection.applyEvent(_, _, defs, migrations))
      )
      .map(_.get(row.entity).flatMap(_.get(row.ref)))
    def decoded(state: Option[EntityInstance], event: EventId) =
      state
        .traverse(decodeInstance(_)(using entityDef.decoder))
        .left
        .map(EntityHistoryError.UndecodableVersion(event, _))
    for
      first <- transactions.headOption.flatTraverse(txn =>
        decoded(states.head, txn.head.envelope.id)
      )
      afters <- transactions
        .zip(states.tail)
        .traverse((txn, state) => decoded(state, txn.last.envelope.id))
      entries <- transactions.zip(first :: afters).zip(afters).traverse {
        case ((txn, before), after) =>
          changeOf(before, after).traverse(change =>
            origins.of(txn.head.envelope).map { origin =>
              val last = txn.last.envelope
              HistoryEntry(last.id, last.txn, last.t, origin, change, transitionsOf(entityDef, txn))
            }
          )
      }
    yield entries.flatten

  /** The rows `of` reads for the record, given `events` that hold at least its own events. */
  def rows[E](entityDef: EntityDef[E], ref: RefTo[E], events: List[Event]): HistoryRows =
    val row = RowKey(entityDef.name, ref.toRef)
    val envelopes = events.filter(Projection.changedRows(_).contains(row)).map(_.envelope)
    HistoryRows(
      row,
      envelopes.flatMap(_.causation).toSet,
      envelopes.filter(_.causation.isEmpty).map(_.txn).toSet
    )

  private def byTransaction(events: List[Event]): List[NonEmptyList[Event]] =
    events.foldRight(List.empty[NonEmptyList[Event]]) {
      case (event, txn :: rest) if txn.head.envelope.txn == event.envelope.txn =>
        (event :: txn) :: rest
      case (event, grouped) => NonEmptyList.one(event) :: grouped
    }

  private def changeOf[E](before: Option[E], after: Option[E]): Option[EntityChange[E]] =
    (before, after) match
      case (None, None) => None
      case (None, Some(created)) => Some(EntityChange.Created(created))
      case (Some(deleted), None) => Some(EntityChange.Deleted(deleted))
      case (Some(beforeState), Some(afterState)) =>
        Some(EntityChange.Updated(beforeState, afterState))

  private def transitionsOf[E](
      entityDef: EntityDef[E],
      txn: NonEmptyList[Event]
  ): List[RecordedTransition[E]] =
    txn.toList.collect { case Event.FieldUpdated(_, _, _, _, _, Some(name)) =>
      RecordedTransition.named(entityDef, name)
    }

  private final class OriginIndex(
      events: List[Event],
      migrations: MigrationRegistry,
      jobs: RawDb
  ):
    private lazy val causes: Map[CausationId, ChangeOrigin] = events.flatMap(causeOf).toMap
    private lazy val migrationRecords: Map[TxnId, Event.EntityCreated] = events.collect {
      case created @ Event.EntityCreated(envelope, MigrationRecordDef.name, _, _, _) =>
        envelope.txn -> created
    }.toMap

    def of(envelope: EventEnvelope): Either[EntityHistoryError, ChangeOrigin] =
      envelope.causation match
        case Some(causation) =>
          causes.get(causation) match
            case Some(origin) => Right(origin)
            case None =>
              jobOrigin(causation).flatMap(
                _.toRight(EntityHistoryError.MissingOrigin(envelope.txn, causation))
              )
        case None =>
          migrationRecords.get(envelope.txn).fold(Right(ChangeOrigin.DirectAppend))(migrationOf)

    private def jobOrigin(
        causation: CausationId
    ): Either[EntityHistoryError, Option[ChangeOrigin]] =
      jobs
        .get(Projection.TrackedJobEntity)
        .flatMap(_.get(Ref(causation.value)))
        .traverse(row =>
          decodeInstance(row)(using TrackedJobDef.decoder).leftMap(
            EntityHistoryError.UndecodableJobRecord(causation, _)
          )
        )
        .map(_.map(job => ChangeOrigin.Async(job.principal)))

    private def migrationOf(record: Event.EntityCreated): Either[EntityHistoryError, ChangeOrigin] =
      val defs: Map[EntityName, EntityDef[?]] = Map(MigrationRecordDef.name -> MigrationRecordDef)
      val row = Projection
        .applyEvent(Map.empty, record, defs, migrations)
        .getOrElse(MigrationRecordDef.name, Map.empty)
        .getOrElse(record.ref, Map.empty)
      decodeInstance(row)(using MigrationRecordDef.decoder)
        .map(marker => ChangeOrigin.Migration(marker.name))
        .left
        .map(EntityHistoryError.UndecodableMigrationRecord(record.eventEnvelope.id, _))

private[marcel] object HistoryLog:
  val MigrationRecordDef: EntityDef[MigrationRecord] = MarcelEntity.of[MigrationRecord]
  val TrackedJobDef: EntityDef[TrackedJob] = MarcelEntity.of[TrackedJob]

  def causeOf(event: Event): Option[(CausationId, ChangeOrigin)] = event match
    case Event.CommandInvoked(envelope, name, _, actor, _) =>
      Some(CausationId(envelope.id.value) -> ChangeOrigin.Command(name, actor))
    case job: Event.JobRequested =>
      Some(CausationId(job.trackedJobId.value) -> ChangeOrigin.Async(job.principal))
    case _ => None

private[marcel] trait CommittedLog:

  /** `ref`'s history in the log up to and including `cursor`. */
  def history[E](entityDef: EntityDef[E], ref: RefTo[E], cursor: EventId)(using
      HasHistory[E]
  ): Either[HistoryReadFailure, List[HistoryEntry[E]]]

/** Why a db cannot answer `history`: a programmer error, or a log it cannot read or fold. */
enum HistoryReadFailure:
  case Detached
  case Ephemeral(entity: EntityName)
  case NoLog
  case Unreadable(cause: Throwable)
  case Corrupted(error: EntityHistoryError)

  private[marcel] def exception: Option[Throwable] = this match
    case Unreadable(cause) => Some(cause)
    case Corrupted(EntityHistoryError.FoldFailed(cause)) => Some(cause)
    case Detached | Ephemeral(_) | NoLog | Corrupted(_) => None

  override def toString: String = this match
    case Detached =>
      "history needs a db at a log position, and this db is detached (built over loose rows); " +
        "read history in a handler, a query, a job, or through `World.db` in a MarcelSimulator " +
        "scenario (a viewer's db and `TestDb` are detached)"
    case Ephemeral(entity) =>
      s"entity '${entity.value}' is @ephemeral: its changes never reach the log, so it has no history"
    case NoLog =>
      "this db reads no log: it was built for boot or a migration; read history in " +
        "a handler, a query, a job or from Runtime.currentDb"
    case Unreadable(cause) =>
      s"the log could not be read: ${Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName)}"
    case Corrupted(error) => s"the log cannot be folded into history: $error"

final class HistoryReadException private[marcel] (val failure: HistoryReadFailure)
    extends IllegalStateException(failure.toString, failure.exception.orNull)
