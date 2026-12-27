package marcel.read

import marcel.core.{EntityDef, EntityName, Event, EventId, OperationError, RawDb, Ref, RefTo}
import marcel.effects.TrackedEffect
import marcel.jobs.TrackedJob
import marcel.macros.{ReverseRefMacro, TypedDbMacro}
import marcel.write.ReverseRefIndex

import marcel.platform.*
import marcel.i18n.{CopyText, Message}

import scala.annotation.{publicInBinary, targetName}
import scala.language.dynamics
import scala.util.NotGiven

import cats.data.NonEmptyList

/** A typed projection of a single entity's slice of the Db. Returned from `TypedDb`'s structural
  * accessors (`tdb.projects`, `tdb.users`, ...). Wraps the db it was read from + the entity's
  * schema so each query method is fully typed without re-supplying a Decoder.
  */
// `db` and `ed` are exposed because the `…OrReject` lookups below are `inline` — their `reason` is
// a catalog key, checked and scaffolded where it is written — and an inline body expands into app
// code, which cannot reach a constructor parameter. Neither adds any capability: `RawDb` is what
// `TypedDb` is built from and `EntityDef[A]` is summonable anywhere `A` is.
final class EntityView[A] @publicInBinary private[marcel] (
    source: TypedDb[Any],
    val ed: EntityDef[A]
):
  val db: RawDb = source.rawDb

  /** All instances of this entity, decoded into A. Sorted ascending by createdAt. The decoded `A`
    * carries id/createdAt/updatedAt directly — no `Entity[A]` wrapper, no extra `.value`.
    */
  def all: List[A] = db.all(ed).map(_.value)

  /** Lookup by typed ref. The compile-time check `RefTo[A]` rules out passing a ref that targets a
    * different entity.
    */
  def find(ref: RefTo[A]): Option[A] = db.find(ed, ref.toRef)

  /** Lookup by untyped ref — for cases where the ref came in as a String (URL path, JSON arg
    * decoded as plain `Ref`). Use `find(refTo)` whenever you have the typed form.
    */
  def findByRef(ref: Ref): Option[A] = db.find(ed, ref)

  /** The instances that satisfy `p`, a condition on stored fields as [[RowFilter.of]] describes. A
    * test it refuses runs in memory as `all.filter(p)`, which decodes every row.
    */
  inline def where(inline p: A => Boolean): List[A] = matching(RowFilter.of(p))

  def count: Int = db.all(ed).size

  /** How many instances satisfy `p`, a condition as in [[where]]. */
  inline def count(inline p: A => Boolean): Int = countMatching(RowFilter.of(p))

  @publicInBinary private[marcel] def matching(filter: RowFilter[A]): List[A] =
    db.where(ed)(filter.matches).map(_.value)

  @publicInBinary private[marcel] def countMatching(filter: RowFilter[A]): Int =
    db.count(ed)(filter.matches)

  /** Total handler-friendly lookup: returns the typed value or a `OperationError.Reference`.
    *
    * `reason` is what the user reads, so it comes from the app's copy manifest. Omitting it keeps
    * the framework's own generated sentence.
    */
  def findOrReject(ref: RefTo[A], code: String): Either[OperationError, A] =
    db.findByRefToOrReject(ed, ref, code)

  def findOrReject(
      ref: RefTo[A],
      code: String,
      reason: CopyText[EmptyTuple]
  ): Either[OperationError, A] =
    db.findByRefToOrReject(ed, ref, code, Some(Message(reason)))

  def findOrRejectWith(
      ref: RefTo[A],
      code: String,
      reason: Message
  ): Either[OperationError, A] =
    db.findByRefToOrReject(ed, ref, code, Some(reason))

  def findByRefOrReject(ref: Ref, code: String): Either[OperationError, A] =
    db.findOrReject(ed, ref, code)

  def findByRefOrReject(
      ref: Ref,
      code: String,
      reason: CopyText[EmptyTuple]
  ): Either[OperationError, A] =
    db.findOrReject(ed, ref, code, Some(Message(reason)))

  /** Same as `findOrReject` but with a caller-supplied error — use when the canned
    * `OperationError.Reference(code, reason)` shape isn't enough (custom error catalog,
    * domain-specific codes, etc.). `err` is by-name so the error value isn't built on the happy
    * path.
    */
  def findOrReject(ref: RefTo[A], err: => OperationError): Either[OperationError, A] =
    find(ref).toRight(err)

  def findByRefOrReject(ref: Ref, err: => OperationError): Either[OperationError, A] =
    findByRef(ref).toRight(err)

  /** Existence check that discards the value — returns `Right(())` if the ref resolves, otherwise
    * the supplied error. Reads cleaner than `findOrReject(...).void` when the handler only needs to
    * assert "this ref points at something".
    */
  def requireExists(ref: RefTo[A], err: => OperationError): Either[OperationError, Unit] =
    if find(ref).isDefined then Right(()) else Left(err)

  def requireExistsByRef(ref: Ref, err: => OperationError): Either[OperationError, Unit] =
    if findByRef(ref).isDefined then Right(()) else Left(err)

  /** The first instance that satisfies `p`, a condition as in [[where]]. */
  inline def firstOrReject(code: String, reason: CopyText[EmptyTuple])(
      inline p: A => Boolean
  ): Either[OperationError, A] =
    firstMatching(code, Message(reason), RowFilter.of(p))

  inline def firstOrReject(code: String, reason: Message)(
      inline p: A => Boolean
  ): Either[OperationError, A] =
    firstMatching(code, reason, RowFilter.of(p))

  @publicInBinary private[marcel] def firstMatching(
      code: String,
      reason: Message,
      filter: RowFilter[A]
  ): Either[OperationError, A] =
    db.firstOrReject(ed, code, reason)(filter.matches).map(_.value)

  /** Reverse-ref lookup: every instance of this entity whose ref field `selector` points at
    * `target`. This is the O(1) inverse-index form of the back-ref scan
    * `db.<label>.where(_.xId.contains(target))` / `.where(_.xId == target)` — same observable
    * results (same rows, same `RawDb.all` ordering, dangling/undecodable rows dropped), backed by
    * [[ReverseRefIndex]] so a hot snapshot is indexed once and every field/target lookup after is a
    * map hit plus O(k) resolution of the k referrers.
    *
    * The selector is a direct field access (`_.chatId`) lifted to the literal field name at compile
    * time; it typechecks that the field belongs to this entity and that its ref target matches the
    * `target` ref's type. Two shapes are accepted — a required `RefTo[T]` field and an optional
    * `Option[RefTo[T]]` field — because only those two ref field shapes exist (a `List[RefTo]` is a
    * compile error at the entity macro).
    *
    * {{{
    * def chatMessages(using db: Db): List[ChatMessage] =
    *   db.chatMessages.referencing(_.chatId, this.id)
    * }}}
    */
  inline def referencing[T](inline selector: A => RefTo[T], target: RefTo[T]): List[A] =
    referencingByField(ReverseRefMacro.fieldNameOf(selector), target.toRef)

  @targetName("referencingOpt")
  inline def referencing[T](inline selector: A => Option[RefTo[T]], target: RefTo[T]): List[A] =
    referencingByField(ReverseRefMacro.fieldNameOf(selector), target.toRef)

  /** String-field form of [[referencing]] — the escape hatch for code that has only the field name
    * (generic helpers, tests). Prefer the selector overloads, which carry the compile-time target
    * check. Hits resolve through the memoized by-ref map (`RawDb.allByRef`), so a hot snapshot pays
    * zero decodes here — O(k) map lookups for k referrers. Undecodable rows are dropped, exactly as
    * the equivalent `.where(...)` scan would drop them.
    */
  def referencingByField(fieldName: String, target: Ref): List[A] =
    val hits = ReverseRefIndex.lookup(ed, db.getOrElse(ed.name, Map.empty), fieldName, target)
    if hits.isEmpty then Nil
    else
      val byRef = db.allByRef(ed)
      hits.flatMap(byRef.get).map(_.value)

  /** The record's committed history, oldest first; `Absent` when it has no entry; throws
    * [[HistoryReadException]] where the db cannot answer (see [[HistoryReadFailure]]). On the JVM
    * it is the history up to this db's log position, read only while its runtime is open, and never
    * `Pending`, so read it there with the total `readHistory`. On the client it is the history the
    * session last delivered for its viewer, positioned by its own frame rather than this db's rows,
    * and `Pending` until delivered; a history the client cannot read answers `Absent` and the page
    * shows a notice once.
    */
  def history(ref: RefTo[A])(using HasHistory[A]): SliceOne[NonEmptyList[HistoryEntry[A]]] =
    source.historyOf(ed, ref)

  /** Direct access to the underlying schema definition — escape hatch when you need the entity name
    * (e.g., to construct an EventDraft).
    */
  def entityDef: EntityDef[A] = ed

object EntityView extends EntityViewPlatform

/** Typed view over the whole Db, parametrized by a schema `S` (a Scala 3 named tuple, e.g.
  * `(projects: Project, users: User)`). Apps say `type Db = TypedDb[Schema]` and read
  * `db.projects`, `db.users` with the right element types.
  *
  * Every db carries its [[DbBasis]]. The framework hands the app dbs at their log position; a test
  * builds one over loose rows with `TypedDb.detached[Schema](rows)` or `TestDb.of`.
  */
class TypedDb[+S] private[marcel] (
    rows: RawDb,
    position: TypedDb.LogPosition,
    previewedOver: Option[RawDb] = None
) extends scala.Dynamic:

  /** The rows of every entity, keyed by entity name and ref. */
  def rawDb: RawDb = rows

  /** Where these rows sit in the app's event log. */
  def basis: DbBasis = position.basis

  /** Type-driven entity access for cases where the static type is ambiguous (e.g. `TypedDb[Any]` in
    * tests, or generic helpers): `db.view[User]` returns `EntityView[User]` so long as
    * `EntityDef[User]` is in scope (auto from `derives MarcelEntity`).
    */
  def view[A](using ed: EntityDef[A]): EntityView[A] = new EntityView(this, ed)

  /** The same rows at the same basis, read through schema `T`. */
  def as[T]: TypedDb[T] = new TypedDb[T](rows, position, previewedOver)

  /** Two dbs are equal when they hold equal rows at the same basis. */
  override def equals(other: Any): Boolean = other match
    case that: TypedDb[?] => basis == that.basis && ((rows eq that.rawDb) || rows == that.rawDb)
    case _ => false

  override def hashCode: Int = (rows, basis).##

  private[marcel] def withRows(rows: RawDb): TypedDb[S] = new TypedDb[S](rows, position)

  private[marcel] def previewing(rows: RawDb): TypedDb[S] =
    new TypedDb[S](rows, position, Some(confirmed.rawDb))

  private[marcel] def confirmed: TypedDb[S] =
    previewedOver.fold(this)(new TypedDb[S](_, position))

  private[marcel] def findOne[A](entityDef: EntityDef[A], ref: Ref): SliceOne[A] =
    val key: CoveringKey.Row = CoveringKey.Row(entityDef.name, ref)
    val isCovered = !entityDef.unbounded || SliceRuntime.covered(key)
    if !isCovered then SliceRuntime.recordMiss(key)
    rows.get(entityDef.name).flatMap(_.get(ref)) match
      case Some(_) => rows.find(entityDef, ref).fold(SliceOne.Absent)(SliceOne.Found(_))
      case None => if isCovered then SliceOne.Absent else SliceOne.Pending

  /** `rows` after `appended`; a detached db stays detached. */
  private[marcel] def advancedPast(rows: RawDb, appended: List[Event]): TypedDb[S] =
    position match
      case TypedDb.LogPosition.At(cursor, log) =>
        CommittedState(this.rows, cursor, log).advance(rows, appended).db.as[S]
      case TypedDb.LogPosition.Detached => TypedDb.detached[S](rows)

  /** The same db, calling `onRead` with the entity before every history read it serves. */
  private[marcel] def observingHistory(onRead: EntityName => Unit): TypedDb[S] = position match
    case TypedDb.LogPosition.At(cursor, Some(log)) =>
      val observed = new CommittedLog:
        def history[E](entityDef: EntityDef[E], ref: RefTo[E], upTo: EventId)(using
            HasHistory[E]
        ): Either[HistoryReadFailure, List[HistoryEntry[E]]] =
          onRead(entityDef.name)
          log.history(entityDef, ref, upTo)
      new TypedDb[S](rows, TypedDb.LogPosition.At(cursor, Some(observed)), previewedOver)
    case _ => this

  private[marcel] def historyOf[A](entityDef: EntityDef[A], ref: RefTo[A])(using
      HasHistory[A]
  ): SliceOne[NonEmptyList[HistoryEntry[A]]] =
    if entityDef.ephemeral then
      throw HistoryReadException(HistoryReadFailure.Ephemeral(entityDef.name))
    position match
      case TypedDb.LogPosition.Detached => throw HistoryReadException(HistoryReadFailure.Detached)
      case TypedDb.LogPosition.At(cursor, log) =>
        log.fold(SliceRuntime.history(entityDef, ref)) { committedLog =>
          committedLog
            .history(entityDef, ref, cursor)
            .fold(
              failure => throw HistoryReadException(failure),
              entries => NonEmptyList.fromList(entries).fold(SliceOne.Absent)(SliceOne.Found(_))
            )
        }

  /** Label dispatch via `scala.Dynamic`. The compiler rewrites `db.users` to
    * `db.selectDynamic("users")`; the macro consults `S`'s mirror and emits the right
    * `EntityView[User]` expression. Errors at compile time if the label isn't in `S` or if
    * `MarcelEntity` for the element isn't summonable.
    *
    * `Dynamic` (not `Selectable`) is the right trait here: Selectable only fires for members that
    * appear in a structural refinement, which would force apps to write the refinement out by hand.
    * Dynamic dispatches every unknown selector to selectDynamic, and `transparent inline` recovers
    * the precise static type from the macro.
    */
  transparent inline def selectDynamic(name: String): Any =
    ${ TypedDbMacro.selectImpl[S]('this, 'name) }

object TypedDb:

  /** A db over rows that sit at no log position. */
  def detached[S](rows: RawDb): TypedDb[S] = new TypedDb[S](rows, LogPosition.Detached)

  private[marcel] enum LogPosition:
    case Detached
    case At(cursor: EventId, log: Option[CommittedLog])

    def basis: DbBasis = this match
      case Detached => DbBasis.Detached
      case At(cursor, _) => DbBasis.At(cursor)

/** Committed rows at `cursor`: the only way to build a db at a log position. Without a log, a
  * client db answers history from the session's delivered histories and a JVM db refuses with
  * `NoLog`.
  */
private[marcel] final case class CommittedState(
    rows: RawDb,
    cursor: EventId,
    log: Option[CommittedLog]
):
  def db: TypedDb[Any] = new TypedDb[Any](rows, TypedDb.LogPosition.At(cursor, log))

  /** `rows` after appending `appended` to this state. */
  def advance(rows: RawDb, appended: List[Event]): CommittedState =
    CommittedState(rows, appended.lastOption.fold(cursor)(_.envelope.id), log)

private[marcel] object CommittedState:

  /** The empty state, before the first event of the log. */
  def start(log: Option[CommittedLog]): CommittedState =
    CommittedState(Map.empty, EventId.logStart, log)

  /** `rows` folded from the whole log `events`. */
  def replayed(rows: RawDb, events: List[Event]): CommittedState =
    start(None).advance(rows, events)

/** Job and effect rows are excluded at compile time; ephemeral entities are refused at run time. */
type HasHistory[A] = NotGiven[A <:< (TrackedJob | TrackedEffect)]

/** Where a db's rows sit in the app's event log. */
enum DbBasis:

  /** The committed state at `cursor`, or a not-yet-committed state built on it. */
  case At private[marcel] (cursor: EventId)

  /** Rows at no log position. */
  case Detached
