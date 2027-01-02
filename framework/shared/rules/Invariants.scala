package marcel.rules

import marcel.core.{
  AppCodeFailure,
  EntityDef,
  EntityInstance,
  EntityName,
  Event,
  FrameworkErrors,
  OperationError,
  RawDb,
  Ref,
  RefTo
}
import marcel.macros.{InvariantsMacro, SelectedField}
import marcel.policy.DependencyHop
import marcel.read.{EntityRows, GroupedRows, RowGrouping, RowMembership, TypedDb}
import marcel.values.{DateInterval, DateTimeInterval}
import marcel.write.Projection

import io.circe.{Decoder, Encoder, Json}
import marcel.i18n.{CopyText, FrameworkCopy, Message}

import scala.annotation.{publicInBinary, targetName}

/** Declared cross-entity invariants, enforced in the writer on every write path.
  *
  * Apps declare aggregate bounds ("at most N guests per table"), exclusion constraints ("no
  * overlapping bookings per room"), and row checks ("task due date after project start") once, in
  * `shared/Invariants.scala`, and the writer evaluates them on the post-batch projection inside the
  * single-writer lock — after structural validation and uniqueness, before append. A violated
  * invariant rejects the whole batch with
  * `OperationError.Conflict(code = FrameworkErrors.InvariantViolation)`.
  *
  * Because enforcement happens in the writer (not in handlers), a declared rule holds for commands,
  * generic CRUD updates, migrations, cascade expansions, and delayed/cron emissions firing days
  * later — and it is race-free by construction (the writer is single). The same declaration is pure
  * shared code, so the optimistic layer evaluates it before dispatch and the UI can reject
  * "capacity full" without a round trip.
  *
  * The DSL is deliberately first-order: `groupBy`/`where`/`range` are per-row functions, never
  * scans over the whole db. That restriction is what keeps evaluation incremental (only groups
  * touched by the batch are re-checked). The bound side (`atMost`/`atLeast`) IS free-form — it
  * receives the hydrated parent row (for ref-keyed groups) plus a `TypedDb[Any]` for further hops.
  *
  * Inside invariant functions use `db.view[Project]` (type-driven access), not `db.projects` — the
  * declaration is schema-erased so it can live in framework code and cross-compile without dragging
  * the app's Schema type parameter through every constructor.
  */

/** How a group key is extracted, wire-encoded, and (for ref keys) hydrated back into the parent
  * row. Three shapes, resolved by the compiler:
  *
  *   - `RefTo[P]` / `Option[RefTo[P]]`: the group is "children of parent P". Bounds receive the
  *     hydrated `P` row, and any write to a `P` row automatically re-checks that parent's group (so
  *     a bound reading `parent.capacity` cannot go stale when the parent is edited).
  *   - any other `K` with circe codecs (`String`, `Long`, ...): a value-keyed group. Bounds receive
  *     the key itself. If the bound reads other state, declare it with `.dependsOnAll[T]`.
  *
  * `Option` keys follow the same convention as uniqueness: rows where the key is `None` do not
  * participate in the invariant.
  */
sealed trait GroupKey[K]:
  /** What the bound function receives: the hydrated parent row for ref keys, the key itself for
    * value keys.
    */
  type B
  def encode(k: K): Option[Json]

  /** Target entity for ref keys — drives the automatic "parent edited ⇒ re-check group" trigger. */
  def parent: Option[EntityName]

  /** Resolve the bound input from the wire key against the post-batch state. `None` for a ref key
    * means the parent row is gone — the group ceased to exist and bounded checks are skipped.
    */
  def hydrate(key: Json, state: RawDb): Option[B]

object GroupKey extends GroupKeyLowPriority:
  type Aux[K, B0] = GroupKey[K] { type B = B0 }

  given refKey[P](using ed: EntityDef[P]): GroupKey.Aux[RefTo[P], P] =
    new GroupKey[RefTo[P]]:
      type B = P
      def encode(k: RefTo[P]): Option[Json] = Some(Json.fromString(k.value))
      def parent: Option[EntityName] = Some(ed.name)
      def hydrate(key: Json, state: RawDb): Option[P] = hydrateRef(ed, key, state)

  given optRefKey[P](using ed: EntityDef[P]): GroupKey.Aux[Option[RefTo[P]], P] =
    new GroupKey[Option[RefTo[P]]]:
      type B = P
      def encode(k: Option[RefTo[P]]): Option[Json] = k.map(r => Json.fromString(r.value))
      def parent: Option[EntityName] = Some(ed.name)
      def hydrate(key: Json, state: RawDb): Option[P] = hydrateRef(ed, key, state)

  private def hydrateRef[P](ed: EntityDef[P], key: Json, state: RawDb): Option[P] =
    for
      s <- key.asString
      row <- state.getOrElse(ed.name, Map.empty).get(Ref(s))
      decoded <- ed.decoder.decodeJson(Json.fromFields(row)).toOption
    yield decoded

private[marcel] trait GroupKeyLowPriority extends GroupKeyLowestPriority:
  given optValueKey[K](using enc: Encoder[K], dec: Decoder[K]): GroupKey.Aux[Option[K], K] =
    new GroupKey[Option[K]]:
      type B = K
      def encode(k: Option[K]): Option[Json] = k.map(enc(_)).filterNot(_.isNull)
      def parent: Option[EntityName] = None
      def hydrate(key: Json, state: RawDb): Option[K] = dec.decodeJson(key).toOption

private[marcel] trait GroupKeyLowestPriority:
  given valueKey[K](using enc: Encoder[K], dec: Decoder[K]): GroupKey.Aux[K, K] =
    new GroupKey[K]:
      type B = K
      def encode(k: K): Option[Json] = Some(enc(k)).filterNot(_.isNull)
      def parent: Option[EntityName] = None
      def hydrate(key: Json, state: RawDb): Option[K] = dec.decodeJson(key).toOption

/** One declared invariant in evaluable form. Typed pieces (predicates, bounds) are captured in
  * closures at declaration time; evaluation only needs raw state. Never constructed directly — use
  * the `Invariant.count/sum/noOverlap/row/sameParent/none` constructors.
  */
final class CompiledInvariant[A] private[marcel] (
    /** Short kind tag for error detail (`count`, `sum`, `noOverlap`, `row`). */
    val kind: String,
    /** Re-check the given groups against the post-batch state. First violation wins. */
    val checkKeys: (Set[Json], TypedDb[Any]) => Option[OperationError],
    /** Re-check every group with a row, or every row for a `row` invariant. */
    val checkAll: TypedDb[Any] => Option[OperationError],
    /** How the rows are grouped; None for a `row` invariant, where each row is its own group. */
    val grouping: Option[RowGrouping[?]],
    /** Ref-keyed groups: writes to this entity's rows re-check the group keyed by their ref. */
    val parentTrigger: Option[EntityName],
    /** Declared ref dependencies: writes to `dep.target` rows re-check the rows of THIS entity
      * whose declared ref fields point at them.
      */
    val rowDeps: List[DependencyHop[A]],
    /** Writes to any of these entities re-check every group (bounds reading global state). */
    val recheckAllOn: Set[EntityName],
    /** User-supplied fixed message, replacing the one that the checks write. */
    val message: Option[Message],
    /** The app's own code, replacing `INVARIANT_VIOLATION`. */
    val code: Option[String] = None
):
  /** The key of the group that a row belongs to. `None` ⇒ the row doesn't participate. */
  private[marcel] def groupKeyOf(ref: Ref, row: EntityInstance): Option[Json] = grouping match
    case Some(grouping) => grouping.membershipOf(row).map(_.group)
    case None => Some(Json.fromString(ref.value))

  private[marcel] def withMessage(msg: Message): CompiledInvariant[A] = copy(message = Some(msg))

  private[marcel] def withCode(code: String): CompiledInvariant[A] = copy(code = Some(code))

  /** Drops a fixed message, since the checks bring their own. */
  private[marcel] def withChecks(checks: AggregateChecks): CompiledInvariant[A] =
    copy(checkKeys = checks.ofKeys, checkAll = checks.ofAll, message = None)

  private[marcel] def withRowDep(dep: DependencyHop[A]): CompiledInvariant[A] =
    copy(rowDeps = rowDeps :+ dep)

  private[marcel] def withRecheckAllOn(entity: EntityName): CompiledInvariant[A] =
    copy(recheckAllOn = recheckAllOn + entity)

  private def copy(
      checkKeys: (Set[Json], TypedDb[Any]) => Option[OperationError] = this.checkKeys,
      checkAll: TypedDb[Any] => Option[OperationError] = this.checkAll,
      rowDeps: List[DependencyHop[A]] = this.rowDeps,
      recheckAllOn: Set[EntityName] = this.recheckAllOn,
      message: Option[Message] = this.message,
      code: Option[String] = this.code
  ): CompiledInvariant[A] =
    new CompiledInvariant(
      kind,
      checkKeys,
      checkAll,
      grouping,
      parentTrigger,
      rowDeps,
      recheckAllOn,
      message,
      code
    )

/** The invariants declared for one entity. Built by the `Invariant.*` constructors; collected by
  * `Invariants.exhaustive[Schema]`. Chain `.message(...)` for a user-facing violation message and
  * `.dependsOn(...)` / `.dependsOnAll[T]` to declare re-check triggers beyond the entity's own
  * rows.
  */
sealed trait InvariantEntry[A]:
  val entity: EntityDef[A]
  val invariants: List[CompiledInvariant[A]]

  /** What a chained call returns: an [[AggregateEntry]] stays one, so the calls take any order. */
  type Self <: InvariantEntry[A]

  protected def withInvariants(
      change: CompiledInvariant[A] => CompiledInvariant[A]
  ): Self

  /** Replace the generated violation message with a user-facing one (`Copy.tableIsFull`). */
  def message(msg: CopyText[EmptyTuple]): Self = message(Message(msg))

  /** The same, for a sentence that carries arguments. */
  def message(msg: Message): Self = withInvariants(_.withMessage(msg))

  /** Refuse with this code from `RuleErrors` instead of `INVARIANT_VIOLATION`, so that
    * `whenRejectedShows` and a caller can tell this invariant from the others.
    */
  def code(code: String): Self =
    require(code.nonEmpty, "invariant code must not be empty")
    withInvariants(_.withCode(code))

  /** Drop compiled invariants whose DECLARED reads touch a `@unbounded` entity (row deps, parent
    * triggers, global rechecks). Same trust model as server-side staleness: undeclared reads inside
    * check/bound closures are invisible here exactly as they are to the writer's re-check triggers.
    * See `InvariantSet.clientSafe`.
    */
  private[marcel] def clientSafe(isPartial: EntityName => Boolean): InvariantEntry[A] =
    InvariantEntry(
      entity,
      invariants.filterNot(inv =>
        inv.rowDeps.exists(d => isPartial(d.target)) ||
          inv.recheckAllOn.exists(isPartial) ||
          inv.parentTrigger.exists(isPartial)
      )
    )

  /** Re-check rows of this entity when the row referenced by `ref` changes. Declare one for every
    * foreign row the check reads — an undeclared dependency means stale enforcement until the next
    * direct write (the boot backstop still catches it loudly).
    */
  inline def dependsOn[T](inline ref: A => RefTo[T])(using t: EntityDef[T]): Self =
    dependsOnRefs(t.name, SelectedField.nameOf(ref), a => List(ref(a).toRef))

  inline def dependsOnOptional[T](inline ref: A => Option[RefTo[T]])(using
      t: EntityDef[T]
  ): Self =
    dependsOnRefs(t.name, SelectedField.nameOf(ref), a => ref(a).toList.map(_.toRef))

  /** Re-check ALL groups of this invariant whenever any `T` row changes. For bounds that read
    * global state (a `Settings` singleton, a feature toggle row). Coarse but sound; keep `T` rare.
    */
  def dependsOnAll[T](using t: EntityDef[T]): Self = withInvariants(_.withRecheckAllOn(t.name))

  @publicInBinary private[marcel] def dependsOnRefs(
      target: EntityName,
      field: Option[String],
      refsOf: A => Iterable[Ref]
  ): Self =
    val dependency = DependencyHop(entity, field, refsOf, target)
    withInvariants(_.withRowDep(dependency))

  /** Evaluate this entry against a batch: collect the groups the batch touches (directly, via the
    * parent trigger, via declared deps) and re-check only those against the post-batch state.
    */
  private[marcel] def check(
      touched: List[(EntityName, Ref, Option[EntityInstance])],
      touchedRefs: Map[EntityName, Set[Ref]],
      before: RawDb,
      after: TypedDb[Any]
  ): Option[OperationError] =
    val name = entity.name
    val beforeRows = before.getOrElse(name, Map.empty)
    val afterRows = after.rawDb.getOrElse(name, Map.empty)
    invariants.iterator
      .flatMap { inv =>
        val keys = Set.newBuilder[Json]
        touched.foreach { case (e, ref, beforeInst) =>
          if e == name then
            beforeInst.foreach(d => inv.groupKeyOf(ref, d).foreach(keys += _))
            afterRows.get(ref).foreach(d => inv.groupKeyOf(ref, d).foreach(keys += _))
        }
        inv.parentTrigger.foreach { p =>
          touchedRefs.getOrElse(p, Set.empty).foreach(r => keys += Json.fromString(r.value))
        }
        inv.rowDeps.foreach { dep =>
          val targetRefs = touchedRefs.getOrElse(dep.target, Set.empty)
          dep
            .affectedSourceRefs(targetRefs, before, after.rawDb)
            .foreach { srcRef =>
              afterRows
                .get(srcRef)
                .orElse(beforeRows.get(srcRef))
                .foreach(d => inv.groupKeyOf(srcRef, d).foreach(keys += _))
            }
        }
        val ks = keys.result()
        def violationInTouchedGroup = if ks.isEmpty then None else inv.checkKeys(ks, after)
        def violationInAnyGroup =
          if inv.recheckAllOn.exists(touchedRefs.contains) then inv.checkAll(after) else None
        violationInTouchedGroup
          .orElse(violationInAnyGroup)
          .map(Invariants.asDeclared(inv, _))
      }
      .nextOption()

  /** Full-state check (boot backstop): every group present in `state` is verified. Ref-keyed
    * invariants also enumerate every LIVE PARENT ref — a parent with zero member rows is still a
    * group (`atLeast(1)` over an empty group must be flagged, not skipped because no member row
    * produced its key).
    */
  private[marcel] def checkState(db: TypedDb[Any]): Option[OperationError] =
    invariants.iterator
      .flatMap { inv =>
        val violation = inv.parentTrigger match
          case None => inv.checkAll(db)
          case Some(parent) =>
            // A group ends with its parent, so the live parents are all the groups.
            val parents = db.rawDb
              .getOrElse(parent, Map.empty)
              .keysIterator
              .map(ref => Json.fromString(ref.value))
              .toSet
            // With no group left, a group key that throws still refuses the state.
            if parents.isEmpty then inv.checkAll(db) else inv.checkKeys(parents, db)
        violation.map(Invariants.asDeclared(inv, _))
      }
      .nextOption()

object InvariantEntry:
  private[marcel] def apply[A](
      entity: EntityDef[A],
      invariants: List[CompiledInvariant[A]]
  ): InvariantEntry[A] = new PlainEntry(entity, invariants)

  private final class PlainEntry[A](
      val entity: EntityDef[A],
      val invariants: List[CompiledInvariant[A]]
  ) extends InvariantEntry[A]:
    type Self = InvariantEntry[A]
    protected def withInvariants(
        change: CompiledInvariant[A] => CompiledInvariant[A]
    ): InvariantEntry[A] = new PlainEntry(entity, invariants.map(change))

/** What a `count` or `sum` compared when it refused a write.
  *
  * @param group
  *   the parent row as the refused write would leave it for a ref key, or the key itself for a
  *   value key
  * @param limit
  *   the bound given to `atMost` or `atLeast`
  * @param measured
  *   the count or the sum with the refused change already in it
  */
final case class AggregateViolation[B](group: B, limit: Long, measured: Long)

private[marcel] final case class AggregateChecks(
    ofKeys: (Set[Json], TypedDb[Any]) => Option[OperationError],
    ofAll: TypedDb[Any] => Option[OperationError]
)

/** A closed `count` or `sum`, whose message can use what the check measured. */
final class AggregateEntry[A, B] private[marcel] (
    val entity: EntityDef[A],
    val invariants: List[CompiledInvariant[A]],
    checksWith: Option[AggregateViolation[B] => Message] => AggregateChecks
) extends InvariantEntry[A]:
  type Self = AggregateEntry[A, B]

  protected def withInvariants(
      change: CompiledInvariant[A] => CompiledInvariant[A]
  ): AggregateEntry[A, B] = new AggregateEntry(entity, invariants.map(change), checksWith)

  // The generated checks come back so that a replaced function no longer runs.
  override def message(msg: Message): AggregateEntry[A, B] =
    withInvariants(_.withChecks(checksWith(None)).withMessage(msg))

  /** Replace the generated message with one that carries the values of the violation:
    * `.message(violation => Message(Copy.tableSeatsUpTo, "limit" -> violation.limit))`. The person
    * who is refused reads it, so take from `group` only what they may see. If it throws, the write
    * is refused with `INVARIANT_THREW`, like any throw in an invariant.
    */
  def message(messageOf: AggregateViolation[B] => Message): AggregateEntry[A, B] =
    withInvariants(_.withChecks(checksWith(Some(messageOf))))

/** Every entity's invariants, exhaustively. Build with `Invariants.exhaustive[Schema](...)` — the
  * macro errors at compile time when a schema entity is missing. `Invariant.none[E]` is the
  * explicit "this entity has no invariants" declaration and must be the entity's only entry.
  */
final class InvariantSet private[marcel] (
    val entries: List[InvariantEntry[?]],
    /** None when what surrounds the declaration can change the entries. */
    private[marcel] val definition: Option[InvariantSet.Definition] = None
):
  locally {
    entries.groupBy(_.entity.name).foreach { (n, es) =>
      require(
        es.sizeIs == 1 || es.forall(_.invariants.nonEmpty),
        s"Invariants: ${n.value} mixes Invariant.none with other invariants — drop the none entry"
      )
    }
  }

  val isEmpty: Boolean = entries.forall(_.invariants.isEmpty)

  private[marcel] val groupings: List[RowGrouping[?]] =
    entries.flatMap(_.invariants).flatMap(_.grouping)

object InvariantSet:
  /** The code that alone makes a set: the class `in`, and which of the sets there it is. */
  private[marcel] final case class Definition(in: Class[?], name: String)

  val empty: InvariantSet = new InvariantSet(Nil)

  /** Subset evaluable against a partially-synced client working set: drops every invariant that
    * reads rows of a `@unbounded` entity — aggregates over its own (partial) rows, declared row
    * deps, parent triggers, or global rechecks. The client's optimistic dispatch evaluates this
    * subset; the writer's server-side enforcement keeps the full set, so degrading here can only
    * delay a rejection to the POST round-trip, never accept an invalid write.
    */
  def clientSafe(set: InvariantSet, defs: Map[EntityName, EntityDef[?]]): InvariantSet =
    def isPartial(e: EntityName): Boolean = defs.get(e).exists(_.unbounded)
    if !defs.values.exists(_.unbounded) then set
    else
      val projected = set.entries.collect {
        case entry if !isPartial(entry.entity.name) => entry.clientSafe(isPartial)
      }
      // An entry the projection emptied reads to the constructor's check exactly like a
      // hand-written `Invariant.none`, which is rejected when the same entity also has a non-empty
      // entry. Drop the emptied ones only where that clash can arise: an entity left with a single
      // entry keeps it (an empty entry still records "evaluable here, nothing left to check"),
      // while an entity with siblings sheds them so the reduced set stays constructible. Without
      // this, degrading throws at the client's optimistic dispatch instead of degrading.
      val entitiesWithSiblingEntries =
        projected.groupBy(_.entity.name).collect { case (name, es) if es.sizeIs > 1 => name }.toSet
      new InvariantSet(
        projected.filter(entry =>
          entry.invariants.nonEmpty || !entitiesWithSiblingEntries(entry.entity.name)
        )
      )

/** The functions that say which group a row is in, whether it counts and what it adds must depend
  * on the row alone: the runtime keeps their results until the row changes.
  */
object Invariant:

  /** Aggregate count per group: `Invariant.count[Guest](_.tableId).atMost(...)`. Add `.where(p)` to
    * count only matching rows (one active sprint per project, per-assignee WIP limits).
    */
  def count[E](using ed: EntityDef[E]): CountPartial[E] = new CountPartial[E](ed)

  /** Aggregate sum per group: `Invariant.sum[Allocation](groupBy = _.itemId, of = _.qty)`. */
  def sum[E](using ed: EntityDef[E]): SumPartial[E] = new SumPartial[E](ed)

  /** Exclusion constraint: no two rows of the same group may have overlapping intervals. Intervals
    * are half-open `[start, end)`, so touching intervals do not overlap. `.range` takes the row's
    * `DateTimeInterval` or `DateInterval`.
    */
  def noOverlap[E](using ed: EntityDef[E]): NoOverlapPartial[E] = new NoOverlapPartial[E](ed)

  /** Per-row check against the post-batch state. The check runs whenever the row itself changes;
    * declare `.dependsOn(_.projectId)` for every foreign row it reads so changes there re-check
    * too. Use `db.view[Project]` inside the check (the declaration is schema-erased).
    */
  def row[E](message: CopyText[EmptyTuple])(check: (E, TypedDb[Any]) => Boolean)(using
      ed: EntityDef[E]
  ): InvariantEntry[E] =
    row[E](Message(message))(check)(using ed)

  /** The same, for a violation message that carries arguments. */
  def row[E](message: Message)(check: (E, TypedDb[Any]) => Boolean)(using
      ed: EntityDef[E]
  ): InvariantEntry[E] =
    def violation(ref: Ref, data: EntityInstance, db: TypedDb[Any]): Option[OperationError] =
      for
        decoded <- ed.decoder.decodeJson(Json.fromFields(data)).toOption
        if !check(decoded, db)
      yield OperationError.Conflict(
        field = None,
        code = FrameworkErrors.InvariantViolation,
        message = message,
        detail = Some(s"entity=${ed.name.value} ref=${ref.value} kind=row")
      )
    InvariantEntry(
      ed,
      List(
        new CompiledInvariant[E](
          kind = "row",
          checkKeys = (keys, db) =>
            keys.iterator
              .flatMap(_.asString.map(Ref(_)))
              .flatMap(ref => rowsOf(ed, db).get(ref).flatMap(violation(ref, _, db)))
              .nextOption(),
          checkAll = db =>
            rowsOf(ed, db).iterator.flatMap((ref, data) => violation(ref, data, db)).nextOption(),
          grouping = None,
          parentTrigger = None,
          rowDeps = Nil,
          recheckAllOn = Set.empty,
          message = None
        )
      )
    )

  /** Diamond ref-coherence: `child`'s parent (via `via`) must agree with the row's own `mustEqual`
    * ref. Canonical shape: `Invariant.sameParent[Guest, Table](_.tableId, via = _.weddingId,
    * mustEqual = _.weddingId)` — a guest's table must belong to the guest's wedding. Re-checks on
    * writes to either side automatically.
    */
  inline def sameParent[E, P, G](
      inline child: E => Option[RefTo[P]],
      via: P => RefTo[G],
      mustEqual: E => RefTo[G]
  )(using ed: EntityDef[E], pd: EntityDef[P]): InvariantEntry[E] =
    sameParentThrough(SelectedField.nameOf(child), child, via, mustEqual)

  /** `sameParent` for a required child ref (`task.columnId: RefTo[Column]`). */
  @targetName("sameParentRequired")
  inline def sameParent[E, P, G](
      inline child: E => RefTo[P],
      via: P => RefTo[G],
      mustEqual: E => RefTo[G]
  )(using ed: EntityDef[E], pd: EntityDef[P]): InvariantEntry[E] =
    sameParentThrough(SelectedField.nameOf(child), e => Some(child(e)), via, mustEqual)

  @publicInBinary private[marcel] def sameParentThrough[E, P, G](
      childField: Option[String],
      child: E => Option[RefTo[P]],
      via: P => RefTo[G],
      mustEqual: E => RefTo[G]
  )(using ed: EntityDef[E], pd: EntityDef[P]): InvariantEntry[E] =
    val defaultMsg = Message(
      FrameworkCopy.invariantSameParentMismatch,
      "entity" -> ed.name.value,
      "parent" -> pd.name.value
    )
    row[E](defaultMsg) { (e, db) =>
      child(e).forall { pref =>
        db.view[P](using pd).find(pref).forall(p => via(p) == mustEqual(e))
      }
    }.dependsOnRefs(pd.name, childField, child(_).toList.map(_.toRef))

  /** No invariants for this entity — the explicit opt-out `Invariants.exhaustive` requires. */
  def none[E](using ed: EntityDef[E]): InvariantEntry[E] = InvariantEntry(ed, Nil)

  final class CountPartial[E] private[marcel] (ed: EntityDef[E]):
    def apply[K](groupBy: E => K)(using gk: GroupKey[K]): AggregateBuilder[E, gk.B] =
      AggregateBuilder.make(ed, groupBy, gk, kind = "count", measure = _ => 1L)

  final class SumPartial[E] private[marcel] (ed: EntityDef[E]):
    def apply[K](groupBy: E => K, of: E => Long)(using gk: GroupKey[K]): AggregateBuilder[E, gk.B] =
      AggregateBuilder.make(ed, groupBy, gk, kind = "sum", measure = of)

  final class NoOverlapPartial[E] private[marcel] (ed: EntityDef[E]):
    def apply[K](key: E => K)(using gk: GroupKey[K]): NoOverlapBuilder[E] =
      new NoOverlapBuilder[E](ed, e => gk.encode(key(e)), _ => true)

/** Which way an aggregate bound points. It picks the WHOLE framework sentence instead of being
  * interpolated into one: an English "at most" spliced into a translated template would hand the
  * reader half a sentence in the wrong language.
  */
private[marcel] enum AggregateBound:
  case AtMost
  case AtLeast

  private[marcel] def message(
      entity: EntityName,
      limit: Long,
      parent: Option[EntityName],
      measured: Long
  ): Message = parent match
    case Some(group) =>
      Message(
        perParent,
        "entity" -> entity.value,
        "limit" -> limit,
        "group" -> group.value,
        "measured" -> measured
      )
    case None =>
      Message(perValueGroup, "entity" -> entity.value, "limit" -> limit, "measured" -> measured)

  private def perParent: CopyText["entity" *: "limit" *: "group" *: "measured" *: EmptyTuple] =
    this match
      case AtMost => FrameworkCopy.invariantAtMostExceeded
      case AtLeast => FrameworkCopy.invariantAtLeastNotMet

  private def perValueGroup: CopyText["entity" *: "limit" *: "measured" *: EmptyTuple] =
    this match
      case AtMost => FrameworkCopy.invariantAtMostExceededPerValueGroup
      case AtLeast => FrameworkCopy.invariantAtLeastNotMetPerValueGroup

/** Aggregate (count/sum) under construction: optionally narrow with `.where`, then close with a
  * bound. Constant bounds (`atMost(10)`) and dynamic bounds (`atMost((parent, db) => ...)`) are
  * both supported; dynamic bounds on ref-keyed groups receive the hydrated parent row.
  */
final class AggregateBuilder[E, B] private (
    ed: EntityDef[E],
    keyOf: E => Option[Json],
    hydrate: (Json, RawDb) => Option[B],
    parent: Option[EntityName],
    kind: String,
    measure: E => Long,
    pred: E => Boolean
):
  def where(p: E => Boolean): AggregateBuilder[E, B] =
    new AggregateBuilder(ed, keyOf, hydrate, parent, kind, measure, p)

  def atMost(limit: Long): AggregateEntry[E, B] =
    close(AggregateBound.AtMost, (m, lim) => m > lim, (_, _) => Some(limit))

  def atMost(limit: (B, TypedDb[Any]) => Long): AggregateEntry[E, B] =
    close(AggregateBound.AtMost, (m, lim) => m > lim, dynamicLimit(limit))

  def atLeast(limit: Long): AggregateEntry[E, B] =
    close(AggregateBound.AtLeast, (m, lim) => m < lim, (_, _) => Some(limit))

  def atLeast(limit: (B, TypedDb[Any]) => Long): AggregateEntry[E, B] =
    close(AggregateBound.AtLeast, (m, lim) => m < lim, dynamicLimit(limit))

  private def dynamicLimit(
      limit: (B, TypedDb[Any]) => Long
  ): (Json, TypedDb[Any]) => Option[Long] =
    (key, db) => hydrate(key, db.rawDb).map(b => limit(b, db))

  private def close(
      bound: AggregateBound,
      violates: (Long, Long) => Boolean,
      limitFor: (Json, TypedDb[Any]) => Option[Long]
  ): AggregateEntry[E, B] =
    val grouping = RowGrouping.Measured(
      ed.name,
      decodedMembership(ed, keyOf)(row => Option.when(pred(row))(measure(row)))
    )
    def isParentLive(key: Json, db: TypedDb[Any]) =
      parent.isEmpty || hydrate(key, db.rawDb).isDefined
    def check(
        rows: GroupedRows[Long],
        keys: Set[Json],
        db: TypedDb[Any],
        messageOf: Option[AggregateViolation[B] => Message]
    ) =
      val measures = rows.contributions(keys)
      val violations =
        for
          key <- keys.iterator
          limit <- limitFor(key, db)
          total = measures(key).map(_.sum)
          if total.fold(_ => true, violates(_, limit)) && isParentLive(key, db)
          measured = total.get
          // A key that does not decode still refuses, with the generated message.
          ownMessage = messageOf.flatMap(message =>
            hydrate(key, db.rawDb).map(group => message(AggregateViolation(group, limit, measured)))
          )
        yield OperationError.Conflict(
          field = None,
          code = FrameworkErrors.InvariantViolation,
          message = ownMessage.getOrElse(bound.message(ed.name, limit, parent, measured)),
          detail = Some(
            s"entity=${ed.name.value} key=${key.noSpaces} kind=$kind " +
              s"measured=$measured limit=$limit"
          )
        )
      violations.nextOption()
    def checks(messageOf: Option[AggregateViolation[B] => Message]) = AggregateChecks(
      ofKeys = (keys, db) => check(groupedRows(ed, db, grouping), keys, db, messageOf),
      ofAll = db =>
        val rows = groupedRows(ed, db, grouping)
        check(rows, rows.groups, db, messageOf)
    )
    val generated = checks(None)
    new AggregateEntry(
      ed,
      List(
        new CompiledInvariant[E](
          kind = kind,
          checkKeys = generated.ofKeys,
          checkAll = generated.ofAll,
          grouping = Some(grouping),
          parentTrigger = parent,
          rowDeps = Nil,
          recheckAllOn = Set.empty,
          message = None
        )
      ),
      checks
    )

private def rowsOf(ed: EntityDef[?], db: TypedDb[Any]): Map[Ref, EntityInstance] =
  db.rawDb.getOrElse(ed.name, Map.empty)

private def groupedRows[A](ed: EntityDef[?], db: TypedDb[Any], grouping: RowGrouping[A]) =
  EntityRows.grouped(rowsOf(ed, db), grouping)

private def decodedMembership[E, A](ed: EntityDef[E], keyOf: E => Option[Json])(
    contributionOf: E => Option[A]
)(data: EntityInstance): Option[RowMembership[A]] =
  AppCodeFailure.contained(
    for
      row <- ed.decoder.decodeJson(Json.fromFields(data)).toOption
      key <- keyOf(row)
    yield RowMembership(key, AppCodeFailure.contained(contributionOf(row)))
  )

object AggregateBuilder:
  private[marcel] def make[E, K](
      ed: EntityDef[E],
      groupBy: E => K,
      gk: GroupKey[K],
      kind: String,
      measure: E => Long
  ): AggregateBuilder[E, gk.B] =
    new AggregateBuilder[E, gk.B](
      ed,
      e => gk.encode(groupBy(e)),
      gk.hydrate,
      gk.parent,
      kind,
      measure,
      _ => true
    )

/** Exclusion constraint under construction: optionally narrow with `.where`, then close with
  * `.range(...)`.
  */
final class NoOverlapBuilder[E] private[marcel] (
    ed: EntityDef[E],
    keyOf: E => Option[Json],
    pred: E => Boolean
):
  def where(p: E => Boolean): NoOverlapBuilder[E] =
    new NoOverlapBuilder(ed, keyOf, p)

  /** Date intervals conflict when they share a calendar day. */
  @targetName("rangeDates")
  def range(intervalOf: E => DateInterval): InvariantEntry[E] =
    range(e => intervalOf(e).toInterval)

  def range(intervalOf: E => DateTimeInterval): InvariantEntry[E] =
    val grouping = RowGrouping.Timed(
      ed.name,
      decodedMembership(ed, keyOf)(row => Option.when(pred(row))(intervalOf(row)))
    )
    def check(rows: GroupedRows[DateTimeInterval], keys: Set[Json]) =
      val periods = rows.contributions(keys)
      val overlaps =
        for
          key <- keys.iterator
          sorted = periods(key).get.sorted
          (first, second) <- sorted.iterator.zip(sorted.iterator.drop(1))
          if first.overlaps(second)
        yield OperationError.Conflict(
          field = None,
          code = FrameworkErrors.InvariantViolation,
          message = Message(FrameworkCopy.invariantOverlappingRanges, "entity" -> ed.name.value),
          detail = Some(
            s"entity=${ed.name.value} key=${key.noSpaces} kind=noOverlap " +
              s"ranges=[${first.start.toEpochMilli},${first.end.toEpochMilli}) and " +
              s"[${second.start.toEpochMilli},...)"
          )
        )
      overlaps.nextOption()
    InvariantEntry(
      ed,
      List(
        new CompiledInvariant[E](
          kind = "noOverlap",
          checkKeys = (keys, db) => check(groupedRows(ed, db, grouping), keys),
          checkAll = db =>
            val rows = groupedRows(ed, db, grouping)
            // The periods of all groups at once could take the memory of the whole table.
            rows.groups.grouped(GroupsPerRead).flatMap(check(rows, _)).nextOption()
          ,
          grouping = Some(grouping),
          parentTrigger = None,
          rowDeps = Nil,
          recheckAllOn = Set.empty,
          message = None
        )
      )
    )

private val GroupsPerRead = 500

object Invariants:

  /** Declare every app entity's invariants, exhaustively. Missing an entity is a compile error;
    * `Invariant.none[E]` is the explicit opt-out. Multiple entries for the same entity are fine
    * (two limits on `Task`); `none` must be the entity's only entry.
    */
  inline def exhaustive[S](inline entries: InvariantEntry[?]*): InvariantSet =
    ${ InvariantsMacro.exhaustiveImpl[S]('entries) }

  /** Escape hatch for tests — no exhaustiveness check. */
  def unsafe(entries: InvariantEntry[?]*): InvariantSet = new InvariantSet(entries.toList)

  @publicInBinary private[marcel] def checked(entries: InvariantEntry[?]*): InvariantSet =
    new InvariantSet(entries.toList)

  @publicInBinary private[marcel] def checkedIn(definedIn: Class[?], name: String)(
      entries: InvariantEntry[?]*
  ): InvariantSet =
    new InvariantSet(entries.toList, Some(InvariantSet.Definition(definedIn, name)))

  /** Evaluate the batch against the declared invariants: fold events into the post-batch state,
    * collect touched groups (directly written rows, parent-trigger rows, declared dependencies),
    * and re-check only those. Runs inside the writer lock after structural + uniqueness checks —
    * see `WriteValidation.validateAll`.
    */
  def validate(
      set: InvariantSet,
      defs: Map[EntityName, EntityDef[?]],
      before: TypedDb[Any],
      events: List[Event]
  ): Either[OperationError, Unit] =
    if set.isEmpty || events.isEmpty then Right(())
    else
      val beforeRows = before.rawDb
      var st = beforeRows
      val touchedB = List.newBuilder[(EntityName, Ref, Option[EntityInstance])]
      events.foreach { ev =>
        ev match
          case Event.EntityCreated(_, entity, ref, _, _) =>
            touchedB += ((entity, ref, st.getOrElse(entity, Map.empty).get(ref)))
          case Event.FieldUpdated(_, entity, ref, _, _, _) =>
            touchedB += ((entity, ref, st.getOrElse(entity, Map.empty).get(ref)))
          case Event.EntityDeleted(_, entity, ref, _) =>
            touchedB += ((entity, ref, st.getOrElse(entity, Map.empty).get(ref)))
          case _ => ()
        st = Projection.applyEvent(st, ev, defs)
      }
      val after = st
      val touched = touchedB.result()
      if touched.isEmpty then Right(())
      else
        val touchedRefs: Map[EntityName, Set[Ref]] =
          touched.groupMapReduce(_._1)(t => Set(t._2))(_ ++ _)
        guarded {
          set.entries.iterator
            .flatMap(_.check(touched, touchedRefs, beforeRows, before.withRows(after)))
            .nextOption()
            .toLeft(())
        }

  /** Boot backstop, mirroring `Uniqueness.validateState`: after replay (and migrations), every
    * group present in the projected state must satisfy newly declared invariants. Violations fail
    * boot loudly — historical data contradicting a declaration needs a migration, not silence.
    */
  def validateState(
      set: InvariantSet,
      db: TypedDb[Any]
  ): Either[OperationError, Unit] =
    if set.isEmpty then Right(())
    else guarded(set.entries.iterator.flatMap(_.checkState(db)).nextOption().toLeft(()))

  /** Invariant declarations are app-authored closures running inside the writer — a throw (a
    * careless `.get`, an unexpected null) must become a deterministic `CommandRejected`, not an
    * unpersisted 500. Handler throws get the same treatment (`HANDLER_THREW`); boot/migration call
    * sites still fail loudly because the returned Left is wrapped in a RuntimeException there.
    */
  private def guarded(
      eval: => Either[OperationError, Unit]
  ): Either[OperationError, Unit] =
    AppCodeFailure.caught(eval) match
      case Right(checked) => checked
      case Left(e) =>
        Left(
          OperationError.Conflict(
            field = None,
            code = FrameworkErrors.InvariantThrew,
            message = Message(FrameworkCopy.invariantThrew),
            detail = Some(s"${e.getClass.getSimpleName}: ${Option(e.getMessage).getOrElse("-")}")
          )
        )

  private[marcel] def asDeclared(inv: CompiledInvariant[?], err: OperationError): OperationError =
    err match
      case violation: OperationError.Conflict =>
        violation.copy(
          code = inv.code.getOrElse(violation.code),
          message = inv.message.getOrElse(violation.message)
        )
      case _ => err
