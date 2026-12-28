package marcel.entity

import marcel.core.*
import marcel.forms.*
import marcel.read.EntityRows
import marcel.values.*
import marcel.write.*

import io.circe.Json
import io.circe.syntax.*
import java.time.{LocalTime, YearMonth}
import marcel.i18n.{FrameworkCopy, Message}

/** Pure cross-platform validator for `EntityDef.uniqueness` constraints.
  *
  * Folds events into a running state (same shape as `Writer.validateBatch`) and checks every
  * `UniqueKey` declared on the affected entity against the projected state.
  *
  * Semantics:
  *   - Postgres-default null handling: rows where any field of the key is missing or `Json.Null`
  *     are skipped from the conflict-set, so multiple "absent" rows never collide.
  *   - On `FieldUpdated`, the entity being updated is excluded from the conflict-set so unchanged
  *     values do not appear to conflict with themselves. The merged instance (existing data ⊕
  *     patch) is what gets checked.
  *   - On `EntityDeleted`, the value is freed for reuse later in the same batch — handled by
  *     folding events into state via `Projection.applyEvent`.
  *   - In-batch duplicates are caught because we apply each event before checking the next. A row
  *     written by the batch is found by its key values, never by a visit of the whole batch.
  *   - `LocalTime`, `YearMonth` and `YearWeek` fields compare by decoded value: `09:30` collides
  *     with `09:30:00`.
  *
  * Returned error is a `OperationError.Conflict` — user-facing. The runtime persists it as a
  * `CommandRejected` event mirroring the handler-rejection path.
  */
object Uniqueness:

  def validate(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event]
  ): Either[OperationError, Unit] =
    events
      .foldLeft[Either[OperationError, CheckedBatch]](
        Right(CheckedBatch(state, state, Map.empty))
      ) { (accE, ev) =>
        accE.flatMap(checked => checkEvent(defs, checked, ev).map(_ => checked.advance(defs, ev)))
      }
      .map(_ => ())

  /** The rows a key value may be held by: `before` finds those older than the batch, and
    * `writtenRefs` those the batch wrote. Either may name a row that `current` has since changed.
    */
  private final case class CheckedBatch(
      before: RawDb,
      current: RawDb,
      writtenRefs: Map[KeyValue, Set[Ref]]
  ):
    def row(entity: EntityName, ref: Ref): Option[EntityInstance] =
      current.get(entity).flatMap(_.get(ref))

    def holder(ed: EntityDef[?], keyValue: KeyValue, except: Ref): Option[Ref] =
      def holds(row: EntityInstance): Boolean =
        keyValues(ed, keyValue.key, row).contains(keyValue.values)
      val olderRefs = EntityRows
        .candidates(before.getOrElse(ed.name, Map.empty), keyValue.key, keyValue.values)
        .iterator
        .collect { case (ref, row) if holds(row) => ref }
      (olderRefs ++ writtenRefs.getOrElse(keyValue, Set.empty))
        .find(ref => ref != except && row(ed.name, ref).exists(holds))

    def advance(defs: Map[EntityName, EntityDef[?]], event: Event): CheckedBatch =
      val projected = copy(current = Projection.applyEvent(current, event, defs))
      event match
        case Event.EntityCreated(_, entity, ref, _, _) => projected.withWritten(defs, entity, ref)
        case Event.FieldUpdated(_, entity, ref, _, _, _) => projected.withWritten(defs, entity, ref)
        case _ => projected

    private def withWritten(
        defs: Map[EntityName, EntityDef[?]],
        entity: EntityName,
        ref: Ref
    ): CheckedBatch =
      val written = for
        ed <- defs.get(entity).toList
        key <- ed.uniqueness
        instance <- row(entity, ref)
        values <- keyValues(ed, key, instance)
      yield KeyValue(entity, key, values)
      copy(writtenRefs = written.foldLeft(writtenRefs) { (refs, keyValue) =>
        refs.updated(keyValue, refs.getOrElse(keyValue, Set.empty) + ref)
      })

  private final case class KeyValue(entity: EntityName, key: UniqueKey, values: List[Json])

  /** Verify that `state` already satisfies every declared uniqueness constraint. Used at boot after
    * replay to catch newly-declared constraints that don't hold against historical data.
    */
  def validateState(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb
  ): Either[OperationError, Unit] =
    defs.values.foldLeft[Either[OperationError, Unit]](Right(())) { (accE, ed) =>
      accE.flatMap(_ => validateEntityState(ed, state))
    }

  private def validateEntityState(
      ed: EntityDef[?],
      state: RawDb
  ): Either[OperationError, Unit] =
    if ed.uniqueness.isEmpty then Right(())
    else
      val instances = state.getOrElse(ed.name, Map.empty[Ref, Map[String, Json]])
      ed.uniqueness.foldLeft[Either[OperationError, Unit]](Right(())) { (accE, key) =>
        accE.flatMap(_ => scanForDuplicate(ed, key, instances))
      }

  private def scanForDuplicate(
      ed: EntityDef[?],
      key: UniqueKey,
      instances: Map[Ref, Map[String, Json]]
  ): Either[OperationError, Unit] =
    EntityRows
      .sharing(instances, key)(keyValues(ed, key, _))
      .toLeft(())
      .left
      .map((first, second) =>
        val shared = instances.get(first).flatMap(keyValues(ed, key, _)).getOrElse(Nil)
        conflict(ed.name, key, shared, first, Some(second))
      )

  private def checkEvent(
      defs: Map[EntityName, EntityDef[?]],
      checked: CheckedBatch,
      ev: Event
  ): Either[OperationError, Unit] = ev match
    case Event.EntityCreated(_, entity, ref, data, _) =>
      defs.get(entity).fold(Right(()))(checkInstance(_, checked, ref, data))

    case Event.FieldUpdated(_, entity, ref, patch, _, _) =>
      defs.get(entity).filter(_.uniqueness.nonEmpty).fold(Right(())) { ed =>
        checkInstance(ed, checked, ref, checked.row(entity, ref).getOrElse(Map.empty) ++ patch)
      }

    case _ => Right(())

  private def checkInstance(
      ed: EntityDef[?],
      checked: CheckedBatch,
      candidateRef: Ref,
      candidate: EntityInstance
  ): Either[OperationError, Unit] =
    val conflicts = for
      key <- ed.uniqueness.iterator
      values <- keyValues(ed, key, candidate)
      other <- checked.holder(ed, KeyValue(ed.name, key, values), except = candidateRef)
    yield conflict(ed.name, key, values, other, None)
    conflicts.nextOption().toLeft(())

  private def conflict(
      entity: EntityName,
      key: UniqueKey,
      tuple: List[Json],
      conflictsWith: Ref,
      alsoConflicting: Option[Ref]
  ): OperationError =
    val keyDesc = key.fields.mkString(", ")
    val valDesc = tuple.map(_.noSpaces).mkString(", ")
    val fieldHint = if key.fields.size == 1 then Some(key.fields.head) else None
    val msg =
      if key.fields.size == 1 then
        Message(FrameworkCopy.fieldAlreadyTaken, "field" -> key.fields.head)
      else Message(FrameworkCopy.keyAlreadyTaken, "fields" -> keyDesc)
    val detailBase =
      s"entity=${entity.value} key=($keyDesc) values=($valDesc) " +
        s"conflictsWith=${conflictsWith.value}"
    val detail = alsoConflicting match
      case Some(b) => detailBase + s" and ${b.value}"
      case None => detailBase
    OperationError.Conflict(
      field = fieldHint,
      code = FrameworkErrors.UniquenessViolation,
      message = msg,
      detail = Some(detail)
    )

  /** The values of `data` that `key` compares; None when one is absent. */
  private[marcel] def keyValues(
      ed: EntityDef[?],
      key: UniqueKey,
      data: Map[String, Json]
  ): Option[List[Json]] =
    key.fields.foldRight[Option[List[Json]]](Some(Nil)) { (f, accO) =>
      accO.flatMap { acc =>
        data.get(f) match
          case None => None
          case Some(j) if j.isNull => None
          case Some(j) =>
            Some(normalize(key, decodedValue(ed.fieldConstraints.getOrElse(f, Nil), j)) :: acc)
      }
    }

  private def decodedValue(constraints: List[FieldConstraint], value: Json): Json =
    val decoded =
      if constraints.contains(FieldConstraint.LocalTime) then
        value.as[LocalTime].toOption.map(_.asJson)
      else if constraints.contains(FieldConstraint.YearMonth) then
        value.as[YearMonth].toOption.map(_.asJson)
      else if constraints.contains(FieldConstraint.YearWeek) then
        value.as[YearWeek].toOption.map(_.asJson)
      else None
    decoded.getOrElse(value)

  /** For `normalized` keys, fold string values (trim + lowercase) so casing/whitespace variants
    * collide. Non-strings are compared raw — numbers and booleans have no casing to fold.
    * `Locale.ROOT` keeps the fold host-locale-independent (Turkish dotless-i would otherwise make
    * the same log collide differently on different machines).
    */
  private def normalize(key: UniqueKey, j: Json): Json =
    if !key.normalized then j
    else j.asString.fold(j)(s => Json.fromString(s.trim.toLowerCase(java.util.Locale.ROOT)))
