package marcel.entity

import marcel.core.*
import marcel.policy.RowKey
import marcel.read.{EntityRows, StoredField}
import marcel.write.*

import io.circe.Json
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
  *     values do not appear to conflict with themselves.
  *   - What gets checked is the row that the event leaves, with the defaults of its fields.
  *   - On `EntityDeleted`, the value is freed for reuse later in the same batch — handled by
  *     folding events into state via `Projection.applyEvent`.
  *   - In-batch duplicates are caught because we apply each event before checking the next.
  *   - Fields compare by the value the app reads, in its encoded form: `09:30` collides with
  *     `09:30:00`, and `Bob@x.com` with `bob@x.com` in an `Email`. A record that does not decode is
  *     compared as it was written.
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
      )((checked, event) => checked.flatMap(_.checking(defs, event)))
      .map(_ => ())

  // A ref found here may be stale, so its row must be tested in `currentState`.
  private final case class CheckedBatch(
      stateBeforeBatch: RawDb,
      currentState: RawDb,
      writtenRefs: Map[UniqueKeyValues, Set[Ref]]
  ):
    def checking(
        defs: Map[EntityName, EntityDef[?]],
        event: Event
    ): Either[OperationError, CheckedBatch] =
      val projected = copy(currentState = Projection.applyEvent(currentState, event, defs))
      val written = Projection.changedRows(event).flatMap(projected.keysOf(defs, _))
      written.iterator
        .flatMap((definition, held, ref) =>
          projected.otherHolder(definition, held, ref).map(conflict(held, _, None))
        )
        .nextOption()
        .toLeft(projected.copy(writtenRefs = written.foldLeft(writtenRefs) {
          case (refs, (_, held, ref)) =>
            refs.updated(held, refs.getOrElse(held, Set.empty) + ref)
        }))

    private def keysOf(
        defs: Map[EntityName, EntityDef[?]],
        written: RowKey
    ): List[(EntityDef[?], UniqueKeyValues, Ref)] =
      for
        definition <- defs.get(written.entity).filter(_.uniqueness.nonEmpty).toList
        instance <- row(written.entity, written.ref).toList
        record = comparable(definition, instance)
        key <- definition.uniqueness
        values <- valuesIn(key, record)
      yield (definition, UniqueKeyValues(written.entity, key, values), written.ref)

    private def row(entity: EntityName, ref: Ref): Option[EntityInstance] =
      currentState.get(entity).flatMap(_.get(ref))

    private def otherHolder(
        definition: EntityDef[?],
        held: UniqueKeyValues,
        writtenRef: Ref
    ): Option[Ref] =
      val olderRefs = EntityRows
        .candidates(stateBeforeBatch.getOrElse(held.entity, Map.empty), held.key, held.values)
        .iterator
        .map(_._1)
      val holds = holderTest(definition, held)
      (olderRefs ++ writtenRefs.getOrElse(held, Set.empty))
        .find(ref => ref != writtenRef && row(held.entity, ref).exists(holds))

  // Decodes the whole record only of a row that may hold the values.
  private def holderTest(
      definition: EntityDef[?],
      held: UniqueKeyValues
  ): EntityInstance => Boolean =
    val (key, wanted) = (held.key, Some(held.values))
    val keyAlone = StoredField.partialDefinition(definition, key.fields)
    row =>
      val written = row.filter((name, _) => key.fields.contains(name))
      (valuesIn(key, written) == wanted || keyAlone.forall(keyValues(_, key, written) == wanted)) &&
      keyValues(definition, key, row) == wanted

  private final case class UniqueKeyValues(
      entity: EntityName,
      key: UniqueKey,
      values: List[Json]
  )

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
        conflict(UniqueKeyValues(ed.name, key, shared), first, Some(second))
      )

  private def conflict(
      held: UniqueKeyValues,
      conflictsWith: Ref,
      alsoConflicting: Option[Ref]
  ): OperationError =
    val key = held.key
    val keyDesc = key.fields.mkString(", ")
    val valDesc = held.values.map(_.noSpaces).mkString(", ")
    val fieldHint = if key.fields.size == 1 then Some(key.fields.head) else None
    val msg =
      if key.fields.size == 1 then
        Message(FrameworkCopy.fieldAlreadyTaken, "field" -> key.fields.head)
      else Message(FrameworkCopy.keyAlreadyTaken, "fields" -> keyDesc)
    val detailBase =
      s"entity=${held.entity.value} key=($keyDesc) values=($valDesc) " +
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
      data: EntityInstance
  ): Option[List[Json]] = valuesIn(key, comparable(ed, data))

  /** Whether two records agree on every field of `key`, empty fields included. */
  private[marcel] def holdSameKey(
      ed: EntityDef[?],
      key: UniqueKey,
      left: EntityInstance,
      right: EntityInstance
  ): Boolean =
    def parts(data: EntityInstance): List[Option[Json]] =
      val record = comparable(ed, data)
      key.fields.toList.map(record.get(_).filterNot(_.isNull).map(normalize(key, _)))
    val held = parts(left)
    held.exists(_.isDefined) && held == parts(right)

  /** False only when `writes` never held one of the key values of `row`. */
  private[marcel] def mayHaveHeldKey(
      key: UniqueKey,
      writes: List[Map[String, Json]],
      row: EntityInstance
  ): Boolean =
    key.fields.forall { field =>
      val written = writes.flatMap(_.get(field))
      val held = row.getOrElse(field, Json.Null)
      written.isEmpty || held.isNull ||
      written.exists(normalize(key, _) == normalize(key, held))
    }

  private def comparable(ed: EntityDef[?], data: EntityInstance): EntityInstance =
    StoredField.allOf(ed, data).fold(_ => data, _.view.mapValues(_.json).toMap)

  /** [[keyValues]] of a `record` that has the encoded form of its decoded values, or that does not
    * decode.
    */
  private[marcel] def valuesIn(key: UniqueKey, record: EntityInstance): Option[List[Json]] =
    key.fields.foldRight[Option[List[Json]]](Some(Nil)) { (f, accO) =>
      accO.flatMap { acc =>
        record.get(f) match
          case None => None
          case Some(j) if j.isNull => None
          case Some(j) => Some(normalize(key, j) :: acc)
      }
    }

  /** For `normalized` keys, fold string values (trim + lowercase) so casing/whitespace variants
    * collide. Non-strings are compared raw — numbers and booleans have no casing to fold.
    * `Locale.ROOT` keeps the fold host-locale-independent (Turkish dotless-i would otherwise make
    * the same log collide differently on different machines).
    */
  private def normalize(key: UniqueKey, j: Json): Json =
    if !key.normalized then j
    else j.asString.fold(j)(s => Json.fromString(s.trim.toLowerCase(java.util.Locale.ROOT)))
