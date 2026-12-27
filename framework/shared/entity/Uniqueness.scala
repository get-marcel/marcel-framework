package marcel.entity

import marcel.core.*
import marcel.forms.*
import marcel.read.IndexedRows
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
  *   - In-batch duplicates are caught because we apply each event before checking the next.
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
      .foldLeft[Either[OperationError, RawDb]](Right(state)) { (accE, ev) =>
        accE.flatMap { acc =>
          checkEvent(defs, acc, ev).map(_ => Projection.applyEvent(acc, ev, defs))
        }
      }
      .map(_ => ())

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
    val seen = scala.collection.mutable.Map.empty[List[Json], Ref]
    val firstDup: Option[(Ref, Ref, List[Json])] =
      instances.iterator
        .flatMap { case (ref, data) =>
          keyValues(ed, key, data) match
            case None => Iterator.empty
            case Some(tuple) =>
              seen.get(tuple) match
                case Some(other) => Iterator.single((other, ref, tuple))
                case None =>
                  seen.update(tuple, ref)
                  Iterator.empty
        }
        .nextOption()
    firstDup match
      case None => Right(())
      case Some((a, b, tuple)) =>
        Left(conflict(ed.name, key, tuple, a, Some(b)))

  private def checkEvent(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      ev: Event
  ): Either[OperationError, Unit] = ev match
    case Event.EntityCreated(_, entity, ref, data, _) =>
      defs.get(entity) match
        case Some(ed) if ed.uniqueness.nonEmpty =>
          checkInstance(ed, state, exceptRef = None, candidateRef = ref, candidate = data)
        case _ => Right(())

    case Event.FieldUpdated(_, entity, ref, patch, _, _) =>
      defs.get(entity) match
        case Some(ed) if ed.uniqueness.nonEmpty =>
          val existing = state.get(entity).flatMap(_.get(ref)).getOrElse(Map.empty[String, Json])
          val merged = existing ++ patch
          checkInstance(ed, state, exceptRef = Some(ref), candidateRef = ref, candidate = merged)
        case _ => Right(())

    case _ => Right(())

  private def checkInstance(
      ed: EntityDef[?],
      state: RawDb,
      exceptRef: Option[Ref],
      candidateRef: Ref,
      candidate: Map[String, Json]
  ): Either[OperationError, Unit] =
    val instances = state.getOrElse(ed.name, Map.empty[Ref, Map[String, Json]])
    ed.uniqueness.foldLeft[Either[OperationError, Unit]](Right(())) { (accE, key) =>
      accE.flatMap(_ => checkKey(ed, key, instances, exceptRef, candidateRef, candidate))
    }

  private def checkKey(
      ed: EntityDef[?],
      key: UniqueKey,
      instances: Map[Ref, Map[String, Json]],
      exceptRef: Option[Ref],
      candidateRef: Ref,
      candidate: Map[String, Json]
  ): Either[OperationError, Unit] =
    keyValues(ed, key, candidate) match
      case None => Right(())
      case Some(candidateTuple) =>
        val conflictRef: Option[Ref] = rowsToCompare(key, instances, candidateTuple).collectFirst {
          case (r, data)
              if !exceptRef.contains(r)
                && r != candidateRef
                && keyValues(ed, key, data).contains(candidateTuple) =>
            r
        }
        conflictRef match
          case None => Right(())
          case Some(other) => Left(conflict(ed.name, key, candidateTuple, other, None))

  private def rowsToCompare(
      key: UniqueKey,
      instances: Map[Ref, EntityInstance],
      values: List[Json]
  ): Iterable[(Ref, EntityInstance)] = instances match
    case indexed: IndexedRows => indexed.holding(key, values)
    case scanned => scanned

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

  /** The values `data` holds for `key`, folded to what the key compares; None when one is absent.
    */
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
