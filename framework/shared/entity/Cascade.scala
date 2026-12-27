package marcel.entity

import marcel.core.*
import marcel.read.IndexedRows
import marcel.write.*

import cats.data.NonEmptyList
import io.circe.Json
import marcel.i18n.{FrameworkCopy, Message}

/** Cascade-on-delete enforcement. Pure, cross-platform.
  *
  * Runs in the write path (just before structural/uniqueness validation) on the events the
  * handler/migration/direct-append produced. For every `EntityDeleted` event in the batch, looks up
  * referrers via the reverse-ref index and either expands the batch (Cascade / Nullify) or rejects
  * it (Restrict).
  *
  * The expansion is persisted as part of the same batch — replay never re-runs cascade, so the
  * policy is a write-time rule, not a projection rule. Changing `OnDeleteRule` on an existing ref
  * between versions does not affect previously-written batches.
  */
object Cascade:

  /** One ref field pointing at a target entity. The reverse-ref index keys these by the target (the
    * entity that, when deleted, triggers the policy).
    */
  final case class Referrer(
      fromEntity: EntityName,
      fieldName: String,
      onDelete: OnDeleteRule,
      required: Boolean
  )

  /** target entity → list of (fromEntity, fieldName, policy) that reference it. */
  type ReverseRefIndex = Map[EntityName, List[Referrer]]

  /** O(E·F) where E is entity count and F is fields per entity. */
  def buildIndex(defs: Map[EntityName, EntityDef[?]]): ReverseRefIndex =
    // Not Map.collect: a Map would merge two ref fields with the same target.
    defs.values.toList
      .flatMap { d =>
        d.fields.iterator.collect { case (fname, FieldDef.Ref(req, target, policy)) =>
          target -> Referrer(d.name, fname, policy, req)
        }.toList
      }
      .groupMap(_._1)(_._2)

  /** A write that an on-delete rule derives from a delete: `Cascade` derives a `Delete`, and
    * `Nullify` derives a `Nullify` that sets `field` to JSON null.
    */
  enum DerivedWrite:
    case Delete(entity: EntityName, ref: Ref)
    case Nullify(entity: EntityName, ref: Ref, field: String)

    def draft: EventDraft = this match
      case Delete(entity, ref) => EventDraft.EntityDeleted(entity, ref)
      case Nullify(entity, ref, field) =>
        EventDraft.FieldUpdated(entity, ref, Map(field -> Json.Null))

    def toEvent(envelope: EventEnvelope, version: Version): Event = this match
      case Delete(entity, ref) => Event.EntityDeleted(envelope, entity, ref, version)
      case Nullify(entity, ref, field) =>
        Event.FieldUpdated(envelope, entity, ref, Map(field -> Json.Null), version)

  /** The `fromEntity` rows in `referrers` whose `Restrict` ref field `fieldName` blocks deleting
    * `targetRef`.
    */
  final case class RestrictHit(
      target: EntityName,
      targetRef: Ref,
      fromEntity: EntityName,
      fieldName: String,
      referrers: NonEmptyList[Ref]
  ):
    /** A `REFS_EXIST` refusal whose detail lists at most five referrer refs. */
    def toOperationError: OperationError =
      val sampleSize = 5
      val sample = referrers.toList.take(sampleSize).map(_.value).mkString(", ")
      val more =
        if referrers.length > sampleSize then s" (+${referrers.length - sampleSize} more)" else ""
      val detail =
        s"${fromEntity.value}.$fieldName refs ${target.value}/${targetRef.value} " +
          s"from: [$sample]$more"
      OperationError.Reference(
        entity = target,
        ref = targetRef,
        code = FrameworkErrors.RefsExist,
        message = Message.plural(
          referrers.length,
          FrameworkCopy.refsExist,
          "entity" -> target.value,
          "ref" -> targetRef.value,
          "referrer" -> fromEntity.value,
          "field" -> fieldName
        ),
        detail = Some(detail)
      )

  /** The writes the deletes in `events` derive, breadth first, or the first `Restrict` hit.
    * Referrers are read from `preBatchState` with `events` and each earlier derived write applied,
    * so a referrer that `events` re-points elsewhere or an earlier derived delete removed is left
    * alone, and a delete already in `events` is never derived again.
    */
  def derive(
      defs: Map[EntityName, EntityDef[?]],
      refIndex: ReverseRefIndex,
      preBatchState: RawDb,
      events: List[Event]
  ): Either[RestrictHit, List[DerivedWrite]] =
    val afterBatch: RawDb = events.foldLeft(preBatchState)(Projection.applyEvent(_, _, defs))
    val initialDeletes: List[(EntityName, Ref)] = events.collect {
      case Event.EntityDeleted(_, entity, ref, _) => (entity, ref)
    }
    deriveLoop(
      refIndex,
      afterBatch,
      visited = initialDeletes.toSet,
      queue = initialDeletes,
      acc = Nil
    ).map(_.reverse)

  /** `events` followed by the writes `derive` returns, each turned into an event by `stamp` with
    * its position among the derived writes, counting from 0.
    */
  def expand(
      defs: Map[EntityName, EntityDef[?]],
      refIndex: ReverseRefIndex,
      preBatchState: RawDb,
      events: List[Event]
  )(stamp: (DerivedWrite, Int) => Event): Either[RestrictHit, List[Event]] =
    derive(defs, refIndex, preBatchState, events)
      .map(writes => events ++ writes.zipWithIndex.map(stamp.tupled))

  @scala.annotation.tailrec
  private def deriveLoop(
      refIndex: ReverseRefIndex,
      state: RawDb,
      visited: Set[(EntityName, Ref)],
      queue: List[(EntityName, Ref)],
      acc: List[DerivedWrite]
  ): Either[RestrictHit, List[DerivedWrite]] = queue match
    case Nil => Right(acc)
    case (target, ref) :: rest =>
      processReferrers(
        refIndex.getOrElse(target, Nil),
        target,
        ref,
        state,
        visited,
        rest,
        acc
      ) match
        case Left(hit) => Left(hit)
        case Right((nextState, nextVisited, nextQueue, nextAcc)) =>
          deriveLoop(refIndex, nextState, nextVisited, nextQueue, nextAcc)

  private def processReferrers(
      referrers: List[Referrer],
      target: EntityName,
      targetRef: Ref,
      state: RawDb,
      visited: Set[(EntityName, Ref)],
      queue: List[(EntityName, Ref)],
      acc: List[DerivedWrite]
  ): Either[
    RestrictHit,
    (RawDb, Set[(EntityName, Ref)], List[(EntityName, Ref)], List[DerivedWrite])
  ] =
    referrers.foldLeft[Either[
      RestrictHit,
      (RawDb, Set[(EntityName, Ref)], List[(EntityName, Ref)], List[DerivedWrite])
    ]](Right((state, visited, queue, acc))) { (accE, referrer) =>
      accE.flatMap { case (st, vis, q, ac) =>
        NonEmptyList.fromList(
          findReferrers(st, referrer.fromEntity, referrer.fieldName, targetRef)
        ) match
          case None => Right((st, vis, q, ac))
          case Some(matchingRefs) =>
            referrer.onDelete match
              case OnDeleteRule.Restrict =>
                Left(
                  RestrictHit(
                    target,
                    targetRef,
                    referrer.fromEntity,
                    referrer.fieldName,
                    matchingRefs
                  )
                )

              case OnDeleteRule.Cascade =>
                val (newSt, newVis, newQ, newAc) = matchingRefs.foldLeft((st, vis, q, ac)) {
                  case ((s, v, qq, a), refOfFrom) =>
                    val key = (referrer.fromEntity, refOfFrom)
                    if v.contains(key) then (s, v, qq, a)
                    else
                      (
                        applyDelete(s, referrer.fromEntity, refOfFrom),
                        v + key,
                        qq :+ key,
                        DerivedWrite.Delete(referrer.fromEntity, refOfFrom) :: a
                      )
                }
                Right((newSt, newVis, newQ, newAc))

              case OnDeleteRule.Nullify =>
                val (newSt, newAc) = matchingRefs.foldLeft((st, ac)) { case ((s, a), refOfFrom) =>
                  (
                    applyNullify(s, referrer.fromEntity, refOfFrom, referrer.fieldName),
                    DerivedWrite.Nullify(referrer.fromEntity, refOfFrom, referrer.fieldName) :: a
                  )
                }
                Right((newSt, vis, q, newAc))
      }
    }

  /** Find every ref in `state[fromEntity]` whose `fieldName` value equals `targetRef`. JSON-null
    * and absent fields are skipped (they're optional refs that don't point anywhere).
    */
  private def findReferrers(
      state: RawDb,
      fromEntity: EntityName,
      fieldName: String,
      targetRef: Ref
  ): List[Ref] =
    state.get(fromEntity) match
      case None => Nil
      case Some(indexed: IndexedRows) => indexed.referencing(fieldName, targetRef).map(_._1)
      case Some(instances) =>
        instances.iterator.collect {
          case (ref, inst) if inst.get(fieldName).flatMap(_.asString).contains(targetRef.value) =>
            ref
        }.toList

  private def applyDelete(state: RawDb, entity: EntityName, ref: Ref): RawDb =
    state.get(entity) match
      case None => state
      case Some(inst) => state.updated(entity, inst.removed(ref))

  private def applyNullify(state: RawDb, entity: EntityName, ref: Ref, field: String): RawDb =
    state.get(entity) match
      case None => state
      case Some(inst) =>
        inst.get(ref) match
          case None => state
          case Some(current) =>
            state.updated(entity, inst.updated(ref, current.updated(field, Json.Null)))
