package marcel.policy

import marcel.core.*

/** The writes a row admits: any update or delete (`CurrentState`), neither (`ImmutableRecord`), or
  * lifecycle-field updates and deletes from a deletable state (`LifecycleRecord`).
  */
enum RecordKind:
  case CurrentState, ImmutableRecord, LifecycleRecord

/** One direct value copied from a referenced row into a record at creation time. */
final case class CapturedField(source: String, target: String)

enum RecordReferenceMode:
  case Identity, Capture

/** Semantics of a record's reference. Any record kind may hold an `Identity` reference; only
  * immutable and lifecycle records may `Capture` fields.
  */
final case class RecordReferencePolicy(
    field: String,
    mode: RecordReferenceMode,
    capturedFields: List[CapturedField] = Nil,
    onDelete: OnDeleteRule = OnDeleteRule.Restrict
)

/** Immutable fact required in the same transaction as a lifecycle transition. */
final case class TransitionFactPolicy(
    transition: String,
    entity: EntityName,
    subjectField: String,
    fromField: Option[String] = None,
    toField: Option[String] = None
)

/** The record rules the writer enforces for one entity. */
final case class EntityRecordPolicy(
    entity: EntityName,
    kind: RecordKind,
    durable: Boolean = true,
    lifecycleField: Option[String] = None,
    deletableFrom: Set[String] = Set.empty,
    references: List[RecordReferencePolicy] = Nil,
    transitionFacts: List[TransitionFactPolicy] = Nil
)

object EntityRecordPolicy:
  def currentState(entity: EntityName, durable: Boolean = true): EntityRecordPolicy =
    EntityRecordPolicy(entity, RecordKind.CurrentState, durable = durable)

/** Record policies by entity. A `complete` registry holds exactly one policy per Schema entity,
  * plus those of its `pending` entities, or `applyTo` fails.
  */
final case class EntityPolicyRegistry(
    policies: Map[EntityName, EntityRecordPolicy],
    complete: Boolean = false,
    pending: Set[EntityName] = Set.empty
):
  /** Entities the scaffold may leave outside `Schema`. */
  def withPending(entities: Set[EntityName]): EntityPolicyRegistry =
    val unknownPending = entities -- policies.keySet
    require(
      unknownPending.isEmpty,
      s"pending entities without a policy: ${unknownPending.toList.map(_.value).sorted.mkString(", ")}"
    )
    copy(pending = entities)

  def applyTo(defs: List[EntityDef[?]]): List[EntityDef[?]] =
    val schemaNames = defs.iterator.map(_.name).toSet
    val pendingOutsideSchema = pending -- schemaNames
    if complete then
      val missing = schemaNames -- policies.keySet
      val unknown = policies.keySet -- schemaNames -- pendingOutsideSchema
      require(
        missing.isEmpty && unknown.isEmpty,
        List(
          Option.when(missing.nonEmpty)(
            s"missing record policies: ${missing.toList.map(_.value).sorted.mkString(", ")}"
          ),
          Option.when(unknown.nonEmpty)(
            s"record policies for unknown entities: ${unknown.toList.map(_.value).sorted.mkString(", ")}"
          )
        ).flatten.mkString("; ")
      )
    defs.map { definition =>
      policies.get(definition.name) match
        case Some(policy) =>
          definition.withRecordPolicy(
            withoutReferencesToPendingEntities(policy, definition, pendingOutsideSchema)
          )
        case None => definition
    }

  private def withoutReferencesToPendingEntities(
      policy: EntityRecordPolicy,
      definition: EntityDef[?],
      pendingOutsideSchema: Set[EntityName]
  ): EntityRecordPolicy =
    def targetsPendingEntity(reference: RecordReferencePolicy): Boolean =
      definition.fields.get(reference.field) match
        case Some(FieldDef.Ref(_, target, _)) => pendingOutsideSchema.contains(target)
        case _ => false
    policy.copy(
      references = policy.references.filterNot(targetsPendingEntity),
      transitionFacts =
        policy.transitionFacts.filterNot(fact => pendingOutsideSchema.contains(fact.entity))
    )

object EntityPolicyRegistry:
  val empty: EntityPolicyRegistry = EntityPolicyRegistry(Map.empty)

  def of(values: EntityRecordPolicy*): EntityPolicyRegistry =
    val duplicate = values.groupBy(_.entity).collectFirst { case (name, xs) if xs.size > 1 => name }
    require(
      duplicate.isEmpty,
      s"duplicate entity policy for ${duplicate.map(_.value).getOrElse("")}"
    )
    EntityPolicyRegistry(values.map(value => value.entity -> value).toMap, complete = true)

  given default: EntityPolicyRegistry = empty
