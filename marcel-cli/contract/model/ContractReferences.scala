package marcel.cli.contract.model

import cats.data.{NonEmptyList, NonEmptySet}
import marcel.policy.PermissionScope
import marcel.appaccess.{
  AccessPolicy,
  AdmissionRoles,
  ApprovalAuthority,
  DeclaredAccess,
  EntryPolicy,
  PeopleAuthority,
  PeopleGrants
}
import marcel.cli.report.*

import scala.collection.immutable.SortedSet

import ContractReferences.*

final case class LifecycleEdge(transition: Transition, from: NonEmptyList[EnumValue], to: EnumValue)

/** A captured field at its declared index, with the source and the owner's copy. */
final case class ResolvedCapture(
    capture: CapturedField,
    index: Int,
    sourceField: Field,
    ownerCopyField: Field
)

final case class ResolvedCondition(condition: TemporalCondition, field: Field)

final case class ResolvedOwnerArgument(access: Access.Owner, argument: Argument)

enum ReferenceTarget:
  case App(entity: Entity)
  case System(systemEntity: SystemEntity)

  def id: String = this match
    case App(entity) => entity.id
    case System(systemEntity) => systemEntity.id

  def ref: String = this match
    case App(entity) => entity.ref
    case System(systemEntity) => systemEntity.ref

/** Why a reference from its owner to its target may not capture fields. */
enum CaptureConflict(val code: ContractCode):
  case SystemTarget extends CaptureConflict(ContractCode.SystemReferenceCaptureForbidden)
  case CurrentStateOwner extends CaptureConflict(ContractCode.CurrentStateCaptureForbidden)

object CaptureConflict:
  def of(owner: Entity, target: ReferenceTarget): List[CaptureConflict] =
    val systemTarget = target match
      case ReferenceTarget.System(_) => List(SystemTarget)
      case ReferenceTarget.App(_) => Nil
    systemTarget ++ Option.when(owner.recordKind == RecordKind.CurrentState)(CurrentStateOwner)

/** A document and its resolved references; lookups are total for its nodes. */
final class ContractReferences private (
    val document: ContractDocument,
    private val entities: Map[String, Entity],
    private val enums: Map[String, ContractEnum],
    private val roles: Map[String, Role],
    private val rules: Map[String, Rule],
    private val useCases: Map[String, UseCase],
    private val transitions: Map[TransitionKey, Transition],
    private val states: Map[StateKey, EnumValue]
) extends ShapeReferences:
  def entity(node: EntityNamingNode): Entity = lookup(entities, entityName(node))

  def target(reference: ValueShape.Reference): ReferenceTarget =
    referenceTarget(reference.entity, entities.get).getOrElse(unresolved(reference.entity))

  def targetRef(reference: ValueShape.Reference): String = target(reference).ref

  def enumeration(lifecycle: Lifecycle): ContractEnum = lookup(enums, lifecycle.`enum`)

  def enumeration(enumRef: ValueShape.EnumRef): ContractEnum = lookup(enums, enumRef.`enum`)

  def ownerField(entity: Entity): Option[Field] =
    entity.ownership.map(ownership => field(entity, ownership.ownerField))

  def stateField(entity: Entity, lifecycle: Lifecycle): Field =
    if !entity.lifecycle.contains(lifecycle) then unresolved(s"${entity.id}.lifecycle")
    else field(entity, lifecycle.field)

  def anchorField(node: ContractTemporalRule | Enforcement.MinTimeBefore): Field = node match
    case rule: ContractTemporalRule => field(entity(rule), rule.anchor.field)
    case window: Enforcement.MinTimeBefore => field(entity(window), window.anchor.field)

  def conditionFields(rule: ContractTemporalRule): List[ResolvedCondition] =
    rule.conditions.map(condition =>
      ResolvedCondition(condition, field(entity(rule), condition.field))
    )

  def ownerArgument(operation: UseCase.Operation): Option[ResolvedOwnerArgument] =
    operation.access match
      case owner: Access.Owner =>
        Some(
          ResolvedOwnerArgument(
            owner,
            operation.args
              .find(_.name == owner.argument)
              .getOrElse(unresolved(s"${operation.id}.${owner.argument}"))
          )
        )
      case _ => None

  /** Only the captures the walk checks: allowed, onto an app entity. */
  def captures(owner: Entity, reference: Field): List[ResolvedCapture] =
    if !owner.fields.contains(reference) then unresolved(s"${owner.id}.${reference.name}")
    else
      checkedCaptures(owner, reference, shape => Some(target(shape))).map(checked =>
        ResolvedCapture(
          checked.capture,
          checked.index,
          field(checked.targetEntity, checked.capture.source),
          field(owner, checked.capture.target)
        )
      )

  private def field(entity: Entity, name: String): Field =
    entity.fields.find(_.name == name).getOrElse(unresolved(s"${entity.id}.$name"))

  def initialState(lifecycle: Lifecycle): EnumValue =
    lookup(states, StateKey(lifecycle.`enum`, lifecycle.initial))

  def edges(lifecycle: Lifecycle): List[LifecycleEdge] =
    def state(name: String): EnumValue = lookup(states, StateKey(lifecycle.`enum`, name))
    lifecycle.transitions.map(transition =>
      LifecycleEdge(transition, transition.from.map(state), state(transition.to))
    )

  def rule(visibility: Visibility.Custom): Rule = lookup(rules, visibility.rule)

  /** Only the rules the node lists, not workflow or appliesTo ones. */
  def ownRules(node: UseCase | Transition): List[Rule] = node match
    case useCase: UseCase => useCase.rules.map(lookup(rules, _))
    case transition: Transition => transition.rules.map(lookup(rules, _))

  /** Its own rules first, then the workflow rules that target its id. */
  def attachedRules(transition: Transition): List[Rule] =
    (ownRules(transition) ++ document.allRules.filter(_.enforcement.exists {
      case Enforcement.Workflow(id, _) => id == transition.id
      case _ => false
    })).distinctBy(_.id)

  /** Its own rules first, then the rules whose appliesTo names it. */
  def attachedRules(useCase: UseCase): List[Rule] =
    (ownRules(useCase) ++ document.allRules.filter(_.appliesTo.contains(useCase.id)))
      .distinctBy(_.id)

  def attachedTemporalRules(useCase: UseCase): List[ContractTemporalRule] =
    document.temporalRules.filter(_.appliesTo.toList.contains(useCase.id))

  def governedUseCases(node: Rule | ContractTemporalRule): List[UseCase] = node match
    case rule: Rule => rule.appliesTo.map(lookup(useCases, _))
    case temporalRule: ContractTemporalRule =>
      temporalRule.appliesTo.toList.map(lookup(useCases, _))

  def shownEntities(page: UseCase.Navigation): List[Entity] = page.shows.map(lookup(entities, _))

  def triggeredCommands(page: UseCase.Navigation): List[UseCase.Command] =
    page.triggers.map(lookup(commands, _))

  def usedQueries(page: UseCase.Navigation): List[UseCase.Query] =
    page.uses.map(lookup(queries, _))

  private val commands: Map[String, UseCase.Command] =
    useCases.collect { case (id, command: UseCase.Command) => id -> command }

  private val queries: Map[String, UseCase.Query] =
    useCases.collect { case (id, query: UseCase.Query) => id -> query }

  def transition(effect: Effect.Transition): Transition =
    lookup(transitions, TransitionKey(effect.entity, effect.transition))

  def scopes(access: Access.Scoped): NonEmptyList[String] = access.roles.map(lookup(roles, _).scope)

  def declaredAccess(policy: AccessPolicyDeclaration): DeclaredAccess =
    def permissions(roleIds: List[String]): Set[PermissionScope] =
      roleIds.map(lookup(roles, _).permission).toSet
    def admissionRoles(roleIds: List[String]): AdmissionRoles =
      AdmissionRoles
        .of(permissions(roleIds))
        .fold(
          reserved =>
            val names = reserved.scopes.toNonEmptyList.toList.map(_.value).mkString(", ")
            throw IllegalStateException(s"role scopes $names are framework scopes")
          ,
          identity
        )
    val (entry, approval) = policy.entry match
      case EntryPolicyDeclaration.InviteOnly =>
        (EntryPolicy.InviteOnly, ApprovalAuthority.Undeclared)
      case EntryPolicyDeclaration.OpenSignUp(initialRoles) =>
        (EntryPolicy.OpenSignUp(admissionRoles(initialRoles)), ApprovalAuthority.Undeclared)
      case EntryPolicyDeclaration.ApprovalRequired(initialRoles, approvers) =>
        val approval = NonEmptySet
          .fromSet(SortedSet.from(permissions(approvers)))
          .fold(ApprovalAuthority.Undeclared)(ApprovalAuthority.DeclaredFor(_))
        (EntryPolicy.ApprovalRequired(admissionRoles(initialRoles)), approval)
    val authorities = policy.authorities.map(authority =>
      PeopleAuthority(
        lookup(roles, authority.role).permission,
        PeopleGrants(
          authority.canInvite,
          admissionRoles(authority.assignableRoles),
          authority.management
        )
      )
    )
    DeclaredAccess(AccessPolicy(entry, approval, authorities), permissions(policy.builderRoles))

object ContractReferences:
  private final case class TransitionKey(entity: String, transition: String)
  private final case class StateKey(enumeration: String, state: String)

  type EntityNamingNode = ContractTemporalRule | TransitionFact | Effect.Create | Effect.Update |
    Effect.Delete | Effect.Transition | Enforcement.WriteConstraint | Enforcement.MinTimeBefore |
    PatchOf

  def resolve(document: ContractDocument): Either[NonEmptyList[Diagnostic], ContractReferences] =
    val declarations = Declarations(document)
    declarations.resolveReferences(
      ReferenceSites(declarations.entityNamed, declarations.enumNamed).of(document)
    )

  private def lookup[Key, A](index: Map[Key, A], key: Key): A =
    index.getOrElse(key, unresolved(key.toString))

  private def referenceTarget(
      name: String,
      entityNamed: String => Option[Entity]
  ): Option[ReferenceTarget] =
    entityNamed(name)
      .map(ReferenceTarget.App(_))
      .orElse(SystemEntity.values.find(_.id == name).map(ReferenceTarget.System(_)))

  private final case class CheckedCapture(capture: CapturedField, index: Int, targetEntity: Entity)

  /** The captures resolution checks: allowed, onto an app entity. */
  private def checkedCaptures(
      owner: Entity,
      reference: Field,
      targetOf: ValueShape.Reference => Option[ReferenceTarget]
  ): List[CheckedCapture] =
    reference.`type` match
      case shape: ValueShape.Reference =>
        for
          case capture: ReferenceSemantics.Capture <- reference.referenceSemantics.toList
          case ReferenceTarget.App(targetEntity) <- targetOf(shape).toList
          if CaptureConflict.of(owner, ReferenceTarget.App(targetEntity)).isEmpty
          (capturedField, index) <- capture.capturedFields.toList.zipWithIndex
        yield CheckedCapture(capturedField, index, targetEntity)
      case _ => Nil

  private def unresolved(name: String): Nothing =
    ContractDocument.undeclared(
      s"'$name'",
      "resolution never checked it, so the caller passed a node from elsewhere " +
        "or ReferenceSites does not walk its position"
    )

  private final case class Declared[A](value: A, path: String)

  /** Each kind's declarations by id; an id declared twice is ambiguous. */
  private final class Declarations(document: ContractDocument):
    private val entities =
      byId(document.positionedEntities.map((entity, path) => Declared(entity, path)))(_.id)
    private val enums = byId(
      document.model.enums.zipWithIndex.map((enumeration, index) =>
        Declared(enumeration, s"model.enums[$index]")
      )
    )(_.id)
    private val roles = byId(
      document.model.roles.zipWithIndex.map((role, index) => Declared(role, s"model.roles[$index]"))
    )(_.id)
    private val rules =
      byId(document.positionedRules.map((rule, path) => Declared(rule, path)))(_.id)
    private val useCases =
      byId(document.positionedCases.map((useCase, path) => Declared(useCase, path)))(_.id)
    private val transitions = byId(
      document.positionedEntities
        .filter((entity, _) => entities.unique(entity.id).isDefined)
        .flatMap((entity, entityPath) =>
          entity.lifecycle.toList.flatMap(
            _.transitions.zipWithIndex.map((transition, index) =>
              Declared(entity.id -> transition, s"$entityPath.lifecycle.transitions[$index]")
            )
          )
        )
    )((_, transition) => transition.id)
    private val transitionIds: Set[String] = document.model.entities
      .flatMap(_.lifecycle.toList.flatMap(_.transitions.map(_.id)))
      .toSet
    private val statesByEnum = document.model.enums.zipWithIndex.map((enumeration, enumIndex) =>
      enumeration.id -> byId(
        enumeration.values.toList.zipWithIndex.map((value, index) =>
          Declared(value, s"model.enums[$enumIndex].values[$index]")
        )
      )(_.id)
    )
    // Keys are unique only once `duplicates` is empty.
    private val transitionsByKey: Map[TransitionKey, Transition] =
      transitions.values
        .map((entity, transition) => TransitionKey(entity, transition.id) -> transition)
        .toMap
    private val statesByKey: Map[StateKey, EnumValue] = statesByEnum
      .flatMap((enumeration, states) =>
        states.values.map(value => StateKey(enumeration, value.id) -> value)
      )
      .toMap

    private val duplicates: List[Diagnostic] =
      entities.duplicates(ContractCode.DuplicateEntityId) ++
        enums.duplicates(ContractCode.DuplicateEnumId) ++
        statesByEnum.flatMap((_, states) => states.duplicates(ContractCode.DuplicateEnumValueId)) ++
        roles.duplicates(ContractCode.DuplicateRoleId) ++
        transitions.duplicates(ContractCode.DuplicateTransitionId) ++
        useCases.duplicates(ContractCode.DuplicateUseCaseId) ++
        rules.duplicates(ContractCode.DuplicateRuleId)

    def entityNamed(name: String): Option[Entity] = entities.unique(name)
    def enumNamed(name: String): Option[ContractEnum] = enums.unique(name)

    def resolveReferences(
        sites: List[ReferenceSite]
    ): Either[NonEmptyList[Diagnostic], ContractReferences] =
      NonEmptyList
        .fromList(duplicates ++ sites.filterNot(isDeclared).map(unknown))
        .toLeft(references)

    // complexity-allow: one flat case per reference kind.
    private def isDeclared(site: ReferenceSite): Boolean = site.kind match
      case ReferenceKind.AppEntity => entities.isDeclared(site.name)
      case ReferenceKind.AnyEntity =>
        entities.isDeclared(site.name) || SystemEntity.isSystemEntityId(site.name)
      case ReferenceKind.Enumeration => enums.isDeclared(site.name)
      case ReferenceKind.RoleName => roles.isDeclared(site.name)
      case ReferenceKind.RuleName => rules.isDeclared(site.name)
      case ReferenceKind.AnyUseCase => useCases.isDeclared(site.name)
      case ReferenceKind.Command => isCommand(site.name)
      case ReferenceKind.Query => queryNamed(site.name).nonEmpty
      case ReferenceKind.AnyTransition => transitionIds.contains(site.name)
      case ReferenceKind.DiagramTarget =>
        entities.isDeclared(site.name) || enums.isDeclared(site.name) ||
        useCases.isDeclared(site.name) || rules.isDeclared(site.name)
      case ReferenceKind.TransitionOf(entity) =>
        transitionsByKey.contains(TransitionKey(entity.id, site.name))
      case ReferenceKind.StateOf(owner) =>
        owner.stateEnumeration.exists(enumeration =>
          statesByKey.contains(StateKey(enumeration.id, site.name))
        )
      case ReferenceKind.FieldOf(entity, _) => entity.fields.exists(_.name == site.name)
      case ReferenceKind.ArgumentOf(operation) => operation.args.exists(_.name == site.name)

    private def unknown(site: ReferenceSite): Diagnostic = (site.kind, queryNamed(site.name)) match
      case (ReferenceKind.Command, Some(query)) =>
        val (declared, consumed) = query match
          case _: UseCase.ExternalQuery => ("an external-query", "external queries")
          case _: UseCase.LiveQuery => ("a live-query", "live queries")
        Diagnostic(
          ContractCode.QueryInTriggers,
          site.path,
          s"'${site.name}' is $declared — a page consumes $consumed through 'uses', 'triggers' is for commands"
        )
      case (ReferenceKind.Query, _) if isCommand(site.name) =>
        Diagnostic(
          ContractCode.CommandInUses,
          site.path,
          s"'${site.name}' is a command — a page dispatches commands through 'triggers', 'uses' is for external queries and live queries"
        )
      case (kind, _) =>
        Diagnostic(
          kind.code,
          site.path,
          s"unknown ${kind.noun} '${site.name}'${kind.scope}",
          hint = Option.when(kind == ReferenceKind.AnyEntity)(unknownEntityHint)
        )

    private def references: ContractReferences =
      new ContractReferences(
        document,
        entities.index,
        enums.index,
        roles.index,
        rules.index,
        useCases.index,
        transitionsByKey,
        statesByKey
      )

    private def isCommand(name: String): Boolean =
      useCases.named(name).exists {
        case _: UseCase.Command => true
        case _: UseCase.Query | _: UseCase.Navigation => false
      }

    private def queryNamed(name: String): Option[UseCase.Query] =
      useCases.named(name).collectFirst { case query: UseCase.Query => query }

    private def unknownEntityHint: String =
      val declared =
        if document.model.entities.isEmpty then "no entity is declared yet"
        else
          s"declared entity ids: ${document.model.entities.map(_.id).distinct.sorted.mkString(", ")}"
      s"$declared; '${SystemEntity.User.id}' references the logged-in account without declaring it"

  private def byId[A](declared: List[Declared[A]])(id: A => String): DeclaredById[A] =
    DeclaredById(declared, id)

  private final class DeclaredById[A](declared: List[Declared[A]], id: A => String):
    val values: List[A] = declared.map(_.value)
    private val byName: Map[String, List[A]] = values.groupBy(id)

    def isDeclared(name: String): Boolean = byName.contains(name)
    def named(name: String): List[A] = byName.getOrElse(name, Nil)
    def unique(name: String): Option[A] = named(name) match
      case List(single) => Some(single)
      case _ => None
    // Keys are unique only once `duplicates` is empty.
    def index: Map[String, A] = values.map(value => id(value) -> value).toMap

    def duplicates(code: ContractCode): List[Diagnostic] =
      DeclaredId.duplicates(
        declared.map(entry => DeclaredId(id(entry.value), s"${entry.path}.id")),
        code
      )

  private def entityName(node: EntityNamingNode): String = node match
    case rule: ContractTemporalRule => rule.entity
    case fact: TransitionFact => fact.entity
    case effect: Effect.Create => effect.entity
    case effect: Effect.Update => effect.entity
    case effect: Effect.Delete => effect.entity
    case effect: Effect.Transition => effect.entity
    case constraint: Enforcement.WriteConstraint => constraint.entity
    case window: Enforcement.MinTimeBefore => window.entity
    case patch: PatchOf => patch.entity

  private enum FieldRole(val code: ContractCode, val noun: String):
    case Plain extends FieldRole(ContractCode.UnknownFieldRef, "field")
    case Owner extends FieldRole(ContractCode.UnknownOwnerField, "owner field")
    case StateField extends FieldRole(ContractCode.UnknownLifecycleField, "lifecycle field")
    case TemporalAnchor extends FieldRole(ContractCode.UnknownTemporalAnchorField, "field")
    case TemporalCondition extends FieldRole(ContractCode.UnknownTemporalConditionField, "field")
    case CaptureSource extends FieldRole(ContractCode.UnknownCaptureSource, "source field")
    case CaptureTarget extends FieldRole(ContractCode.UnknownCaptureTarget, "target field")
    case OwnerArgument extends FieldRole(ContractCode.UnknownOwnerArgument, "entity field")

  private enum StateOwner:
    case OfEnum(enumeration: ContractEnum)
    case OfLifecycle(entity: Entity, lifecycleEnum: ContractEnum)
    case OfEntityWithoutLifecycle(entity: Entity)

    def stateEnumeration: Option[ContractEnum] = this match
      case OfEnum(enumeration) => Some(enumeration)
      case OfLifecycle(_, lifecycleEnum) => Some(lifecycleEnum)
      case OfEntityWithoutLifecycle(_) => None

    def describe: String = this match
      case OfEnum(enumeration) => s"enum '${enumeration.id}'"
      case OfLifecycle(entity, _) => s"entity '${entity.id}'"
      case OfEntityWithoutLifecycle(entity) => s"entity '${entity.id}', which declares no lifecycle"

  private enum ReferenceKind(val code: ContractCode, val noun: String):
    case AppEntity extends ReferenceKind(ContractCode.UnknownEntityRef, "entity")
    case AnyEntity extends ReferenceKind(ContractCode.UnknownEntityRef, "entity")
    case Enumeration extends ReferenceKind(ContractCode.UnknownEnumRef, "enum")
    case RoleName extends ReferenceKind(ContractCode.UnknownRoleRef, "role")
    case RuleName extends ReferenceKind(ContractCode.UnknownRuleRef, "rule")
    case AnyUseCase extends ReferenceKind(ContractCode.UnknownUseCaseRef, "use case")
    case Command extends ReferenceKind(ContractCode.UnknownCommandRef, "command use case")
    case Query
        extends ReferenceKind(
          ContractCode.UnknownQueryRef,
          "external-query or live-query use case"
        )
    case AnyTransition
        extends ReferenceKind(ContractCode.UnknownTransitionRef, "lifecycle transition")
    case DiagramTarget extends ReferenceKind(ContractCode.UnknownDiagramRef, "contract id")
    case TransitionOf(entity: Entity)
        extends ReferenceKind(ContractCode.UnknownTransitionRef, "transition")
    case StateOf(owner: StateOwner) extends ReferenceKind(ContractCode.UnknownStateRef, "state")
    case FieldOf(entity: Entity, role: FieldRole) extends ReferenceKind(role.code, role.noun)
    case ArgumentOf(operation: UseCase.Operation)
        extends ReferenceKind(ContractCode.UnknownOwnerArgument, "operation argument")

    def scope: String = this match
      case TransitionOf(entity) => s" for entity '${entity.id}'"
      case StateOf(owner) => s" for ${owner.describe}"
      case FieldOf(entity, _) => s" on entity '${entity.id}'"
      case AppEntity | AnyEntity | Enumeration | RoleName | RuleName | AnyUseCase | Command |
          Query | AnyTransition | DiagramTarget | ArgumentOf(_) =>
        ""

  private final case class ReferenceSite(name: String, path: String, kind: ReferenceKind)

  /** Every reference; a scoped one only once its scope resolves. */
  private final class ReferenceSites(
      entityNamed: String => Option[Entity],
      enumNamed: String => Option[ContractEnum]
  ):
    def of(document: ContractDocument): List[ReferenceSite] =
      document.positionedEntities.flatMap((entity, path) => entitySites(entity, path)) ++
        document.positionedTemporalRules.flatMap(temporalRuleSites) ++
        document.domains.zipWithIndex.flatMap((domain, index) =>
          domainSites(domain, s"domains[$index]")
        ) ++ document.accessPolicy.toList.flatMap(accessPolicySites)

    private def accessPolicySites(policy: AccessPolicyDeclaration): List[ReferenceSite] =
      def roles(names: List[String], path: String): List[ReferenceSite] =
        names.map(ReferenceSite(_, s"accessPolicy.$path", ReferenceKind.RoleName))
      val entry = policy.entry match
        case EntryPolicyDeclaration.InviteOnly => Nil
        case EntryPolicyDeclaration.OpenSignUp(initialRoles) =>
          roles(initialRoles, "entry.initialRoles")
        case EntryPolicyDeclaration.ApprovalRequired(initialRoles, approvers) =>
          roles(initialRoles, "entry.initialRoles") ++ roles(approvers, "entry.approvers")
      val authorities = policy.authorities.zipWithIndex.flatMap((authority, index) =>
        roles(List(authority.role), s"authorities[$index].role") ++
          roles(authority.assignableRoles, s"authorities[$index].assignableRoles")
      )
      entry ++ authorities ++ roles(policy.builderRoles, "builderRoles")

    private def entitySites(entity: Entity, path: String): List[ReferenceSite] =
      val fields = entity.fields.zipWithIndex.flatMap { (field, index) =>
        val fieldPath = s"$path.fields[$index]"
        shapeSites(field.`type`, s"$fieldPath.type") ++ captureSites(entity, field, fieldPath)
      }
      val unique = entity.unique.zipWithIndex.flatMap((key, index) =>
        key.fields.toList.map(
          ReferenceSite(
            _,
            s"$path.unique[$index].fields",
            ReferenceKind.FieldOf(entity, FieldRole.Plain)
          )
        )
      )
      val owner = entity.ownership.toList.map(ownership =>
        ReferenceSite(
          ownership.ownerField,
          s"$path.ownership.ownerField",
          ReferenceKind.FieldOf(entity, FieldRole.Owner)
        )
      )
      val visibility = entity.visibility match
        case Visibility.Custom(rule) =>
          List(ReferenceSite(rule, s"$path.visibility.rule", ReferenceKind.RuleName))
        case _ => Nil
      fields ++ unique ++ owner ++
        entity.lifecycle.toList.flatMap(lifecycleSites(entity, _, s"$path.lifecycle")) ++ visibility

    private def shapeSites(shape: ValueShape, path: String): List[ReferenceSite] = shape match
      case ValueShape.Reference(entity) =>
        List(ReferenceSite(entity, s"$path.entity", ReferenceKind.AnyEntity))
      case ValueShape.EnumRef(enumId) =>
        List(ReferenceSite(enumId, s"$path.enum", ReferenceKind.Enumeration))
      case ValueShape.ListOf(items, _, _) => shapeSites(items, s"$path.items")
      case ValueShape.ObjectOf(fields) =>
        fields.zipWithIndex.flatMap((field, index) =>
          shapeSites(field.`type`, s"$path.fields[$index].type")
        )
      case _ => Nil

    private def patchSites(patch: PatchOf, path: String): List[ReferenceSite] =
      val fields = entityNamed(patch.entity).toList.flatMap(entity =>
        patch.fields.toList.zipWithIndex.map((field, index) =>
          ReferenceSite(
            field,
            s"$path.fields[$index]",
            ReferenceKind.FieldOf(entity, FieldRole.Plain)
          )
        )
      )
      ReferenceSite(patch.entity, s"$path.entity", ReferenceKind.AppEntity) :: fields

    private def captureSites(owner: Entity, field: Field, fieldPath: String): List[ReferenceSite] =
      checkedCaptures(owner, field, shape => referenceTarget(shape.entity, entityNamed))
        .flatMap { checked =>
          val path = s"$fieldPath.referenceSemantics.capturedFields[${checked.index}]"
          List(
            ReferenceSite(
              checked.capture.source,
              s"$path.source",
              ReferenceKind.FieldOf(checked.targetEntity, FieldRole.CaptureSource)
            ),
            ReferenceSite(
              checked.capture.target,
              s"$path.target",
              ReferenceKind.FieldOf(owner, FieldRole.CaptureTarget)
            )
          )
        }

    private def lifecycleSites(
        entity: Entity,
        lifecycle: Lifecycle,
        path: String
    ): List[ReferenceSite] =
      val states = enumNamed(lifecycle.`enum`).toList.flatMap { enumeration =>
        val kind = ReferenceKind.StateOf(StateOwner.OfEnum(enumeration))
        ReferenceSite(lifecycle.initial, s"$path.initial", kind) ::
          lifecycle.deletableStates.map(ReferenceSite(_, s"$path.deletableFrom", kind)) ++
          lifecycle.transitions.zipWithIndex.flatMap((transition, index) =>
            transition.from.toList.map(ReferenceSite(_, s"$path.transitions[$index].from", kind)) :+
              ReferenceSite(transition.to, s"$path.transitions[$index].to", kind)
          )
      }
      ReferenceSite(
        lifecycle.field,
        s"$path.field",
        ReferenceKind.FieldOf(entity, FieldRole.StateField)
      ) ::
        ReferenceSite(lifecycle.`enum`, s"$path.enum", ReferenceKind.Enumeration) :: states ++
        lifecycle.transitions.zipWithIndex.flatMap((transition, index) =>
          transitionSites(entity, transition, s"$path.transitions[$index]")
        )

    private def transitionSites(
        entity: Entity,
        transition: Transition,
        path: String
    ): List[ReferenceSite] =
      val owner = transition.access match
        case Access.Owner(argument, _) =>
          List(
            ReferenceSite(
              argument,
              s"$path.access.argument",
              ReferenceKind.FieldOf(entity, FieldRole.OwnerArgument)
            )
          )
        case _ => Nil
      transition.facts.zipWithIndex.map((fact, index) =>
        ReferenceSite(fact.entity, s"$path.facts[$index].entity", ReferenceKind.AppEntity)
      ) ++ transition.rules.map(ReferenceSite(_, s"$path.rules", ReferenceKind.RuleName)) ++
        accessSites(transition.access, s"$path.access") ++ owner

    private def accessSites(access: Access, path: String): List[ReferenceSite] = access match
      case Access.Scoped(roles, _) =>
        roles.toList.map(ReferenceSite(_, s"$path.roles", ReferenceKind.RoleName))
      case Access.Custom(rule) => List(ReferenceSite(rule, s"$path.rule", ReferenceKind.RuleName))
      case _ => Nil

    private def temporalRuleSites(rule: ContractTemporalRule, path: String): List[ReferenceSite] =
      val onEntity = entityNamed(rule.entity).toList.flatMap { entity =>
        ReferenceSite(
          rule.anchor.field,
          s"$path.anchor.field",
          ReferenceKind.FieldOf(entity, FieldRole.TemporalAnchor)
        ) ::
          rule.conditions.zipWithIndex.flatMap((condition, index) =>
            conditionSites(entity, condition, s"$path.conditions[$index]")
          )
      }
      rule.appliesTo.toList.map(ReferenceSite(_, s"$path.appliesTo", ReferenceKind.AnyUseCase)) ++
        (ReferenceSite(rule.entity, s"$path.entity", ReferenceKind.AppEntity) :: onEntity)

    private def conditionSites(
        entity: Entity,
        condition: TemporalCondition,
        path: String
    ): List[ReferenceSite] =
      val state = entity.fields.filter(_.name == condition.field).map(_.`type`) match
        case List(ValueShape.EnumRef(enumId)) =>
          enumNamed(enumId).toList.map(enumeration =>
            ReferenceSite(
              condition.state,
              s"$path.state",
              ReferenceKind.StateOf(StateOwner.OfEnum(enumeration))
            )
          )
        case _ => Nil
      ReferenceSite(
        condition.field,
        s"$path.field",
        ReferenceKind.FieldOf(entity, FieldRole.TemporalCondition)
      ) ::
        state

    private def domainSites(domain: Domain, path: String): List[ReferenceSite] =
      domain.cases.zipWithIndex.flatMap((useCase, index) =>
        useCaseSites(useCase, s"$path.cases[$index]")
      ) ++ domain.rules.zipWithIndex.flatMap((rule, index) =>
        ruleSites(rule, s"$path.rules[$index]")
      ) ++ domain.diagrams.zipWithIndex.flatMap((diagram, index) =>
        diagram.refs.map(
          ReferenceSite(_, s"$path.diagrams[$index].refs", ReferenceKind.DiagramTarget)
        )
      )

    private def useCaseSites(useCase: UseCase, path: String): List[ReferenceSite] =
      val owner = (useCase, useCase.access) match
        case (operation: UseCase.Operation, Access.Owner(argument, entity)) =>
          List(
            ReferenceSite(entity, s"$path.access.entity", ReferenceKind.AppEntity),
            ReferenceSite(argument, s"$path.access.argument", ReferenceKind.ArgumentOf(operation))
          )
        case _ => Nil
      valueSitesOf(useCase, path) ++ accessSites(useCase.access, s"$path.access") ++ owner ++
        useCase.rules.map(ReferenceSite(_, s"$path.rules", ReferenceKind.RuleName)) ++
        edgeSitesOf(useCase, path) ++
        useCase.subcases.zipWithIndex.flatMap((subcase, index) =>
          useCaseSites(subcase, s"$path.subcases[$index]")
        )

    /** An operation's argument types, then a query's result. */
    private def valueSitesOf(useCase: UseCase, path: String): List[ReferenceSite] =
      def argumentSites(operation: UseCase.Operation): List[ReferenceSite] =
        operation.args.zipWithIndex.flatMap {
          case (field: Field, index) => shapeSites(field.`type`, s"$path.args[$index].type")
          case (patch: PatchArgument, index) => patchSites(patch.patch, s"$path.args[$index].type")
        }
      useCase match
        case command: UseCase.Command => argumentSites(command)
        case query: UseCase.Query =>
          argumentSites(query) ++ shapeSites(query.result, s"$path.result")
        case _: UseCase.Navigation => Nil

    /** A command's effects, or a page's shows, triggers and uses. */
    private def edgeSitesOf(useCase: UseCase, path: String): List[ReferenceSite] =
      useCase match
        case command: UseCase.Command =>
          command.effects.toList.zipWithIndex.flatMap((effect, index) =>
            effectSites(effect, s"$path.effects[$index]")
          )
        case _: UseCase.Query => Nil
        case page: UseCase.Navigation =>
          page.shows.map(ReferenceSite(_, s"$path.shows", ReferenceKind.AppEntity)) ++
            page.triggers.map(ReferenceSite(_, s"$path.triggers", ReferenceKind.Command)) ++
            page.uses.map(ReferenceSite(_, s"$path.uses", ReferenceKind.Query))

    private def effectSites(effect: Effect, path: String): List[ReferenceSite] =
      effect.writtenEntity.toList.flatMap { entityId =>
        val onEntity = entityNamed(entityId).toList.flatMap { entity =>
          effect match
            case update: Effect.Update =>
              update.fields.map(
                ReferenceSite(_, s"$path.fields", ReferenceKind.FieldOf(entity, FieldRole.Plain))
              ) ++
                stateSites(entity, update.state, path)
            case create: Effect.Create => stateSites(entity, create.state, path)
            case transition: Effect.Transition =>
              List(
                ReferenceSite(
                  transition.transition,
                  s"$path.transition",
                  ReferenceKind.TransitionOf(entity)
                )
              )
            case _ => Nil
        }
        ReferenceSite(entityId, s"$path.entity", ReferenceKind.AppEntity) :: onEntity
      }

    private def stateSites(
        entity: Entity,
        state: Option[String],
        path: String
    ): List[ReferenceSite] =
      val owner = entity.lifecycle match
        case None => Some(StateOwner.OfEntityWithoutLifecycle(entity))
        case Some(lifecycle) =>
          enumNamed(lifecycle.`enum`).map(StateOwner.OfLifecycle(entity, _))
      for
        name <- state.toList
        stateOwner <- owner.toList
      yield ReferenceSite(name, s"$path.state", ReferenceKind.StateOf(stateOwner))

    private def ruleSites(rule: Rule, path: String): List[ReferenceSite] =
      rule.appliesTo.map(ReferenceSite(_, s"$path.appliesTo", ReferenceKind.AnyUseCase)) ++
        rule.enforcement.toList.zipWithIndex.flatMap((enforcement, index) =>
          enforcementSites(enforcement, ContractDocument.enforcementPath(path, rule, index))
        )

    private def enforcementSites(enforcement: Enforcement, path: String): List[ReferenceSite] =
      def onEntity(entityId: String, fields: List[(String, String)]): List[ReferenceSite] =
        ReferenceSite(entityId, s"$path.entity", ReferenceKind.AppEntity) :: entityNamed(
          entityId
        ).toList.flatMap(entity =>
          fields.map((field, fieldPath) =>
            ReferenceSite(field, fieldPath, ReferenceKind.FieldOf(entity, FieldRole.Plain))
          )
        )
      enforcement match
        case Enforcement.WriteConstraint(_, entity, _, fields) =>
          onEntity(entity, fields.map(_ -> s"$path.fields"))
        case Enforcement.MinTimeBefore(_, entity, anchor, _) =>
          onEntity(entity, List(anchor.field -> s"$path.anchor.field"))
        case Enforcement.Invariant(_, entities) =>
          entities.map(ReferenceSite(_, s"$path.entities", ReferenceKind.AppEntity))
        case Enforcement.Workflow(transition, _) =>
          List(ReferenceSite(transition, s"$path.transition", ReferenceKind.AnyTransition))
        case Enforcement.AccessRule(rule, _) =>
          List(ReferenceSite(rule, s"$path.rule", ReferenceKind.RuleName))
        case Enforcement.Validation(_) | Enforcement.Advisory => Nil
