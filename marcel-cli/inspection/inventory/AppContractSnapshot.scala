package marcel.cli.inspection.inventory

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.{ACursor, Codec, Decoder, Encoder, HCursor, Json}
import io.circe.syntax.*
import marcel.appaccess.DeclaredAccess
import marcel.cli.contract.model.*
import marcel.cli.naming.*
import marcel.cli.report.*
import marcel.cli.workspace.*

final case class AppContractSnapshot(
    entities: List[ActualEntity] = Nil,
    enums: List[ActualEnum] = Nil,
    operations: List[ActualOperation] = Nil,
    navigations: List[ActualNavigation] = Nil,
    registrations: List[ActualRegistration] = Nil,
    schemaLabels: List[ActualSchemaLabel] = Nil,
    products: List[ActualProduct] = Nil,
    lifecycles: List[ActualLifecycle] = Nil,
    lifecycleIssues: List[ActualLifecycleIssue] = Nil,
    unreadableLifecycleDeclarations: List[UnreadableLifecycleDeclaration] = Nil,
    temporalRuleSets: List[ActualTemporalRuleSet] = Nil,
    temporalRules: List[ActualTemporalRule] = Nil,
    temporalRuleIssues: List[ActualTemporalRuleIssue] = Nil,
    writeConstraintSets: List[ActualWriteConstraintSet] = Nil,
    writeConstraints: List[ActualWriteConstraint] = Nil,
    writeConstraintIssues: List[ActualWriteConstraintIssue] = Nil,
    declarations: List[ActualDeclaration] = Nil,
    handlers: List[ActualHandler] = Nil,
    pageWirings: List[ActualPageWiring] = Nil,
    /** Every built command handle, in a page or not. */
    builtCommandHandleRefs: List[String] = Nil,
    /** The addresses of the static pages in `PublicPages(...)`. */
    staticPageRoutes: List[String] = Nil,
    access: List[ActualAccessDeclaration] = Nil
):

  def schemaEntities: List[String] = schemaLabels.map(_.entityRef)

  lazy val productsByRef: Map[String, ActualProduct] =
    products
      .groupBy(_.ref)
      .view
      .mapValues(_.minBy(_.source)(using SourceRoot.namePrecedence))
      .toMap

  lazy val topLevelDeclarationsByRef: Map[String, ActualDeclaration] =
    declarations
      .filter(_.isTopLevel)
      .groupBy(_.ref)
      .view
      .mapValues(_.minBy(_.source)(using SourceRoot.namePrecedence))
      .toMap

  /** Non-case-class top-level declarations holding a derived name. */
  def nonProductsTakingDerivedNames(document: ContractDocument): Map[String, ActualDeclaration] =
    val productRefs = products.map(_.ref).toSet
    document.derivedProducts
      .map(_.product.name)
      .filterNot(productRefs)
      .flatMap(name => topLevelDeclarationsByRef.get(name).map(name -> _))
      .toMap

  /** The top-level declaration holding a patch's shape name, unless it is that shape. */
  def declarationTakingPatchShape(patch: PatchOf, entityRef: String): Option[ActualDeclaration] =
    topLevelDeclarationsByRef
      .get(patch.shape)
      .filterNot(
        _.patchShape
          .exists(shape => shape.entity.contains(entityRef) && shape.fields == patch.fields.toList)
      )

  def ++(other: AppContractSnapshot): AppContractSnapshot =
    AppContractSnapshot(
      entities = entities ++ other.entities,
      enums = enums ++ other.enums,
      operations = operations ++ other.operations,
      navigations = navigations ++ other.navigations,
      registrations = registrations ++ other.registrations,
      schemaLabels = schemaLabels ++ other.schemaLabels,
      products = products ++ other.products,
      lifecycles = lifecycles ++ other.lifecycles,
      lifecycleIssues = lifecycleIssues ++ other.lifecycleIssues,
      unreadableLifecycleDeclarations =
        unreadableLifecycleDeclarations ++ other.unreadableLifecycleDeclarations,
      temporalRuleSets = temporalRuleSets ++ other.temporalRuleSets,
      temporalRules = temporalRules ++ other.temporalRules,
      temporalRuleIssues = temporalRuleIssues ++ other.temporalRuleIssues,
      writeConstraintSets = writeConstraintSets ++ other.writeConstraintSets,
      writeConstraints = writeConstraints ++ other.writeConstraints,
      writeConstraintIssues = writeConstraintIssues ++ other.writeConstraintIssues,
      declarations = declarations ++ other.declarations,
      handlers = handlers ++ other.handlers,
      pageWirings = pageWirings ++ other.pageWirings,
      builtCommandHandleRefs = builtCommandHandleRefs ++ other.builtCommandHandleRefs,
      staticPageRoutes = staticPageRoutes ++ other.staticPageRoutes,
      access = access ++ other.access
    )

  /** Facts without a declaration site are under no root. */
  def declaredUnder(root: SourceRoot): AppContractSnapshot =
    AppContractSnapshot(
      entities = entities.filter(value => root.contains(value.source)),
      enums = enums.filter(value => root.contains(value.source)),
      operations = operations.filter(value => root.contains(value.specSource)),
      navigations = navigations.filter(value => root.contains(value.source)),
      registrations = registrations.filter(value => root.contains(value.source)),
      products = products.filter(value => root.contains(value.source)),
      lifecycles = lifecycles.filter(value => root.contains(value.source)),
      lifecycleIssues = lifecycleIssues.filter(value => root.contains(value.source)),
      unreadableLifecycleDeclarations =
        unreadableLifecycleDeclarations.filter(value => root.contains(value.source)),
      temporalRuleSets = temporalRuleSets.filter(value => root.contains(value.source)),
      temporalRules = temporalRules.filter(value => root.contains(value.source)),
      temporalRuleIssues = temporalRuleIssues.filter(value => root.contains(value.source)),
      writeConstraintSets = writeConstraintSets.filter(value => root.contains(value.source)),
      writeConstraints = writeConstraints.filter(value => root.contains(value.source)),
      writeConstraintIssues = writeConstraintIssues.filter(value => root.contains(value.source)),
      declarations = declarations.filter(value => root.contains(value.source)),
      handlers = handlers.filter(value => root.contains(value.source)),
      pageWirings = pageWirings.filter(value => root.contains(value.source)),
      access = access.filter(value => root.contains(value.source))
    )

object AppContractSnapshot:
  /** The JSON also lists `schemaEntities`, which decoding ignores. */
  given Codec.AsObject[AppContractSnapshot] =
    val fields = Codec.AsObject.derived[AppContractSnapshot]
    Codec.AsObject.from(
      fields,
      Encoder.AsObject.instance(snapshot =>
        fields.encodeObject(snapshot).add("schemaEntities", snapshot.schemaEntities.asJson)
      )
    )

/** Why the inspector cannot read the access `AppMain` is given. */
enum UnreadableAccess(val operatorDescription: String) extends KebabWireName:
  case AppMainConstructorNotFound
      extends UnreadableAccess("AppMain's MarcelApp constructor call is not written there")
  case NotDeclaredAccess
      extends UnreadableAccess("the access is not a DeclaredAccess(...) the app declares")
  case NotFrameworkCall
      extends UnreadableAccess("the policy is not built by the framework's own calls")
  case RoleNotAppScopeCase extends UnreadableAccess("a role is not an AppScope case")
  case RolesNotLiteral extends UnreadableAccess("a role collection is not a literal Set or list")
  case AuthoritiesNotLiteral extends UnreadableAccess("the authorities are not a literal List")
  case AdmissionRolesNotLiteral
      extends UnreadableAccess("admission roles are neither AdmissionRoles.none nor a call")
  case AdmissionGrantsFrameworkScope extends UnreadableAccess("admission grants marcel:admin")
  case EntryNotCase extends UnreadableAccess("the entry is not an EntryPolicy case")
  case ApprovalNotCase extends UnreadableAccess("the approval is not an ApprovalAuthority case")
  case ManagementNotCase extends UnreadableAccess("management is not a ManagementReach case")
  case CanInviteNotLiteral extends UnreadableAccess("canInvite is not a literal")

object UnreadableAccess extends KebabWireNameCodecs[UnreadableAccess]

/** The access `AppMain` is given: the value it declares, or why it is unread. */
enum ActualAccessDeclaration:
  case Read(access: DeclaredAccess, source: SourceLocation)
  case Unreadable(reason: UnreadableAccess, source: SourceLocation)

  def source: SourceLocation

object ActualAccessDeclaration:
  given declaredAccessCodec: Codec.AsObject[DeclaredAccess] = Codec.AsObject.from(
    Decoder.forProduct2("policy", "builderRoles")(DeclaredAccess.apply),
    Encoder.forProduct2("policy", "builderRoles")(access => (access.policy, access.builderRoles))
  )

  given Codec.AsObject[ActualAccessDeclaration] = Codec.AsObject.derived

/** Page wiring extracted from compiled Scala.js trees. */
final case class ActualPageWiring(
    ref: String,
    commandHandleRefs: List[String] = Nil,
    queryHandleRefs: List[String] = Nil,
    /** The live queries `view` reads, itself or through app methods. */
    watchedLiveQueryRefs: List[String] = Nil,
    referencedAppTypeRefs: List[String] = Nil,
    msgCases: List[String] = Nil,
    source: SourceLocation
) derives Codec.AsObject

/** Post-TASTy inventory used to distinguish free names from mismatches; `patchShape` is set for a
  * class that extends `PatchShape[E]`.
  */
final case class ActualDeclaration(
    ref: String,
    symbol: String,
    kind: DeclarationKind,
    source: SourceLocation,
    methods: List[String] = Nil,
    values: List[String] = Nil,
    enumCases: List[String] = Nil,
    isTopLevel: Boolean = false,
    patchShape: Option[ActualPatchShape] = None
) derives Codec.AsObject

enum DeclarationKind extends KebabWireName:
  case Enum, Object, CaseClass, Class

object DeclarationKind extends KebabWireNameCodecs[DeclarationKind]

final case class ActualHandler(
    ref: String,
    symbol: String,
    operationRefs: List[String],
    source: SourceLocation,
    registered: Boolean,
    /** Pure handlers persist only the spec's optimistic hint. */
    isPure: Boolean = false
) derives Codec.AsObject

final case class ActualEntity(
    ref: String,
    fields: List[ActualField],
    source: SourceLocation,
    unique: List[ActualUnique] = Nil,
    ownership: Option[String] = None,
    boundedness: Boundedness = Boundedness.Bounded,
    visibility: ActualVisibility = ActualVisibility.Authenticated
) derives Codec.AsObject

/** An entity's inspected read rule; `Uninspectable` when none is found. */
enum ActualVisibility extends KebabWireName:
  case Public, Authenticated, Owner, Hidden, Custom, Uninspectable

object ActualVisibility extends KebabWireNameCodecs[ActualVisibility]:
  def expectedFor(visibility: Visibility): ActualVisibility = visibility match
    case Visibility.Public => Public
    case Visibility.Authenticated => Authenticated
    case Visibility.Owner => Owner
    case Visibility.Hidden => Hidden
    case Visibility.Custom(_) => Custom

/** The collection `db.<label>` that `Schema` gives an entity. */
final case class ActualSchemaLabel(entityRef: String, label: String) derives Codec.AsObject

final case class ActualUnique(fields: List[String], normalized: Boolean) derives Codec.AsObject

/** `scalaType` is the contract dialect; `sourceType` compiles in package `app` without imports,
  * e.g. `Option[marcel.values.HexColor]` or `TaskMetadata.Details`. `patch` resolves a `Patch[S]`.
  */
final case class ActualField(
    name: String,
    scalaType: String,
    sourceType: String,
    patch: Option[ActualPatchShape] = None
) derives Codec.AsObject

/** The shape `S` of a `Patch[S]`: `entity` is `E` when `S` extends `PatchShape[E]`. */
final case class ActualPatchShape(ref: String, entity: Option[String], fields: List[String])
    derives Codec.AsObject

final case class ActualProduct(ref: String, fields: List[ActualField], source: SourceLocation)
    derives Codec.AsObject

final case class ActualEnum(ref: String, values: List[String], source: SourceLocation)
    derives Codec.AsObject

/** A query's result type: `contractSpelling` stays stable across framework package moves, and
  * `sourceSpelling` is what a scaffolded handler writes (see `TypeRendering.renderSource`).
  */
final case class ActualResultType(contractSpelling: String, sourceSpelling: String)
    derives Codec.AsObject

final case class ActualOperation(
    ref: String,
    kind: OperationKind,
    arguments: List[ActualField],
    resultType: Option[ActualResultType],
    access: SpecAccess,
    handler: Option[SourceLocation],
    specSource: SourceLocation,
    argumentSource: SourceLocation,
    /** True when the spec's optimistic hint body is literally empty. */
    isOptimisticHintEmpty: Boolean = false,
    /** True when no class of the app implements what a conflict does. */
    isConflictUndecided: Boolean = false,
    /** Query handles may expose the args type instead of the spec name. */
    argumentRef: Option[String] = None
) derives Codec.AsObject

/** The access an app declaration enforces, as comparable facts. */
sealed trait ActualAccess:
  import ActualAccess.*

  def kind: Kind = this match
    case Public => Kind.Public
    case Authenticated => Kind.Authenticated
    case Custom => Kind.Custom
    case _: Scoped | UnreadableScope => Kind.Scoped

object ActualAccess:
  /** The contract access kinds an app can expose; apps write owner as custom. */
  enum Kind extends KebabWireName:
    case Public, Authenticated, Scoped, Custom

  object Kind extends KebabWireNameCodecs[Kind]

  case object Public extends ActualAccess
  case object Authenticated extends ActualAccess
  case object Custom extends ActualAccess

  /** A scope builder given a scope the inspector cannot read. */
  case object UnreadableScope extends ActualAccess

  final case class Scoped private (scopes: NonEmptySet[String], mode: ScopeMode)
      extends ActualAccess

  object Scoped:
    /** One scope reads the same under any-of and all-of, so it is all-of. */
    def apply(scopes: NonEmptySet[String], mode: ScopeMode): Scoped =
      new Scoped(scopes, if scopes.length == 1 then ScopeMode.All else mode)

  /** The access facts a contract declaration expects the app to expose. */
  def expectedFor(access: Access, scopes: Access.Scoped => NonEmptyList[String]): ActualAccess =
    access match
      case Access.Public => Public
      case Access.Authenticated => Authenticated
      case scopedAccess: Access.Scoped =>
        Scoped(scopes(scopedAccess).toNes, scopedAccess.mode)
      case _: Access.Owner | _: Access.Custom => Custom

  given Encoder[ActualAccess] = Encoder.instance { access =>
    val properties = access match
      case Public | Authenticated | Custom => Json.obj()
      case Scoped(scopes, mode) => Json.obj("scopes" -> scopes.asJson, "mode" -> mode.asJson)
      case UnreadableScope => Json.obj("readable" -> false.asJson)
    Json.obj("kind" -> access.kind.asJson).deepMerge(properties)
  }

  given Decoder[ActualAccess] = Decoder.instance { cursor =>
    cursor.get[Kind]("kind").flatMap {
      case Kind.Public => Right(Public)
      case Kind.Authenticated => Right(Authenticated)
      case Kind.Custom => Right(Custom)
      case Kind.Scoped =>
        cursor.getOrElse[Boolean]("readable")(true).flatMap { isReadable =>
          if !isReadable then Right(UnreadableScope)
          else
            for
              scopes <- cursor.get[NonEmptySet[String]]("scopes")
              mode <- cursor.get[ScopeMode]("mode")
            yield Scoped(scopes, mode)
        }
    }
  }

/** A spec's `access` member: its facts, or none the inspector can read. */
enum SpecAccess:
  case Declared(access: ActualAccess)
  case Uninspectable

object SpecAccess:
  given Encoder[SpecAccess] = Encoder.instance {
    case Declared(access) => access.asJson
    case Uninspectable => Json.Null
  }

  given Decoder[SpecAccess] = new Decoder[SpecAccess]:
    def apply(cursor: HCursor): Decoder.Result[SpecAccess] =
      if cursor.value.isNull then Right(Uninspectable)
      else cursor.as[ActualAccess].map(Declared(_))

    override def tryDecode(cursor: ACursor): Decoder.Result[SpecAccess] = cursor match
      case present: HCursor => apply(present)
      case _ => Right(Uninspectable)

final case class ActualRegistration(ref: String, source: SourceLocation) derives Codec.AsObject

final case class ActualNavigation(
    ref: String,
    route: String,
    source: SourceLocation
) derives Codec.AsObject

final case class ActualLifecycle(
    entityRef: String,
    field: String,
    enumRef: String,
    initial: String,
    transitions: List[ActualTransition],
    terminal: List[String],
    source: SourceLocation
) derives Codec.AsObject

final case class ActualLifecycleIssue(
    entityRef: String,
    code: DriftCode,
    message: String,
    source: SourceLocation
) derives Codec.AsObject

/** Why the inspector cannot read a lifecycle declaration the app wrote. */
enum UnreadableLifecycleReason extends KebabWireName:
  case NameNotLiteral, NameEmpty, StateFieldNotSelector, InitialNotCase, FromNotCase, ToNotCase
  case TerminalNotCase, TransitionNotReference, ListedNotTransition

object UnreadableLifecycleReason extends KebabWireNameCodecs[UnreadableLifecycleReason]

final case class UnreadableLifecycleDeclaration(
    entityRef: String,
    enumRef: String,
    valName: String,
    reason: UnreadableLifecycleReason,
    source: SourceLocation
) derives Codec.AsObject

final case class ActualTransition(
    id: String,
    from: List[String],
    to: String,
    ref: String,
    access: ActualAccess,
    /** An owned edge must not declare access or guard policy. */
    declaresAccess: Boolean = false,
    declaresGuard: Boolean = false
) derives Codec.AsObject

final case class ActualTemporalRule(
    entityRef: String,
    key: String,
    anchor: TemporalAnchor,
    offsetMillis: Long,
    whenAlreadyPast: AlreadyPast,
    registered: Boolean,
    source: SourceLocation,
    sourceOffset: Int = 0
) derives Codec.AsObject

final case class ActualTemporalRuleSet(
    name: String,
    registered: Boolean,
    source: SourceLocation,
    symbol: String = ""
) derives Codec.AsObject

/** An app issue a declared set's reader reports at a source location. */
sealed trait DeclaredSetIssue:
  def message: String
  def source: SourceLocation

final case class ActualTemporalRuleIssue(message: String, source: SourceLocation)
    extends DeclaredSetIssue derives Codec.AsObject

final case class ActualWriteConstraint(
    ruleId: String,
    code: String,
    entityRef: String,
    verbs: List[ContractMutationVerb],
    fields: List[String],
    registered: Boolean,
    source: SourceLocation
) derives Codec.AsObject

final case class ActualWriteConstraintSet(
    name: String,
    registered: Boolean,
    source: SourceLocation,
    symbol: String = ""
) derives Codec.AsObject

final case class ActualWriteConstraintIssue(message: String, source: SourceLocation)
    extends DeclaredSetIssue derives Codec.AsObject
