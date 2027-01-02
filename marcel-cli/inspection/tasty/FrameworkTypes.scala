package marcel.cli.inspection.tasty

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*

// Filters and scopes do not change identity; minus/plus move the anchor.
enum TemporalBuilderHop:
  case Shift(direction: TemporalDirection)
  case OnlyWhile, WithSystemWriteScope, IfAlreadyPast, Emit, Escalate

  def member: String = this match
    case Shift(TemporalDirection.Before) => "minus"
    case Shift(TemporalDirection.After) => "plus"
    case OnlyWhile => "onlyWhile"
    case WithSystemWriteScope => "withSystemWriteScope"
    case IfAlreadyPast => "ifAlreadyPast"
    case Emit => "emit"
    case Escalate => "escalate"

  def call: String = s".$member"

  def isTerminal: Boolean = this match
    case Emit | Escalate => true
    case _ => false

object TemporalBuilderHop:
  val values: List[TemporalBuilderHop] =
    TemporalDirection.values.toList.map(Shift(_)) ++
      List(OnlyWhile, WithSystemWriteScope, IfAlreadyPast, Emit, Escalate)

/** The AccessRule builders the access classifier recognizes. */
private[cli] enum AccessBuilder(val member: String):
  case PublicWithOptionalActor extends AccessBuilder("publicWithOptionalActor")
  case Public extends AccessBuilder("public")
  case Authenticated extends AccessBuilder("authenticated")
  case RequireAnyScope extends AccessBuilder("requireAnyScope")
  case RequireAllScopes extends AccessBuilder("requireAllScopes")
  case RequireScope extends AccessBuilder("requireScope")
  case SameUser extends AccessBuilder("sameUser")

enum TemporalStepKind:
  case Shift(direction: TemporalDirection)
  case AtDeadline

  def member: String = this match
    case Shift(TemporalDirection.Before) => "before"
    case Shift(TemporalDirection.After) => "after"
    case AtDeadline => "atDeadline"

  def call: String = s"Step.$member"

object TemporalStepKind:
  val values: List[TemporalStepKind] =
    AtDeadline :: TemporalDirection.values.toList.map(Shift(_))

/** A method by full name, without the `$` the compiler gives module owners. */
final case class FrameworkMethod private (fullName: String):
  def parameter(name: String): FrameworkParameter = FrameworkParameter(this, name)

object FrameworkMethod:
  def apply(fullName: String): FrameworkMethod = new FrameworkMethod(fullName.replace("$", ""))

/** A parameter read by name on its declaring method. */
final case class FrameworkParameter(method: FrameworkMethod, name: String)

/** A framework type the inspection recognizes, named by its class. */
private[cli] enum FrameworkMarker(val fullName: String, val isScalaJsOnly: Boolean = false):
  // Keep each marker's real arity so framework changes fail compilation.
  case CommandHandler
      extends FrameworkMarker(classOf[marcel.handlers.CommandHandler[?, ?, ?, ?, ?]].getName)
  case PureHandler extends FrameworkMarker(classOf[marcel.handlers.PureHandler[?, ?, ?]].getName)
  case ServerQueryHandler
      extends FrameworkMarker(classOf[marcel.handlers.ServerQueryHandler[?, ?, ?, ?, ?, ?]].getName)
  case LiveQueryHandler
      extends FrameworkMarker(classOf[marcel.handlers.LiveQueryHandler[?, ?, ?, ?, ?]].getName)
  case WebhookHandler extends FrameworkMarker(classOf[marcel.webhooks.WebhookHandler[?, ?]].getName)
  case EffectHandler
      extends FrameworkMarker(classOf[marcel.effects.EffectHandler[?, ?, ?, ?]].getName)
  case EventHandler extends FrameworkMarker(classOf[marcel.events.EventHandler[?, ?, ?]].getName)
  case JobHandler extends FrameworkMarker(classOf[marcel.jobs.JobHandler[?, ?, ?]].getName)
  case Entity extends FrameworkMarker(classOf[marcel.core.Entity[?]].getName)
  case CommandSpec extends FrameworkMarker(classOf[marcel.core.CommandSpec[?, ?, ?, ?]].getName)
  case QuerySpec extends FrameworkMarker(classOf[marcel.read.QuerySpec[?, ?, ?, ?, ?]].getName)
  case LiveQuerySpec
      extends FrameworkMarker(classOf[marcel.read.LiveQuerySpec[?, ?, ?, ?, ?]].getName)
  case MarcelScope extends FrameworkMarker(classOf[marcel.policy.MarcelScope].getName)
  case EventDraft extends FrameworkMarker(classOf[marcel.core.EventDraft].getName)
  case MarcelEntityCompanion
      extends FrameworkMarker(classOf[marcel.entity.MarcelEntityCompanion[?]].getName)
  case Migration extends FrameworkMarker(classOf[marcel.evolution.Migration[?]].getName)
  case UniqueKeys extends FrameworkMarker(classOf[marcel.entity.uniqueKeys].getName)
  case UniqueKeysNormalized
      extends FrameworkMarker(classOf[marcel.entity.uniqueKeysNormalized].getName)
  case OwnedBy extends FrameworkMarker(classOf[marcel.entity.ownedBy].getName)
  case Unbounded extends FrameworkMarker(classOf[marcel.entity.unbounded].getName)
  case ReadEffect extends FrameworkMarker(classOf[marcel.effects.ReadEffect].getName)
  case IdempotentWriteEffect
      extends FrameworkMarker(classOf[marcel.effects.IdempotentWriteEffect].getName)
  case NonIdempotentWriteEffect
      extends FrameworkMarker(classOf[marcel.effects.NonIdempotentWriteEffect].getName)
  case ConvergentWriteEffect
      extends FrameworkMarker(classOf[marcel.effects.ConvergentWriteEffect].getName)
  case EffectRequested extends FrameworkMarker(classOf[marcel.effects.EffectRequested[?]].getName)
  case EffectRequestedMeta
      extends FrameworkMarker(classOf[marcel.effects.EffectRequestedMeta[?]].getName)
  case EffectDeliveryMode
      extends FrameworkMarker(classOf[marcel.effects.EffectDeliveryMode].getName)
  case OperationError extends FrameworkMarker(classOf[marcel.core.OperationError].getName)
  case JobRequested extends FrameworkMarker(classOf[marcel.jobs.JobRequested].getName)
  case Secret extends FrameworkMarker(classOf[marcel.boot.Secret].getName)
  case TemporalRuleSet extends FrameworkMarker(classOf[marcel.rules.TemporalRuleSet[?]].getName)
  case TemporalRule extends FrameworkMarker(classOf[marcel.rules.TemporalRule[?]].getName)
  case AtBuilder extends FrameworkMarker(classOf[marcel.rules.AtBuilder[?]].getName)
  case TemporalRuleBuilder
      extends FrameworkMarker(classOf[marcel.rules.TemporalRuleBuilder[?]].getName)
  case TemporalRuleTerminal
      extends FrameworkMarker(classOf[marcel.rules.TemporalRuleTerminal[?]].getName)
  case InvariantEntry extends FrameworkMarker(classOf[marcel.rules.InvariantEntry[?]].getName)
  case WriteConstraintSet extends FrameworkMarker(classOf[marcel.rules.WriteConstraintSet].getName)
  case WriteConstraint extends FrameworkMarker(classOf[marcel.rules.WriteConstraint].getName)
  case MutationVerb extends FrameworkMarker(classOf[marcel.rules.MutationVerb].getName)
  case Transitions extends FrameworkMarker(classOf[marcel.rules.Transitions[?, ?]].getName)
  case RouteEntry extends FrameworkMarker(classOf[marcel.routes.RouteEntry[?]].getName)
  case HoleSpec extends FrameworkMarker(classOf[marcel.routes.HoleSpec[?, ?]].getName)
  case TypedDb extends FrameworkMarker(classOf[marcel.read.TypedDb[?]].getName)
  case MarcelApp extends FrameworkMarker(classOf[marcel.boot.MarcelApp[?, ?, ?, ?, ?]].getName)
  // The linked jar is JVM-only, so Scala.js anchors must be strings.
  case ActionHandle extends FrameworkMarker("marcel.page.ActionHandle", isScalaJsOnly = true)
  case CommandFormHandle
      extends FrameworkMarker("marcel.page.CommandFormHandle", isScalaJsOnly = true)
  case QueryHandle extends FrameworkMarker("marcel.page.QueryHandle", isScalaJsOnly = true)
  case Widget extends FrameworkMarker("marcel.interop.Widget", isScalaJsOnly = true)
  case RequestPort extends FrameworkMarker("marcel.interop.RequestPort", isScalaJsOnly = true)
  case SubscriptionPort
      extends FrameworkMarker("marcel.interop.SubscriptionPort", isScalaJsOnly = true)
  case MarcelTyrianApp extends FrameworkMarker("marcel.shell.MarcelTyrianApp", isScalaJsOnly = true)

private[cli] object FrameworkMarker:
  /** The handlers an operation spec is linked to. */
  val operationHandlers: Set[FrameworkMarker] =
    Set(CommandHandler, PureHandler, ServerQueryHandler, LiveQueryHandler)

  /** The framework bases an escape-hatch object extends. */
  val hatchBases: Set[FrameworkMarker] = Set(Widget, RequestPort, SubscriptionPort)

  val entryPointBases: Set[FrameworkMarker] = Set(MarcelApp, MarcelTyrianApp)

// Conformance tests check these member forms against the framework TASTy.
object FrameworkTypes:
  // Match resolved call symbols so same-named app helpers are not flagged.
  private val EventDraft: String = FrameworkMarker.EventDraft.fullName
  private val EventDraftModule: String = EventDraft + "$"
  private val MarcelEntityCompanion: String = FrameworkMarker.MarcelEntityCompanion.fullName

  // Top-level extensions use the synthetic module named for their source file.
  private val EntityExtModule: String = "marcel.entity.entityExt$package$"

  val DomainWriteForms: Set[String] =
    memberForms(EventDraftModule, "createEntity") ++
      memberForms(EventDraftModule, "updateEntity") ++
      memberForms(EventDraftModule, "deleteEntity") ++
      memberForms(MarcelEntityCompanion, "create") ++
      memberForms(MarcelEntityCompanion, "createValidated") ++
      memberForms(EntityExtModule, "update") ++
      memberForms(EntityExtModule, "delete")

  private val EffectRequested: String = FrameworkMarker.EffectRequested.fullName
  private val Secret: String = FrameworkMarker.Secret.fullName
  val SecretValue: String = Secret + ".value"

  // TASTy keeps inline calls and literal delivery modes before expansion.
  private val EffectRequestedModule: String = EffectRequested + "$"

  val EffectCapturedDeliveryMode: FrameworkParameter =
    parameterOf(EffectRequestedModule, "captured", "deliveryMode")
  val EffectMaterializedDeliveryMode: FrameworkParameter =
    parameterOf(EffectRequestedModule, "materialized", "deliveryMode")

  private val EffectDeliveryMode: String = FrameworkMarker.EffectDeliveryMode.fullName
  private val EffectDeliveryModeModule: String = EffectDeliveryMode + "$"

  // Conformance checks guard enum renames and unhandled delivery modes.
  val EffectDeliveryModeForms: Map[String, EffectDelivery] =
    marcel.effects.EffectDeliveryMode.values
      .flatMap(mode =>
        memberForms(EffectDeliveryModeModule, mode.toString).map(_ -> deliveryOf(mode))
      )
      .toMap

  private def deliveryOf(mode: marcel.effects.EffectDeliveryMode): EffectDelivery = mode match
    case marcel.effects.EffectDeliveryMode.ProviderIdempotent => EffectDelivery.ProviderIdempotent
    case marcel.effects.EffectDeliveryMode.AtMostOnce => EffectDelivery.AtMostOnce

  // Match the constructor forms and copy; locate the code by parameter name.
  private val OperationError: String = FrameworkMarker.OperationError.fullName
  private val OperationErrorModule: String = OperationError + "$"

  // An invariant refuses as a Conflict, with the code that its entry names.
  val ErrorCodeParameters: List[(FrameworkParameter, OperationErrorVariant)] =
    OperationErrorVariant.values.toList.flatMap(variant =>
      List("apply", "<init>", "copy").map(member =>
        parameterOf(s"$OperationErrorModule.${variant.member}", member, "code") -> variant
      )
    ) :+ (parameterOf(FrameworkMarker.InvariantEntry.fullName, "code", "code") ->
      OperationErrorVariant.Conflict)

  // Opaque wire-name companions live in ids.scala's synthetic module.
  private val IdsPackage: String = "marcel.core.ids$package$"

  val SpecNameApplyForms: Set[String] =
    memberForms(s"$IdsPackage.CommandName$$", "apply") ++
      memberForms(s"$IdsPackage.QueryName$$", "apply")

  private val TemporalRuleSet: String = FrameworkMarker.TemporalRuleSet.fullName

  private val WriteConstraintSet: String = FrameworkMarker.WriteConstraintSet.fullName
  private val WriteConstraint: String = FrameworkMarker.WriteConstraint.fullName

  private val MutationVerb: String = FrameworkMarker.MutationVerb.fullName

  val TemporalRuleSetPrefix: String = TemporalRuleSet + "["

  // These classes encode the temporal builder stages inspected by the contract.
  private val TemporalRule: String = FrameworkMarker.TemporalRule.fullName
  private val AtBuilder: String = FrameworkMarker.AtBuilder.fullName
  private val TemporalRuleBuilder: String = FrameworkMarker.TemporalRuleBuilder.fullName
  private val TemporalRuleTerminal: String = FrameworkMarker.TemporalRuleTerminal.fullName

  // This term's owner is a module, so derive its name from the runtime class.
  private val TemporalRulesModule: String =
    marcel.rules.TemporalRules.getClass.getName

  // TASTy may spell module owners with or without the trailing `$`.
  val TemporalRulesEmptyForms: Set[String] =
    Set(
      TemporalRulesModule + ".empty",
      TemporalRulesModule.stripSuffix("$") + ".empty"
    )

  // Term owners need runtime names; conformance checks their members.
  private val ReadRuleEntryModule: String =
    marcel.policy.ReadRuleEntry.getClass.getName
  private val ReadRuleModule: String = marcel.policy.ReadRule.getClass.getName
  private val ReadPredicateModule: String = marcel.policy.ReadPredicate.getClass.getName

  // TASTy may spell module members with or without the trailing `$`.
  private def memberForms(module: String, member: String): Set[String] =
    Set(s"$module.$member", s"${module.stripSuffix("$")}.$member")

  private def parameterOf(owner: String, member: String, name: String): FrameworkParameter =
    FrameworkMethod(s"$owner.$member").parameter(name)

  // Match resolved builder symbols so only calls in the declaration count.
  private val TemporalRuleModule: String = TemporalRule + "$"

  // `Step` has no class, so derive its owner from the runtime module name.
  private val StepModule: String = marcel.rules.Step.getClass.getName

  val TemporalRulesOfForms: Set[String] = memberForms(TemporalRulesModule, "of")

  val TemporalRuleAtForms: Set[String] = memberForms(TemporalRuleModule, "at")

  private val AtBuilderApply: String = s"$AtBuilder.apply"

  val AtBuilderApplyForms: Set[String] = Set(AtBuilderApply)

  val AtBuilderField: FrameworkParameter = FrameworkMethod(AtBuilderApply).parameter("field")
  val AtBuilderKey: FrameworkParameter = FrameworkMethod(AtBuilderApply).parameter("key")

  def shiftDuration(direction: TemporalDirection): FrameworkParameter =
    hopParameter(TemporalBuilderHop.Shift(direction), "d")

  val AlreadyPastPolicy: FrameworkParameter =
    hopParameter(TemporalBuilderHop.IfAlreadyPast, "policy")

  def stepDuration(direction: TemporalDirection): FrameworkParameter =
    FrameworkMethod(s"$StepModule.${TemporalStepKind.Shift(direction).member}").parameter("d")

  // Conformance checks ensure every framework hop is handled.
  val TemporalBuilderForms: Map[String, TemporalBuilderHop] =
    TemporalBuilderHop.values.map(hop => hopMember(hop) -> hop).toMap

  private def hopMember(hop: TemporalBuilderHop): String = s"${hopOwner(hop)}.${hop.member}"

  private def hopOwner(hop: TemporalBuilderHop): String =
    if hop.isTerminal then TemporalRuleTerminal else TemporalRuleBuilder

  private def hopParameter(hop: TemporalBuilderHop, name: String): FrameworkParameter =
    FrameworkMethod(hopMember(hop)).parameter(name)

  private val AlreadyPastModule: String = classOf[marcel.rules.AlreadyPast].getName + "$"

  val AlreadyPastForms: Map[String, AlreadyPast] =
    marcel.rules.AlreadyPast.values.toList
      .flatMap(value =>
        memberForms(AlreadyPastModule, value.toString).map(_ -> alreadyPastOf(value))
      )
      .toMap

  private def alreadyPastOf(value: marcel.rules.AlreadyPast): AlreadyPast = value match
    case marcel.rules.AlreadyPast.Skip => AlreadyPast.Skip
    case marcel.rules.AlreadyPast.FireNow => AlreadyPast.FireNow

  val TemporalStepForms: Map[String, TemporalStepKind] =
    TemporalStepKind.values
      .flatMap(kind => memberForms(StepModule, kind.member).map(_ -> kind))
      .toMap

  // Coverage checks builder classes while leaving unrelated object APIs open.
  val TemporalHopCoverage: Map[String, Set[String]] = Map(
    AtBuilder -> Set("apply"),
    TemporalRuleBuilder -> TemporalBuilderHop.values.filterNot(_.isTerminal).map(_.member).toSet,
    TemporalRuleTerminal -> TemporalBuilderHop.values.filter(_.isTerminal).map(_.member).toSet,
    StepModule.stripSuffix("$") -> TemporalStepKind.values.map(_.member).toSet
  )

  // Compiler-built pairs prevent helpers from rewriting keys or steps.
  private val PredefModule: String = scala.Predef.getClass.getName // scala.Predef$
  private val Tuple2Module: String = classOf[Tuple2[?, ?]].getName + "$"

  val ArrowAssocForms: Set[String] = memberForms(PredefModule, "ArrowAssoc.->")

  val Tuple2ApplyForms: Set[String] = memberForms(Tuple2Module, "apply")

  val LiteralPairForms: Set[String] = ArrowAssocForms ++ Tuple2ApplyForms

  // Resolved symbols prevent helpers from impersonating declarations.
  private val WriteConstraintSetModule: String = WriteConstraintSet + "$"
  private val WriteConstraintModule: String = WriteConstraint + "$"
  private val MutationVerbModule: String = MutationVerb + "$"

  val WriteConstraintSetApplyForms: Set[String] = memberForms(WriteConstraintSetModule, "apply")

  val WriteConstraintSetEmptyForms: Set[String] = memberForms(WriteConstraintSetModule, "empty")

  val WriteConstraintOnForms: Set[String] = memberForms(WriteConstraintModule, "on")

  val MutationVerbForms: Map[String, ContractMutationVerb] =
    marcel.rules.MutationVerb.values.toList
      .flatMap(verb =>
        memberForms(MutationVerbModule, verb.toString).map(_ -> contractVerbOf(verb))
      )
      .toMap

  private def contractVerbOf(verb: marcel.rules.MutationVerb): ContractMutationVerb = verb match
    case marcel.rules.MutationVerb.Create => ContractMutationVerb.Create
    case marcel.rules.MutationVerb.Update => ContractMutationVerb.Update
    case marcel.rules.MutationVerb.Delete => ContractMutationVerb.Delete

  private val WriteConstraintOn: FrameworkMethod = FrameworkMethod(s"$WriteConstraintModule.on")
  val WriteConstraintRuleId: FrameworkParameter = WriteConstraintOn.parameter("ruleId")
  val WriteConstraintCode: FrameworkParameter = WriteConstraintOn.parameter("code")
  val WriteConstraintVerbs: FrameworkParameter = WriteConstraintOn.parameter("verbs")
  val WriteConstraintFields: FrameworkParameter = WriteConstraintOn.parameter("fields")

  // Must match the framework default when a declaration omits `verbs`.
  val DefaultMutationVerbs: List[ContractMutationVerb] =
    List(ContractMutationVerb.Create, ContractMutationVerb.Update, ContractMutationVerb.Delete)

  // `Set.apply` is inherited; match its result type to exclude other factories.
  val ImmutableSet: String = classOf[scala.collection.immutable.Set[?]].getName
  private val ImmutableSetModule: String = ImmutableSet + "$"
  private val IterableFactory: String = classOf[scala.collection.IterableFactory[List]].getName

  val SetApplyForms: Set[String] =
    memberForms(ImmutableSetModule, "apply") + s"$IterableFactory.apply"

  val SetEmptyForms: Set[String] = memberForms(ImmutableSetModule, "empty")

  // Duration unit members resolve through the shared conversions trait.
  val DurationConversions: String = classOf[scala.concurrent.duration.DurationConversions].getName

  val DurationApplyForms: Set[String] =
    memberForms(classOf[scala.concurrent.duration.Duration].getName + "$", "apply")

  val ReadRuleEntryOfForms: Set[String] = memberForms(ReadRuleEntryModule, "of")

  val ReadVisibilityForms: Map[String, ActualVisibility] =
    List(
      (ReadRuleModule, "public", ActualVisibility.Public),
      (ReadRuleModule, "authenticated", ActualVisibility.Authenticated),
      (ReadRuleModule, "hidden", ActualVisibility.Hidden),
      (ReadRuleModule, "sameUser", ActualVisibility.Owner),
      (ReadPredicateModule, "always", ActualVisibility.Public),
      (ReadPredicateModule, "authenticated", ActualVisibility.Authenticated),
      (ReadPredicateModule, "never", ActualVisibility.Hidden),
      (ReadPredicateModule, "sameUser", ActualVisibility.Owner)
    ).flatMap((module, member, visibility) => memberForms(module, member).map(_ -> visibility))
      .toMap

  // Derive access-rule members without initializing their companion object.
  private val AccessRuleClass: String = classOf[marcel.policy.AccessRule[?, ?, ?, ?]].getName
  private val AccessRuleModule: String = AccessRuleClass + "$"
  private val PermissionScopeModule: String = classOf[marcel.policy.PermissionScope].getName + "$"

  // Conformance prevents renamed builders from downgrading access.
  val AccessBuilderForms: Map[String, AccessBuilder] =
    AccessBuilder.values.toList
      .flatMap(builder => memberForms(AccessRuleModule, builder.member).map(_ -> builder))
      .toMap

  val AccessRuleOrForms: Set[String] = Set(s"$AccessRuleClass.or")

  // App code cannot build a PermissionScope; it names framework scopes only.
  val FrameworkScopeForms: Map[String, String] =
    memberForms(PermissionScopeModule, "MarcelAdmin")
      .map(_ -> marcel.policy.PermissionScope.MarcelAdmin.value)
      .toMap

  private val Transitions: String = FrameworkMarker.Transitions.fullName
  private val TransitionsModule: String = Transitions + "$"

  // TASTy preserves this inline call before expansion.
  val TransitionsApplyForms: Set[String] = memberForms(TransitionsModule, "apply")

  val TransitionsNoGuardForms: Set[String] = memberForms(TransitionsModule, "noGuard")

  // The top-level def's TASTy owner is its synthetic source-file module.
  private val WorkflowPackage: String = "marcel.rules.workflow$package$"

  val TransitionForms: Set[String] = memberForms(WorkflowPackage, "transition")

  val TransitionsField: FrameworkParameter = parameterOf(TransitionsModule, "apply", "field")
  val TransitionsInitial: FrameworkParameter = parameterOf(TransitionsModule, "apply", "initial")
  val TransitionsTransitions: FrameworkParameter =
    parameterOf(TransitionsModule, "apply", "transitions")
  val TransitionsTerminal: FrameworkParameter =
    parameterOf(TransitionsModule, "apply", "terminal")
  val TransitionName: FrameworkParameter = parameterOf(WorkflowPackage, "transition", "name")
  val TransitionFrom: FrameworkParameter = parameterOf(WorkflowPackage, "transition", "from")
  val TransitionTo: FrameworkParameter = parameterOf(WorkflowPackage, "transition", "to")
  val TransitionAccess: FrameworkParameter = parameterOf(WorkflowPackage, "transition", "access")
  val TransitionGuard: FrameworkParameter = parameterOf(WorkflowPackage, "transition", "guard")

  private val RouteModule: String = marcel.routes.Route.getClass.getName
  private val RoutesModule: String = marcel.routes.Routes.getClass.getName
  private val RouteForClass: String = classOf[marcel.routes.RouteFor[?]].getName

  // TASTy holds `Routes.typed`, the expansion of transparent `Routes(...)`.
  val RoutesTableForms: Set[String] = memberForms(RoutesModule, "typed")

  val RouteStaticForms: Set[String] = memberForms(RouteModule, "static")

  val RouteApplyForms: Set[String] = memberForms(RouteForClass, "apply")

  // TASTy keeps each table entry as `Routes.tableEntry(route, requiresLogin)`.
  val RoutesTableEntryForms: Set[String] = memberForms(RoutesModule, "tableEntry")

  val PublicPagesForms: Set[String] =
    memberForms(marcel.routes.PublicPages.getClass.getName, "apply")
  val DescribedPageForms: Set[String] =
    memberForms(marcel.routes.DescribedPage.getClass.getName, "apply")
  val UndescribedPageForms: Set[String] =
    memberForms(marcel.routes.UndescribedPage.getClass.getName, "apply")

  val StaticPageForms: Set[String] =
    memberForms(marcel.routes.StaticPage.getClass.getName, "apply")
  val StaticUrlForms: Set[String] =
    memberForms(marcel.routes.StaticUrl.getClass.getName, "apply")
  // The framework jar the CLI links has no page classes.
  val StaticViewForms: Set[String] = memberForms("marcel.page.StaticView$", "apply")

  // Overriding this member connects the declaration to an app entry point.
  val PublicPagesMember: String = "publicPages"

  val RoutesEntries: FrameworkParameter = parameterOf(RoutesModule, "typed", "entries")
  val RouteStaticPath: FrameworkParameter = parameterOf(RouteModule, "static", "path")
  val RouteStaticPage: FrameworkParameter = parameterOf(RouteModule, "static", "page")
  val RoutePattern: FrameworkParameter = parameterOf(RouteForClass, "apply", "pattern")
  val RouteBuild: FrameworkParameter = parameterOf(RouteForClass, "apply", "build")

  val ActionBuilderForms: Set[String] = memberForms("marcel.page.ActionHandle$package$", "action")
  val FormBuilderForms: Set[String] = memberForms("marcel.page.CommandFormHandle$package$", "form")
  val QueryBuilderForms: Set[String] = memberForms("marcel.page.QueryHandle$package$", "query")
  val LiveQueryWatchForms: Set[String] = memberForms("marcel.page.Live$package$", "watch")
  val CommandHandleBuilderForms: Set[String] = ActionBuilderForms ++ FormBuilderForms

  // Count empty literals without evaluating app code during durability checks.
  val NilForms: Set[String] =
    Set("scala.collection.immutable.Nil", "scala.package.Nil", "scala.package$.Nil")
  val NotImplementedForms: Set[String] = memberForms("scala.Predef$", "???")

  val ListEmptyForms: Set[String] =
    memberForms(classOf[List[?]].getName + "$", "empty")
  val ListApplyForms: Set[String] =
    memberForms(classOf[List[?]].getName + "$", "apply") + s"$IterableFactory.apply"

  val MarcelAppConstructor: FrameworkMethod =
    FrameworkMethod(s"${FrameworkMarker.MarcelApp.fullName}.<init>")
  val MarcelAppAccess: FrameworkParameter = MarcelAppConstructor.parameter("access")

  // The generated ContractAccess value is built from these framework members.
  private def appAccessMember(owner: String, member: String): FrameworkMethod =
    FrameworkMethod(s"${classOf[marcel.appaccess.DeclaredAccess].getPackageName}.$owner.$member")

  val DeclaredAccessApply: FrameworkMethod = appAccessMember("DeclaredAccess", "apply")
  val DeclaredAccessPolicy: FrameworkParameter = DeclaredAccessApply.parameter("policy")
  val DeclaredAccessBuilderRoles: FrameworkParameter =
    DeclaredAccessApply.parameter("builderRoles")
  val AccessPolicyApply: FrameworkMethod = appAccessMember("AccessPolicy", "apply")
  val AccessPolicyEntry: FrameworkParameter = AccessPolicyApply.parameter("entry")
  val AccessPolicyApproval: FrameworkParameter = AccessPolicyApply.parameter("approval")
  val AccessPolicyAuthorities: FrameworkParameter = AccessPolicyApply.parameter("authorities")
  val EntryInviteOnly: FrameworkMethod = appAccessMember("EntryPolicy", "InviteOnly")
  val EntryOpenSignUp: FrameworkMethod = appAccessMember("EntryPolicy.OpenSignUp", "apply")
  val EntryOpenSignUpRoles: FrameworkParameter = EntryOpenSignUp.parameter("initialRoles")
  val EntryApprovalRequired: FrameworkMethod =
    appAccessMember("EntryPolicy.ApprovalRequired", "apply")
  val EntryApprovalRequiredRoles: FrameworkParameter =
    EntryApprovalRequired.parameter("approvedRoles")
  val AdmissionRolesNone: FrameworkMethod = appAccessMember("AdmissionRoles", "none")
  val AdmissionRolesApply: FrameworkMethod = appAccessMember("AdmissionRoles", "apply")
  val AdmissionRolesRoles: FrameworkParameter = AdmissionRolesApply.parameter("roles")
  val ApprovalUndeclared: FrameworkMethod = appAccessMember("ApprovalAuthority", "Undeclared")
  val ApprovalDeclaredFor: FrameworkMethod = appAccessMember("ApprovalAuthority", "declaredFor")
  val ApprovalDeclaredForRole: FrameworkParameter = ApprovalDeclaredFor.parameter("role")
  val ApprovalDeclaredForRoles: FrameworkParameter = ApprovalDeclaredFor.parameter("roles")
  val PeopleAuthorityApply: FrameworkMethod = appAccessMember("PeopleAuthority", "apply")
  val PeopleAuthorityRole: FrameworkParameter = PeopleAuthorityApply.parameter("role")
  val PeopleAuthorityGrants: FrameworkParameter = PeopleAuthorityApply.parameter("grants")
  val PeopleGrantsApply: FrameworkMethod = appAccessMember("PeopleGrants", "apply")
  val PeopleGrantsCanInvite: FrameworkParameter = PeopleGrantsApply.parameter("canInvite")
  val PeopleGrantsAssignableRoles: FrameworkParameter =
    PeopleGrantsApply.parameter("assignableRoles")
  val PeopleGrantsManagement: FrameworkParameter = PeopleGrantsApply.parameter("management")

  val ManagementReachCases: Map[FrameworkMethod, marcel.appaccess.ManagementReach] =
    marcel.appaccess.ManagementReach.values.toList
      .map(reach => appAccessMember("ManagementReach", reach.toString) -> reach)
      .toMap

  val MarcelScopePermission: FrameworkMethod =
    FrameworkMethod(s"${FrameworkMarker.MarcelScope.fullName}.permission")

  /** The framework members the access reader names, held to the framework. */
  val AccessDeclarationMembers: Set[FrameworkMethod] =
    Set(
      DeclaredAccessApply,
      AccessPolicyApply,
      EntryInviteOnly,
      EntryOpenSignUp,
      EntryApprovalRequired,
      AdmissionRolesNone,
      AdmissionRolesApply,
      ApprovalUndeclared,
      ApprovalDeclaredFor,
      PeopleAuthorityApply,
      PeopleGrantsApply,
      MarcelScopePermission
    ) ++ ManagementReachCases.keySet

  /** Access methods whose every parameter the reader decodes. */
  val FullyReadAccessMethods: Set[FrameworkMethod] = Set(
    DeclaredAccessApply,
    AccessPolicyApply,
    EntryOpenSignUp,
    EntryApprovalRequired,
    AdmissionRolesApply,
    ApprovalDeclaredFor,
    PeopleAuthorityApply,
    PeopleGrantsApply
  )

  // Conformance checks that each method still declares these parameters.
  val ParametersReadByName: List[FrameworkParameter] =
    List(
      AtBuilderField,
      AtBuilderKey,
      AlreadyPastPolicy,
      WriteConstraintRuleId,
      WriteConstraintCode,
      WriteConstraintVerbs,
      WriteConstraintFields,
      TransitionsField,
      TransitionsInitial,
      TransitionsTransitions,
      TransitionsTerminal,
      TransitionName,
      TransitionFrom,
      TransitionTo,
      TransitionAccess,
      TransitionGuard,
      RoutesEntries,
      RouteStaticPath,
      RouteStaticPage,
      RoutePattern,
      RouteBuild,
      EffectCapturedDeliveryMode,
      EffectMaterializedDeliveryMode,
      MarcelAppAccess,
      DeclaredAccessPolicy,
      DeclaredAccessBuilderRoles,
      AccessPolicyEntry,
      AccessPolicyApproval,
      AccessPolicyAuthorities,
      EntryOpenSignUpRoles,
      EntryApprovalRequiredRoles,
      AdmissionRolesRoles,
      ApprovalDeclaredForRole,
      ApprovalDeclaredForRoles,
      PeopleAuthorityRole,
      PeopleAuthorityGrants,
      PeopleGrantsCanInvite,
      PeopleGrantsAssignableRoles,
      PeopleGrantsManagement
    ) ++ ErrorCodeParameters.map((parameter, _) => parameter) ++
      TemporalDirection.values.toList.flatMap(direction =>
        List(shiftDuration(direction), stepDuration(direction))
      )

  // List type names; check term forms and prefixes separately.
  val allTypeFqns: List[String] =
    FrameworkMarker.values.toList.filterNot(_.isScalaJsOnly).map(_.fullName)
