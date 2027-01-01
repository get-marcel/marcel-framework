package marcel.cli.scaffold

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.cli.workspace.*

enum ScaffoldOutcome:
  case Scaffolded(written: List[FileChange], found: List[Diagnostic])

  /** The contract's roles could not be declared, so no declaration was scaffolded. */
  case RolesRefused(refusal: Diagnostic)

  def changes: List[FileChange] = this match
    case Scaffolded(written, _) => written
    case RolesRefused(_) => Nil

  def issues: List[Diagnostic] = this match
    case Scaffolded(_, found) => found
    case RolesRefused(refusal) => List(refusal)

object SourceScaffolder:
  def addMissing(
      workspace: WorkspaceLayout,
      contract: Contract,
      actual: AppContractSnapshot
  ): ScaffoldOutcome =
    val scaffoldContext = ScaffoldContext(contract, actual)
    val sources = WorkspaceSourceSnapshot.read(workspace)
    ScaffoldSourceSupport.materializeRoles(workspace, scaffoldContext) match
      case Left(refusal) => ScaffoldOutcome.RolesRefused(refusal)
      case Right(roleChanges) =>
        addDeclarations(workspace, contract, scaffoldContext, sources, roleChanges)

  private def addDeclarations(
      workspace: WorkspaceLayout,
      contract: Contract,
      scaffoldContext: ScaffoldContext,
      sources: WorkspaceSourceSnapshot,
      roleChanges: List[FileChange]
  ): ScaffoldOutcome =
    val (active, activeIssues) = ActiveSourceScaffolder.addMissing(workspace, scaffoldContext) match
      case applied: ActiveSourceScaffolder.Result.Applied => (applied, Nil)
      case ActiveSourceScaffolder.Result.Skipped(issues) =>
        (
          ActiveSourceScaffolder.Result.nothingApplied(scaffoldContext.existingSchemaEntityRefs),
          issues.toList
        )
    val existingEntities = scaffoldContext.existingEntityRefs ++ active.entities
    val existingEnums = scaffoldContext.existingEnumRefs ++ active.enums
    val existingOperations = scaffoldContext.existingOperationRefs ++ active.operations
    val schemaEntityRefs = active.schemaEntities
    // TASTy is the authority for whether a declaration exists.
    def declared(ref: String): Boolean = scaffoldContext.isDeclared(ref)

    val skeletonTestFileChanges =
      ScaffoldSourceSupport.materializeSkeletonTestFiles(workspace, scaffoldContext)

    val orphanDoors =
      orphanDoorsOf(contract, ref => existingOperations(ref) || declared(ref))

    val pendingEnums = contract.document.model.enums
      .filter(e => !existingEnums(e.ref) && !declared(e.ref))
    val pendingEntities = scaffoldableEntities(contract, scaffoldContext, existingEntities)
    val pendingOperations = scaffoldableOperations(contract, scaffoldContext, existingOperations)
    val pendingProducts = derivedProducts(pendingEntities, pendingOperations, scaffoldContext)
    val pendingShapes = pendingOperations
      .flatMap(_.args.collect { case argument: PatchArgument => argument.patch })
      .distinctBy(_.shape)
      .filterNot(patch => declared(patch.shape))
    val sharedBlocks =
      pendingEnums.map(renderEnum) ++
        pendingProducts.map(renderDerivedProduct(_, scaffoldContext)) ++
        pendingShapes.map(renderPatchShape(_, scaffoldContext)) ++
        pendingEntities.map(renderEntity(_, scaffoldContext, schemaEntityRefs)) ++
        pendingOperations.map(renderOperation(_, scaffoldContext)) ++
        orphanDoors.map((entity, transition) =>
          renderTransitionDoor(entity, transition, scaffoldContext)
        )
    val pendingHandlerCases = contract.document.operations
      .filter(operation =>
        scaffoldContext.operationsByRef.get(operation.ref).forall(_.handler.isEmpty) &&
          !active.handlers(DerivedProducts.handlerName(operation.ref))
      )
    val handlerBlocks = (pendingHandlerCases.map(value =>
      renderHandler(value, scaffoldContext, applicableRules(value, contract))
    ) ++
      orphanDoors.map((entity, transition) =>
        renderTransitionDoorHandler(entity, transition, contract.attachedRules(transition))
      ))
      .filterNot { case (name, _) => declared(name) }
    val existingPages = scaffoldContext.existingNavigationRefs
    val staticPageRoutes = scaffoldContext.snapshot.staticPageRoutes.toSet
    val pageBlocks = contract.document.navigations
      .filter(page =>
        !existingPages(page.ref) && !staticPageRoutes(page.route) && !declared(page.ref)
      )
      .map(renderPage(_, contract))
    val lifecycleBlocks = lifecyclePendingBlocks(sources, contract, scaffoldContext)
    val testBlocks = contractTestBlocks(sources, contract, scaffoldContext, active)
    val pendingTemporalRules = contract.document.temporalRules
      .filter { rule =>
        val entityRef = contract.entity(rule).ref
        val keys = rule.action match
          case _: TemporalAction.Emit => List(rule.key)
          case TemporalAction.Escalate(steps) =>
            steps.toList.map(step => s"${rule.key}/${step.key}")
        keys.forall(key => !scaffoldContext.existingTemporalRules((entityRef, key)))
      }
    val temporalBlocks = pendingTemporalRules.map(renderTemporalRule(_, contract))
    val relationshipChanges = ScaffoldSourceSupport.addBackReferencesToExistingTargets(
      workspace,
      scaffoldContext,
      schemaEntityRefs,
      pendingEntities.map(_.ref).toSet ++ active.entities
    )
    val changes =
      roleChanges ++ active.changes ++ skeletonTestFileChanges ++ relationshipChanges ++ List(
        appendBlocks(workspace, ScaffoldTarget.Declarations, sharedBlocks),
        appendBlocks(workspace, ScaffoldTarget.Handlers, handlerBlocks),
        appendBlocks(workspace, ScaffoldTarget.Pages, pageBlocks),
        appendBlocks(workspace, ScaffoldTarget.LifecycleObligations, lifecycleBlocks),
        appendBlocks(workspace, ScaffoldTarget.ContractTests, testBlocks),
        appendBlocks(workspace, ScaffoldTarget.TemporalRules, temporalBlocks)
      ).flatten
    ScaffoldOutcome.Scaffolded(changes, activeIssues)

  /** Scaffold orphan edges; owned transitions use their command as the door. */
  private def orphanDoorsOf(
      contract: Contract,
      isRefTaken: String => Boolean
  ): List[(Entity, Transition)] =
    contract.document.transitions.filter((entity, transition) =>
      !contract.document.isDriven(entity.id, transition.id) && !isRefTaken(transition.ref)
    )

  /** Only orphan transitions need lifecycle placeholders. */
  private def lifecyclePendingBlocks(
      sources: WorkspaceSourceSnapshot,
      contract: Contract,
      scaffoldContext: ScaffoldContext
  ): List[(String, String)] =
    for
      entity <- contract.document.model.entities
      lifecycle <- entity.lifecycle.toList
      if needsLifecycleObligation(entity, lifecycle, contract) &&
        lifecycle.transitions.exists(value =>
          !scaffoldContext.isTransitionPossiblyDeclared(entity.ref, value.id)
        ) &&
        !sources.hasMarker(ObligationMarker.lifecycle(entity.ref))
    yield
      val orphanTransitions =
        lifecycle.transitions.filterNot(value => contract.document.isDriven(entity.id, value.id))
      val ownedNotes = lifecycle.transitions.collect {
        case value if contract.document.isDriven(entity.id, value.id) =>
          val owning = contract.document.drivers(entity.id, value.id)
          s"// ${value.id} <- ${owning.map(_.ref).mkString(", ")}"
      }
      renderLifecyclePending(
        entity,
        orphanTransitions.flatMap(contract.attachedRules).distinctBy(_.id),
        orphanTransitions.exists(transition => !transition.access.isLiteral),
        ownedNotes
      )

  private def needsLifecycleObligation(
      entity: Entity,
      lifecycle: Lifecycle,
      contract: Contract
  ): Boolean =
    lifecycle.transitions
      .filterNot(value => contract.document.isDriven(entity.id, value.id))
      .exists(transition =>
        !transition.access.isLiteral ||
          contract.attachedRules(transition).nonEmpty
      )

  private def contractTestBlocks(
      sources: WorkspaceSourceSnapshot,
      contract: Contract,
      scaffoldContext: ScaffoldContext,
      active: ActiveSourceScaffolder.Result.Applied
  ): List[(String, String)] =
    def hasNoHandwrittenDeclaration(value: UseCase): Boolean = value match
      case _: UseCase.Navigation =>
        !scaffoldContext.existingNavigationRefs(value.ref) && !scaffoldContext.isDeclared(value.ref)
      case _: UseCase.Operation =>
        active.operations(value.ref) ||
        (!scaffoldContext.existingOperationRefs(value.ref) && !scaffoldContext.isDeclared(
          value.ref
        ))

    val caseTests = contract.document.allCases
      .filter(value =>
        !sources.hasMarker(ObligationMarker.contractTest(value.id)) &&
          hasNoHandwrittenDeclaration(value)
      )
      .map(renderTest(_, contract))
    val transitionTests = contract.document.model.entities.flatMap(entity =>
      entity.lifecycle.toList.flatMap(lifecycle =>
        lifecycle.transitions
          .filterNot(value =>
            scaffoldContext.isTransitionPossiblyDeclared(entity.ref, value.id) ||
              sources.hasMarker(
                ObligationMarker.contractTest(
                  ObligationMarker.transitionObligationId(entity.id, value.id)
                )
              )
          )
          .map(renderTransitionTest(contract, entity, lifecycle, _))
      )
    )
    caseTests ++ transitionTests

  private def scaffoldableEntities(
      contract: Contract,
      scaffoldContext: ScaffoldContext,
      existing: Set[String]
  ): List[Entity] =
    val blocked = scaffoldContext.derivedNamesTaken
    contract.document.model.entities.filter(entity =>
      !existing(entity.ref) && !scaffoldContext.isDeclared(entity.ref) &&
        !DerivedProducts.ofEntity(entity).exists(product => blocked.contains(product.name))
    )

  private def scaffoldableOperations(
      contract: Contract,
      scaffoldContext: ScaffoldContext,
      existing: Set[String]
  ): List[UseCase.Operation] =
    val blocked = scaffoldContext.derivedNamesTaken
    contract.document.operations.filter(operation =>
      !existing(operation.ref) && !scaffoldContext.isDeclared(operation.ref) &&
        !DerivedProducts.ofOperation(operation).exists(product => blocked.contains(product.name)) &&
        operation.args.forall {
          case patch: PatchArgument => scaffoldContext.canSpellPatch(patch.patch)
          case _: Field => true
        }
    )

  /** Existing products keep their names; pending shapes use derived names. */
  private def derivedProducts(
      entities: List[Entity],
      operations: List[UseCase.Operation],
      scaffoldContext: ScaffoldContext
  ): List[DerivedProduct] =
    val declaredProductRefs = scaffoldContext.snapshot.products.map(_.ref).toSet
    (entities.flatMap(DerivedProducts.ofEntity) ++ operations.flatMap(DerivedProducts.ofOperation))
      .distinctBy(_.name)
      .filterNot(product => declaredProductRefs(product.name))

  /** Each pending shell as `path:line: marcel-pending: ref`. */
  def pending(sources: WorkspaceSourceSnapshot): List[String] =
    for
      file <- sources.files
      marked <- file.markedLines
      if marked.marker.kind == ObligationMarker.Kind.Pending
    yield s"${file.path}:${marked.line}: ${marked.marker.text}"

  def missingObligationMarkers(
      sources: WorkspaceSourceSnapshot,
      contract: Contract
  ): List[Diagnostic] =
    trackedObligations(contract).collect {
      case obligation
          if sources.hasMarker(obligation.ownership) && !sources.hasMarker(obligation.evidence) =>
        Diagnostic(
          DriftCode.MissingContractObligationMarker,
          obligation.contractPath,
          s"missing completion evidence marker '${obligation.evidence.text}'",
          hint = Some(
            "Run marcel app scaffold, implement the generated obligation, and preserve its " +
              "marcel-contract marker."
          )
        )
    }

  private final case class TrackedObligation(
      evidence: ObligationMarker,
      contractPath: String,
      ownership: ObligationMarker
  )

  private def trackedObligations(contract: Contract): List[TrackedObligation] =
    val useCaseTests = contract.document.allCases.map(value =>
      TrackedObligation(
        ObligationMarker.contractTest(value.id),
        s"useCases.${value.id}",
        ObligationMarker.ownership(value.id)
      )
    )
    val transitionTests = for
      entity <- contract.document.model.entities
      lifecycle <- entity.lifecycle.toList
      transition <- lifecycle.transitions
    yield TrackedObligation(
      ObligationMarker.contractTest(
        ObligationMarker.transitionObligationId(entity.id, transition.id)
      ),
      s"model.entities.${entity.id}.lifecycle.transitions.${transition.id}",
      transitionOwnership(entity, transition)
    )
    val lifecyclePolicies = for
      entity <- contract.document.model.entities
      lifecycle <- entity.lifecycle.toList
      if needsLifecycleObligation(entity, lifecycle, contract)
    yield TrackedObligation(
      ObligationMarker.lifecycle(entity.ref),
      s"model.entities.${entity.id}.lifecycle",
      ObligationMarker.ownership(lifecyclePendingRef(entity))
    )
    useCaseTests ++ transitionTests ++ lifecyclePolicies

  private def transitionOwnership(entity: Entity, transition: Transition): ObligationMarker =
    ObligationMarker.ownership(
      s"${ObligationMarker.transitionObligationId(entity.id, transition.id)} (${transition.ref})"
    )

  private def lifecyclePendingRef(entity: Entity): String = s"lifecycle:${entity.ref}"

  /** scala-cli reads platform directives per source file. */
  private enum ScaffoldPlatform(val fileHeader: String):
    case CrossCompiled extends ScaffoldPlatform("package app\n")
    case JvmOnly extends ScaffoldPlatform("//> using target.platform jvm\n\npackage app\n")
    case ScalaJsOnly extends ScaffoldPlatform("//> using target.platform scala-js\n\npackage app\n")

  // The initial import block must cover later appends.
  private final case class PendingImports(wildcards: List[String], named: Set[ImportedName]):
    def declarations: List[String] =
      (wildcards.map(scope => s"import $scope.*") ++ ImportedName.declarations(named)).sorted

  private object PendingImports:
    def wildcardsOf(names: ImportedName*): List[String] = names.map(_.packageName).toList

  private val DurationInt =
    ImportedName.termBeside(classOf[scala.concurrent.duration.FiniteDuration], "DurationInt")

  private enum ScaffoldTarget(
      root: SourceRoot,
      file: String,
      val platform: ScaffoldPlatform,
      val imports: PendingImports
  ):
    case Declarations
        extends ScaffoldTarget(
          SourceRoot.Shared,
          "MarcelContractPending.scala",
          ScaffoldPlatform.CrossCompiled,
          PendingImports(
            PendingImports.wildcardsOf(
              FrameworkNames.MarcelCodec,
              FrameworkNames.Entity,
              FrameworkNames.MarcelEntity,
              FrameworkNames.AccessRule,
              FrameworkNames.LiveQuerySpec,
              FrameworkNames.Term.draft.imported,
              FrameworkNames.NonEmptyString
            ),
            SemanticTypes.platformNames + FrameworkNames.Clock
          )
        )
    case Handlers
        extends ScaffoldTarget(
          SourceRoot.Jvm,
          "MarcelContractPendingHandlers.scala",
          ScaffoldPlatform.JvmOnly,
          PendingImports(
            PendingImports.wildcardsOf(
              FrameworkNames.OperationError,
              FrameworkNames.User,
              FrameworkNames.LiveQueryHandler,
              FrameworkNames.NonEmptyString
            ),
            SemanticTypes.platformNames
          )
        )
    case Pages
        extends ScaffoldTarget(
          SourceRoot.Js,
          "pages/MarcelContractPendingPages.scala",
          ScaffoldPlatform.ScalaJsOnly,
          PendingImports(
            List("marcel.page", "tyrian", "tyrian.Html") ++
              PendingImports.wildcardsOf(FrameworkNames.User, FrameworkNames.Viewer),
            Set.empty
          )
        )
    case LifecycleObligations
        extends ScaffoldTarget(
          SourceRoot.Shared,
          "MarcelContractPendingLifecycle.scala",
          ScaffoldPlatform.CrossCompiled,
          PendingImports(Nil, Set.empty)
        )
    case ContractTests
        extends ScaffoldTarget(
          SourceRoot.Test,
          "MarcelContractPendingSpec.scala",
          ScaffoldPlatform.JvmOnly,
          PendingImports(Nil, Set(ImportedName.outsideCli("munit", "FunSuite")))
        )
    case TemporalRules
        extends ScaffoldTarget(
          SourceRoot.Shared,
          "MarcelContractPendingTemporalRules.scala",
          ScaffoldPlatform.CrossCompiled,
          PendingImports(
            PendingImports.wildcardsOf(FrameworkNames.TemporalRule, FrameworkNames.AsyncWriteScope),
            Set(DurationInt)
          )
        )

    def relativePath: String = root.path(file)

    def newFile: String = s"${platform.fileHeader}\n${imports.declarations.mkString("\n")}\n"

  private def appendBlocks(
      workspace: WorkspaceLayout,
      target: ScaffoldTarget,
      blocks: List[(String, String)]
  ): Option[FileChange] =
    val existing = workspace.read(target.relativePath)
    val pendingRefs = existing.toList
      .flatMap(_.linesIterator.flatMap(ObligationMarker.parse))
      .collect { case ObligationMarker(ObligationMarker.Kind.Pending, ref) => ref }
      .toSet
    val additions = blocks.filterNot { case (ref, _) => pendingRefs(ref) }
    Option.when(additions.nonEmpty) {
      val before = existing.getOrElse(target.newFile)
      workspace.write(
        target.relativePath,
        ScaffoldRendering.appendBlocks(before, additions.map(_._2))
      )
      FileChange(target.relativePath, FileChangeKind.Scaffold, additions.map(_._1))
    }

  private def pendingBlock(ref: String, body: String): (String, String) =
    ref -> s"${ObligationMarker.pending(ref).render}\n$body"

  private def renderEnum(value: ContractEnum): (String, String) =
    pendingBlock(
      value.ref,
      s"${ManagedComments.enumBlock(value)}\n${ScaffoldRendering.enumDeclaration(value)}"
    )

  /** Names an anonymous product from its contract position. */
  private def renderDerivedProduct(
      value: DerivedProduct,
      scaffoldContext: ScaffoldContext
  ): (String, String) =
    val fields = ScaffoldRendering.argumentLines(value.fields, value.name, scaffoldContext)
    pendingBlock(
      value.name,
      s"""case class ${value.name}(
${fields.mkString(",\n")}
) derives MarcelCodec"""
    )

  private def renderPatchShape(
      patch: PatchOf,
      scaffoldContext: ScaffoldContext
  ): (String, String) =
    pendingBlock(
      patch.shape,
      ScaffoldRendering.patchShapeDeclaration(
        patch,
        scaffoldContext.contract.entity(patch),
        scaffoldContext
      )
    )

  /** The managed block sits right above the declaration so refresh finds it. */
  private def renderEntity(
      value: Entity,
      scaffoldContext: ScaffoldContext,
      schemaEntityRefs: Set[String]
  ): (String, String) =
    pendingBlock(
      value.ref,
      ScaffoldRendering.entityDeclarations(
        value,
        ScaffoldRendering.plainCompanion(value.ref),
        Some(ManagedComments.entityBlock(value)),
        scaffoldContext,
        schemaEntityRefs
      )
    )

  private def renderOperation(
      value: UseCase.Operation,
      scaffoldContext: ScaffoldContext
  ): (String, String) =
    val accessExpression =
      ScaffoldRendering.accessExpression(value.access, value.ref, scaffoldContext.contract.scopes)
    val body = value match
      case command: UseCase.Command =>
        ScaffoldRendering.commandSpec(
          value.ref,
          value.args,
          value.access,
          accessExpression,
          validation = "???",
          optimisticHint = "???",
          canOverwriteNewerData = scaffoldContext.contract.argumentsUpdatingRows(command).nonEmpty,
          scaffoldContext
        )
      case query: UseCase.Query =>
        val fields = ScaffoldRendering.argumentLines(value.args, value.ref, scaffoldContext)
        val result = scaffoldContext.renderResult(query)
        val spec = query match
          case _: UseCase.ExternalQuery =>
            s"${ScaffoldRendering.queryAlias(value.access)}[${value.ref}, $result]"
          case _: UseCase.LiveQuery =>
            ScaffoldRendering.liveQuerySpec(value.access, value.ref, result)
        s"""case class ${value.ref}(
${fields.mkString(",\n")}
) derives MarcelCodec

object ${value.ref} extends $spec:
  def access = $accessExpression"""
    pendingBlock(
      value.ref,
      s"${ManagedComments.useCaseBlock(value, scaffoldContext.contract)}\n$body"
    )

  private def renderHandler(
      value: UseCase.Operation,
      scaffoldContext: ScaffoldContext,
      rules: List[Rule]
  ): (String, String) =
    val name = DerivedProducts.handlerName(value.ref)
    val proof = ScaffoldRendering.proofType(value.access)
    // Existing operations determine their handler argument and result types.
    val declared = scaffoldContext.operationsByRef.get(value.ref)
    val argsType = declared.flatMap(_.argumentRef).getOrElse(value.ref)
    def resultOf(query: UseCase.Query): String =
      declared
        .flatMap(_.resultType)
        .map(_.sourceSpelling)
        .getOrElse(scaffoldContext.renderResult(query))
    val declaration = value match
      case _: UseCase.Command =>
        s"""object $name extends Handler(${value.ref}):
  def handle(args: $argsType, @annotation.unused proof: $proof, @annotation.unused ports: CommandPorts)(using
      @annotation.unused db: Db
  ) = ???"""
      case externalQuery: UseCase.ExternalQuery =>
        s"""object $name extends ServerQuery(${value.ref}):
  def run(args: $argsType, @annotation.unused proof: $proof, @annotation.unused ports: CommandPorts)(using
      @annotation.unused db: Db
  ): Either[OperationError, ${resultOf(externalQuery)}] = ???"""
      case liveQuery: UseCase.LiveQuery if value.access == Access.Public =>
        s"""object $name extends PublicLiveQueryHandler(${value.ref}):
  def run(args: $argsType)(using @annotation.unused db: Db): ${resultOf(liveQuery)} = ???"""
      case liveQuery: UseCase.LiveQuery =>
        s"""object $name extends LiveQueryHandler(${value.ref}):
  def run(args: $argsType, @annotation.unused actor: User)(using
      @annotation.unused db: Db
  ): ${resultOf(liveQuery)} = ???"""
    val todos = renderRuleTodos(rules)
    pendingBlock(name, s"""$todos${if todos.nonEmpty then "\n" else ""}$declaration""")

  private def renderPage(value: UseCase.Navigation, contract: Contract): (String, String) =
    val viewer =
      if value.access == Access.Public then "@annotation.unused viewer: Viewer"
      else "@annotation.unused user: User"
    val liveReads = contract
      .usedQueries(value)
      .collect { case liveQuery: UseCase.LiveQuery =>
        s"    // TODO: render ${liveQuery.ref}.watch(args).\n"
      }
      .mkString
    val edits = contract
      .triggeredCommands(value)
      .filter(_.patchArguments.nonEmpty)
      .map(command => s"    // TODO: edit through ${command.ref}.form.editing.\n")
    // Keep the route note outside the managed block so refresh preserves it.
    pendingBlock(
      value.ref,
      s"""// Contract route to wire in shared/AppPaths.scala and js/AppRoutes.scala: ${value.route}.
${ManagedComments.useCaseBlock(value, contract)}
object ${value.ref}:
  case class Model()
  val init: Model = Model()

  enum Msg:
    case NoOp

  def update(
      model: Model,
      @annotation.unused db: Db,
      $viewer,
      @annotation.unused authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.NoOp => (model, PageEffect.None)

  def view(
      @annotation.unused model: Model,
      @annotation.unused db: Db,
      $viewer,
      @annotation.unused authContext: AuthContext
  ): Html[Msg] =
$liveReads${edits.mkString}    div()(text("TODO: implement ${value.title}"))"""
    )

  /** Generate an explicit command for transitions without a use-case owner. */
  private def renderTransitionDoor(
      entity: Entity,
      transition: Transition,
      scaffoldContext: ScaffoldContext
  ): (String, String) =
    val ref = transition.ref
    val transitionName = ScalaIdentifier.render(ScalaIdentifier.camel(transition.id))
    val command = ScaffoldRendering.commandSpec(
      ref,
      List(Field("id", "Id", ValueShape.Reference(entity.id))),
      transition.access,
      ScaffoldRendering
        .accessExpression(transition.access, ref, scaffoldContext.contract.scopes),
      validation = "???",
      optimisticHint = s"List(${entity.ref}.$transitionName.draft(args.id))",
      canOverwriteNewerData = false,
      scaffoldContext
    )
    pendingBlock(
      ref,
      s"""// Reserved door for ${entity.id}.lifecycle.${transition.id}: no use case owns this edge (no
// {kind: transition} effect), so its wire command is generated explicitly with the contract's
// transition access. The writer still enforces edge legality on every write path.
$command"""
    )

  private def renderTransitionDoorHandler(
      entity: Entity,
      transition: Transition,
      rules: List[Rule]
  ): (String, String) =
    val name = DerivedProducts.handlerName(transition.ref)
    val proof = ScaffoldRendering.proofType(transition.access)
    val todos = renderRuleTodos(rules)
    pendingBlock(
      name,
      s"""// Handler for the generated ${entity.id}.lifecycle.${transition.id} door.
$todos${if todos.nonEmpty then "\n" else ""}object $name extends Handler(${transition.ref}):
  def handle(args: ${transition.ref}, @annotation.unused proof: $proof, @annotation.unused ports: CommandPorts)(using
      @annotation.unused db: Db
  ) = ???"""
    )

  private def renderLifecyclePending(
      entity: Entity,
      rules: List[Rule],
      needsHandwrittenGuard: Boolean,
      ownedNotes: List[String]
  ): (String, String) =
    val ref = lifecyclePendingRef(entity)
    val accessTodo = Option.when(needsHandwrittenGuard)(
      "// TODO lifecycle access/guard: replace the compile-safe lifecycle placeholder with the contract policy."
    )
    val todos =
      accessTodo.toList ++ renderRuleTodos(rules).linesIterator.toList ++ ownedNotes
    pendingBlock(
      ref,
      s"""${ObligationMarker.lifecycle(entity.ref).render}
${ObligationMarker.ownership(ref).render}
${todos.mkString("\n")}
private object ${entity.ref}LifecycleContractPending"""
    )

  private[cli] def checklistFor(value: UseCase, contract: Contract): List[String] =
    val happyPath =
      s"happy path: ${value.title}" + value.postcondition.map(post => s" — $post").getOrElse("")
    val (happy, effects) = value match
      case page: UseCase.Navigation => (List(s"page renders at ${page.route}"), Nil)
      case command: UseCase.Command =>
        (List(happyPath), command.effects.toList.map(effect => s"effect ${describeEffect(effect)}"))
      case _: UseCase.Query => (List(happyPath), Nil)
    val (accessProof, ruleProof) = value match
      case liveQuery: UseCase.LiveQuery =>
        (" (scenario with .watchExpecting)", s" (unit test of ${liveQuery.ref}.access)")
      case _ => ("", "")
    val access = value.access match
      case Access.Public => Nil
      case other =>
        List(s"access: callers outside '${other.kind.wireName}' are rejected$accessProof")
    val ruleItems = applicableRules(value, contract)
      .map(rule => s"rule ${rule.id}: ${rule.title} — ${ruleObligation(rule)}$ruleProof")
    happy ++ effects ++ access ++ ruleItems

  private[cli] def transitionChecklistFor(
      contract: Contract,
      entity: Entity,
      lifecycle: Lifecycle,
      transition: Transition
  ): List[String] =
    val states = contract.enumeration(lifecycle).values.toList.map(_.id)
    val illegal = states.filterNot(state => transition.from.toList.contains(state))
    val edge =
      s"allows ${transition.id} from ${transition.from.toList.mkString(", ")} to ${transition.to}"
    val complement =
      if illegal.isEmpty then "no other source states exist"
      else s"rejects ${transition.id} from ${illegal.mkString(", ")}"
    val door = contract.document.drivers(entity.id, transition.id) match
      case Nil =>
        s"access: callers outside '${transition.access.kind.wireName}' cannot run ${transition.ref}"
      case owning =>
        s"door(s) ${owning.map(_.ref).mkString(", ")}: prove each enforces its declared access on this edge"
    val ruleItems = contract
      .attachedRules(transition)
      .map(rule => s"rule ${rule.id}: ${rule.title} — ${ruleObligation(rule)}")
    List(edge, complement, door) ++ ruleItems

  /** Require tests to prove the declared deadline boundary. */
  private[cli] def ruleObligation(rule: Rule): String =
    rule.enforcement.collectFirst { case window: Enforcement.MinTimeBefore => window } match
      case None => "prove the rejection"
      case Some(window) =>
        val notice = window.atLeast.unit.prose(window.atLeast.amount)
        s"prove the boundary: exactly $notice before ${window.anchor} is still allowed, " +
          "a moment later is not"

  private def describeEffect(effect: Effect): String =
    val cardinality =
      s"${effect.cardinality.min}..${effect.cardinality.max.map(_.toString).getOrElse("n")}"
    effect match
      case create: Effect.Create =>
        val state = create.state.map(value => s" in state $value").getOrElse("")
        s"create ${create.entity}$state ($cardinality)"
      case update: Effect.Update => s"update ${update.entity} ($cardinality)"
      case delete: Effect.Delete => s"delete ${delete.entity} ($cardinality)"
      case transition: Effect.Transition =>
        s"transition ${transition.entity}.${transition.transition} ($cardinality)"
      case emit: Effect.EmitEvent => s"emit-event ${emit.ref} ($cardinality)"
      case request: Effect.RequestEffect => s"request-effect ${request.ref} ($cardinality)"

  private def renderTest(value: UseCase, contract: Contract): (String, String) =
    renderContractTest(
      s"test:${value.id}",
      value.id,
      ObligationMarker.ownership(value.id),
      checklistFor(value, contract),
      s"${value.ref}ContractTestPending"
    )

  private def renderTransitionTest(
      contract: Contract,
      entity: Entity,
      lifecycle: Lifecycle,
      value: Transition
  ): (String, String) =
    renderContractTest(
      s"test:transition:${entity.id}:${value.id}",
      ObligationMarker.transitionObligationId(entity.id, value.id),
      transitionOwnership(entity, value),
      transitionChecklistFor(contract, entity, lifecycle, value),
      value.ref.stripSuffix("Command") + "LifecycleContractTest"
    )

  private def renderContractTest(
      ref: String,
      obligationId: String,
      ownership: ObligationMarker,
      checklist: List[String],
      className: String
  ): (String, String) =
    val testName = ScaffoldRendering.stringLiteral(ObligationMarker.pendingTestName(obligationId))
    pendingBlock(
      ref,
      s"""${ObligationMarker.contractTest(obligationId).render}
${ownership.render}
// CHECKLIST — contract obligations for '$obligationId'; prove each with a real test:
${checklist.map(item => s"// - $item").mkString("\n")}
final class $className extends FunSuite:
  test($testName):
    fail("checklist above not implemented")"""
    )

  private def applicableRules(value: UseCase, contract: Contract): List[Rule] =
    // An owning use case carries its transition's rules.
    val drivenTransitionRules = value match
      case command: UseCase.Command =>
        command.effects.toList.flatMap {
          case effect: Effect.Transition => contract.attachedRules(contract.transition(effect))
          case _ => Nil
        }
      case _: UseCase.Query | _: UseCase.Navigation => Nil
    (contract.attachedRules(value) ++ drivenTransitionRules).distinctBy(_.id)

  private def renderRuleTodos(rules: List[Rule]): String =
    rules
      .distinctBy(_.id)
      .map(rule => s"// TODO rule ${rule.id}: ${rule.title}")
      .mkString("\n")

  private def renderTemporalRule(
      value: ContractTemporalRule,
      contract: Contract
  ): (String, String) =
    val entity = contract.entity(value)
    val declaration = ManagedComments.temporalDeclarationRef(value)
    val scope =
      """
    // TODO: the smallest budget this timer needs — an empty scope makes the runtime refuse
    // every draft it emits with ASYNC_WRITE_SCOPE_DENIED. It must cover the whole chain the
    // timer starts, not only its own drafts.
    .withSystemWriteScope(AsyncWriteScope.none)"""
    val whenAlreadyPast = value.whenAlreadyPast match
      case AlreadyPast.Skip => "\n    .ifAlreadyPast(AlreadyPast.Skip)"
      case AlreadyPast.FireNow => "\n    .ifAlreadyPast(AlreadyPast.FireNow)"
    val anchorField = ScalaIdentifier.render(value.anchor.field)
    val anchor = value.anchor.endpoint match
      case None => s"_.$anchorField"
      case Some(endpoint) if contract.anchorField(value).required =>
        s"_.$anchorField.${TemporalAnchor.endpointName(endpoint)}"
      case Some(endpoint) => s"_.$anchorField.map(_.${TemporalAnchor.endpointName(endpoint)})"
    val key = ScaffoldRendering.stringLiteral(value.key)
    val base = s"""TemporalRule
    .at[${entity.ref}]($anchor, key = $key)${renderOffset(value.offset)}$scope$whenAlreadyPast"""
    val terminal = value.action match
      case _: TemporalAction.Emit => "\n    .emit(_ => ???)"
      case TemporalAction.Escalate(steps) =>
        val rendered = steps.toList
          .map { step =>
            s"      ${ScaffoldRendering.stringLiteral(step.key)} -> ${renderStep(step.offset)}(_ => ???)"
          }
          .mkString(",\n")
        s"\n    .escalate(\n$rendered\n    )"
    pendingBlock(
      declaration,
      s"""${ManagedComments.temporalRuleBlock(value)}
private val $declaration: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  $base$terminal
)"""
    )

  private def renderOffset(value: TemporalOffset): String = value match
    case TemporalOffset.At => ""
    case TemporalOffset.Shifted(direction, span) =>
      s"\n    ${TemporalBuilderHop.Shift(direction).call}(${duration(span)})"

  private def renderStep(value: TemporalOffset): String = value match
    case TemporalOffset.At => TemporalStepKind.AtDeadline.call
    case TemporalOffset.Shifted(direction, span) =>
      s"${TemporalStepKind.Shift(direction).call}(${duration(span)})"

  private def duration(span: TemporalSpan): String =
    val scalaUnit = span.unit match
      case TemporalUnit.Milliseconds => "milliseconds"
      case TemporalUnit.Seconds => "seconds"
      case TemporalUnit.Minutes => "minutes"
      case TemporalUnit.Hours => "hours"
      case TemporalUnit.Days => "days"
    s"${span.amount}.$scalaUnit"
