package marcel.cli.scaffold

import cats.data.NonEmptyList
import cats.syntax.all.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.annotation.tailrec

import ContractReferences.EntityNamingNode

private[cli] object ActiveSourceScaffolder:
  enum Result:
    case Applied(
        changes: List[FileChange],
        entities: Set[String],
        enums: Set[String],
        operations: Set[String],
        handlers: Set[String],
        schemaEntities: Set[String],
        patchShapes: Set[String]
    )

    /** One core file resisted editing, so no core file was written. */
    case Skipped(issues: NonEmptyList[Diagnostic])

  object Result:
    def nothingApplied(schemaEntities: Set[String]): Result.Applied =
      Result.Applied(Nil, Set.empty, Set.empty, Set.empty, Set.empty, schemaEntities, Set.empty)

  private enum CrudKind:
    case Create
    case Update(argument: PatchArgument)
    case Delete(idArg: Field)

  private final case class Crud(command: UseCase.Command, entity: Entity, kind: CrudKind)

  private final case class PlannedWrite(after: String, declarations: List[String])

  private type PlannedEdit = Either[ScaffoldEditFailure, Option[PlannedWrite]]

  /** Plans every edit in memory; one failed edit leaves all files untouched. */
  def addMissing(workspace: WorkspaceLayout, scaffoldContext: ScaffoldContext): Result =
    val contract = scaffoldContext.contract
    def path(file: CoreFile): Path = workspace.resolve(file.relativePath)
    val hasSkeleton = CoreFile.values
      .filterNot(_ == CoreFile.Copy)
      .forall(file => Files.isRegularFile(path(file)))
    if !hasSkeleton then Result.nothingApplied(scaffoldContext.existingSchemaEntityRefs)
    else
      val existingEntities = scaffoldContext.existingEntityRefs ++ contract.document.model.entities
        .filter(entity => scaffoldContext.isDeclared(entity.ref))
        .map(_.ref)
      val existingEnums = scaffoldContext.existingEnumRefs ++ contract.document.model.enums
        .filter(value => scaffoldContext.isDeclared(value.ref))
        .map(_.ref)
      val existingOperations = scaffoldContext.existingOperationRefs ++ contract.document.allCases
        .filter(value => scaffoldContext.isDeclared(value.ref))
        .map(_.ref)

      val activeEntities = eligibleEntities(contract, existingEntities)
      val activeEntityRefs = activeEntities.map(_.ref).toSet
      val activeEnums = contract.document.model.enums.filterNot(value => existingEnums(value.ref))
      val availableEntities = existingEntities ++ activeEntityRefs
      val activeCrud = contract.document.commands
        .filterNot(value => existingOperations(value.ref))
        .filter(_.args.forall {
          case field: Field => supportsActiveScaffold(field.`type`)
          case patch: PatchArgument => scaffoldContext.canSpellPatch(patch.patch)
        })
        .flatMap(value => classifyCrud(value, contract, availableEntities))
      val schemaEntityRefs = scaffoldContext.existingSchemaEntityRefs ++ activeEntityRefs

      val plannedEdits: List[(CoreFile, PlannedEdit)] = List(
        CoreFile.Entities -> editEntities(
          path(CoreFile.Entities),
          scaffoldContext,
          activeEnums,
          activeEntities,
          schemaEntityRefs
        ),
        // Stored enums need a matching EnumCopy in the catalog.
        CoreFile.Copy -> editCopy(path(CoreFile.Copy), activeEnums),
        CoreFile.Commands -> editCommands(path(CoreFile.Commands), scaffoldContext, activeCrud),
        CoreFile.Handlers -> editHandlers(path(CoreFile.Handlers), activeCrud),
        CoreFile.AppMain -> editAppMain(path(CoreFile.AppMain), activeCrud),
        CoreFile.Access -> editAccess(
          path(CoreFile.Access),
          activeEntities,
          activeCrud,
          contract.rule(_)
        ),
        CoreFile.Invariants -> editInvariants(path(CoreFile.Invariants), activeEntities)
      )
      plannedEdits.collect { case (file, Left(failure)) => file -> failure } match
        case Nil =>
          val writes = plannedEdits.collect { case (file, Right(Some(write))) => file -> write }
          writes.foreach((file, write) => workspace.write(file.relativePath, write.after))
          Result.Applied(
            writes.map((file, write) =>
              FileChange(file.relativePath, FileChangeKind.Scaffold, write.declarations)
            ),
            activeEntityRefs,
            activeEnums.map(_.ref).toSet,
            activeCrud.map(_.command.ref).toSet,
            activeCrud.map(handlerNameOf).toSet,
            schemaEntityRefs,
            activeCrud.collect { case Crud(_, _, CrudKind.Update(argument)) =>
              argument.patch.shape
            }.toSet
          )
        case first :: rest =>
          val skippedFiles = plannedEdits.collect { case (file, Left(_) | Right(Some(_))) =>
            file
          }
          Result.Skipped(
            NonEmptyList(first, rest).map((file, failure) =>
              skippedDiagnostic(file, failure, skippedFiles)
            )
          )

  /** Contract entities this scaffolder never puts in `Schema`. */
  def pendingEntities(contract: Contract): List[Entity] =
    val activeEntityIds = eligibleEntities(contract, Set.empty).map(_.id).toSet
    contract.document.model.entities.filterNot(entity => activeEntityIds(entity.id))

  /** Where a missing declaration is registered, or `None` for a plain append. */
  private[scaffold] enum CoreFile(
      root: SourceRoot,
      file: String,
      val edit: String,
      val registry: Option[String]
  ):
    case Entities
        extends CoreFile(SourceRoot.Shared, "Entities.scala", "the Schema", Some("Schema"))
    case Copy
        extends CoreFile(
          SourceRoot.Shared,
          "Copy.scala",
          "the Copy catalog",
          Some("the Copy catalog")
        )
    case Commands extends CoreFile(SourceRoot.Shared, "Commands.scala", "the command specs", None)
    case Handlers extends CoreFile(SourceRoot.Jvm, "Handlers.scala", "the handler objects", None)
    case AppMain
        extends CoreFile(
          SourceRoot.Jvm,
          "AppMain.scala",
          "the AppMain handler tuple",
          Some("AppMain")
        )
    case Access
        extends CoreFile(
          SourceRoot.Shared,
          "Access.scala",
          "ReadRules/WriteRules",
          Some("ReadRules/WriteRules")
        )
    case Invariants
        extends CoreFile(SourceRoot.Shared, "Invariants.scala", "Invariants", Some("Invariants"))

    def relativePath: String = root.path(file)

  private def skippedDiagnostic(
      file: CoreFile,
      failure: ScaffoldEditFailure,
      skippedFiles: List[CoreFile]
  ): Diagnostic =
    val pending = ObligationMarker.Kind.Pending.label
    val registries = skippedFiles.flatMap(skipped =>
      skipped.registry.map(registry => s"$registry (${skipped.relativePath})")
    )
    Diagnostic(
      DriftCode.ScaffoldEditUnsupported,
      file.relativePath,
      s"marcel app scaffold could not edit ${file.relativePath}: $failure. It " +
        s"skipped its edits to ${skippedFiles.map(_.edit).mkString(", ")} and scaffolded " +
        s"every missing declaration as a $pending stub, so the app will not boot until " +
        "those stubs are registered by hand",
      hint = Some(
        s"Either register the $pending declarations by hand in ${registries.mkString(", ")}, " +
          s"or fix ${file.relativePath}, delete those $pending stubs and run marcel app " +
          "scaffold again; a re-run never registers a stub that already exists."
      )
    )

  /** Active CRUD scaffolding cannot reconcile position-derived object names. */
  private def supportsActiveScaffold(shape: ValueShape): Boolean = shape match
    case _: ValueShape.ObjectOf => false
    case ValueShape.ListOf(items, _, _) => supportsActiveScaffold(items)
    case _ => true

  private def eligibleEntities(
      contract: Contract,
      existing: Set[String]
  ): List[Entity] =
    val writers = EntityWriters.of(contract)
    val candidates = contract.document.model.entities.filter { entity =>
      !existing(entity.ref) && entity.fields.forall(field =>
        supportsActiveScaffold(field.`type`)
      ) &&
      renderReadRule(entity, contract.rule(_)).nonEmpty &&
      entity.fields.forall(validReferenceField) &&
      (entity.ownership.isEmpty || writers.canEnforceOwnedBy(entity.id))
    }
    val candidateIds = candidates.map(_.id).toSet
    candidates.filter { entity =>
      entity.fields
        .flatMap(field => referenceShapes(field.`type`))
        .forall(reference =>
          contract.target(reference) match
            case ReferenceTarget.App(target) => candidateIds(target.id) || existing(target.ref)
            case ReferenceTarget.System(_) => true
        )
    }

  private enum RowWrite:
    case Creation(access: Access)
    case ExistingRowChange(access: Access)

  private final case class EntityWriters(
      rowWritesByEntityId: Map[String, List[RowWrite]],
      reachedByDeleteEntityIds: Set[String]
  ):
    // A parent delete's access says nothing about who owns the rows it reaches.
    def canEnforceOwnedBy(entityId: String): Boolean =
      !reachedByDeleteEntityIds(entityId) &&
        rowWritesByEntityId
          .getOrElse(entityId, Nil)
          .forall(isCompatibleWithOwnedBy(_, entityId))

  private object EntityWriters:
    def of(contract: Contract): EntityWriters =
      val commandRowWrites = for
        command <- contract.document.commands
        effect <- command.effects.toList
        entityId <- effect.writtenEntity.toList
      yield entityId -> (effect match
        case _: Effect.Create => RowWrite.Creation(command.access)
        case _ => RowWrite.ExistingRowChange(command.access))
      val undrivenTransitionWrites = for
        (entity, transition) <- contract.document.transitions
        if !contract.document.isDriven(entity.id, transition.id)
      yield entity.id -> RowWrite.ExistingRowChange(transition.access)
      val deletedEntities = contract.document.commands
        .flatMap(_.effects.toList)
        .collect { case effect: Effect.Delete => contract.entity(effect) }
        .toSet
      EntityWriters(
        (commandRowWrites ++ undrivenTransitionWrites).distinct.groupMap(_._1)(_._2),
        contract.document.model.entities
          .filter(entity => deletesReaching(entity, contract).exists(deletedEntities))
          .map(_.id)
          .toSet
      )

    private def deletesReaching(entity: Entity, contract: Contract): Set[Entity] =
      def parents(child: Entity, reachingDeletes: Set[ContractOnDelete]): Set[Entity] =
        child.fields
          .filter(_.referenceSemantics.exists(semantics => reachingDeletes(semantics.onDelete)))
          .flatMap(field => referenceShapes(field.`type`))
          .map(contract.target)
          .collect { case ReferenceTarget.App(parent) => parent }
          .toSet
      @tailrec
      def cascadeAncestors(frontier: Set[Entity], reached: Set[Entity]): Set[Entity] =
        val next = frontier.flatMap(parents(_, Set(ContractOnDelete.Cascade))) -- reached
        if next.isEmpty then reached else cascadeAncestors(next, reached ++ next)
      val directParents = parents(entity, Set(ContractOnDelete.Cascade, ContractOnDelete.Nullify))
      cascadeAncestors(directParents, directParents)

  private def isCompatibleWithOwnedBy(rowWrite: RowWrite, ownedEntityId: String): Boolean =
    rowWrite match
      case RowWrite.Creation(access) => access != Access.Public
      case RowWrite.ExistingRowChange(access) =>
        access match
          case Access.Authenticated => true
          case Access.Owner(_, entityId) => entityId == ownedEntityId
          case Access.Public | _: Access.Scoped | _: Access.Custom => false

  private def validReferenceField(field: Field): Boolean = field.`type` match
    case _: ValueShape.Reference => field.name.endsWith("Id")
    case ValueShape.ListOf(_: ValueShape.Reference, _, _) =>
      field.required && field.name.endsWith("Ids")
    case ValueShape.ListOf(items, _, _) => validReferenceShape(items)
    case _ => true

  private def validReferenceShape(shape: ValueShape): Boolean = shape match
    case _: ValueShape.Reference => false
    case ValueShape.ListOf(items, _, _) => validReferenceShape(items)
    case _ => true

  private def referenceShapes(shape: ValueShape): List[ValueShape.Reference] = shape match
    case reference: ValueShape.Reference => List(reference)
    case ValueShape.ListOf(items, _, _) => referenceShapes(items)
    case _ => Nil

  private def classifyCrud(
      command: UseCase.Command,
      contract: Contract,
      availableEntities: Set[String]
  ): Option[Crud] =
    def activatableEntity(node: EntityNamingNode): Option[Entity] =
      Some(contract.entity(node)).filter(entity =>
        availableEntities(entity.ref) &&
          (entity.ownership.isEmpty || command.access == Access.Authenticated)
      )
    if !isPlainCommand(command) then None
    else
      command.effects.toList match
        case List(effect: Effect.Create) if isSingleRowEffect(effect.cardinality, effect.state) =>
          activatableEntity(effect).flatMap(entity => createCrud(command, entity))
        case List(effect: Effect.Update) if isSingleRowEffect(effect.cardinality, effect.state) =>
          activatableEntity(effect).flatMap(entity => updateCrud(command, entity, effect))
        case List(effect: Effect.Delete) if exactCardinality(effect.cardinality) =>
          activatableEntity(effect).flatMap(entity => deleteCrud(command, entity))
        case _ => None

  private def isPlainCommand(command: UseCase.Command): Boolean =
    command.rules.isEmpty && command.schedule.forall(_ == ScheduleMechanism.None) &&
      simpleAccess(command.access)

  private def isSingleRowEffect(cardinality: Cardinality, state: Option[String]): Boolean =
    exactCardinality(cardinality) && state.isEmpty

  private def createCrud(command: UseCase.Command, entity: Entity): Option[Crud] =
    Option.when(fieldsMatch(command.args, entity.callerSuppliedFields))(
      Crud(command, entity, CrudKind.Create)
    )

  private def updateCrud(
      command: UseCase.Command,
      entity: Entity,
      effect: Effect.Update
  ): Option[Crud] =
    val editableFields = entity.callerSuppliedFields.map(_.name).toSet
    def writesExactly(patch: PatchOf): Boolean =
      effect.fields.isEmpty || effect.fields.toSet == patch.fields.toList.toSet
    command.args match
      case List(argument: PatchArgument)
          if argument.patch.entity == entity.id &&
            argument.patch.fields.forall(editableFields) && writesExactly(argument.patch) =>
        Some(Crud(command, entity, CrudKind.Update(argument)))
      case _ => None

  private def deleteCrud(command: UseCase.Command, entity: Entity): Option[Crud] =
    command.args match
      case List(idArg: Field) if isEntityReference(idArg, entity.id) && idArg.name.endsWith("Id") =>
        Some(Crud(command, entity, CrudKind.Delete(idArg)))
      case _ => None

  private def simpleAccess(access: Access): Boolean =
    access == Access.Public || access == Access.Authenticated

  private def exactCardinality(value: Cardinality): Boolean = value == Cardinality(1, Some(1))

  private def fieldsMatch(arguments: List[Argument], fields: List[Field]): Boolean =
    arguments.map {
      case field: Field => Some(fieldShape(field))
      case _: PatchArgument => None
    } == fields.map(field => Some(fieldShape(field)))

  private def fieldShape(field: Field): (String, ValueShape, Boolean) =
    (field.name, field.`type`, field.required)

  private def isEntityReference(field: Field, entityId: String): Boolean =
    field.required && field.`type` == ValueShape.Reference(entityId)

  private def editEntities(
      path: Path,
      scaffoldContext: ScaffoldContext,
      enums: List[ContractEnum],
      entities: List[Entity],
      schemaEntityRefs: Set[String]
  ): PlannedEdit =
    if enums.isEmpty && entities.isEmpty then Right(None)
    else
      val before = read(path)
      val blocks = enums.map(ScaffoldRendering.enumDeclaration) ++
        entities.map(entity =>
          ScaffoldRendering.entityDeclarations(
            entity,
            renderLifecycle(entity, scaffoldContext.contract)
              .getOrElse(ScaffoldRendering.plainCompanion(entity.ref)),
            managedComment = None,
            scaffoldContext,
            schemaEntityRefs
          )
        )
      // Parse the file as written first, so a parse error names the user's line.
      val after = SourceEdit
        .checkParses(before)
        .flatMap(_ => SourceEdit.insertBeforeSchema(before, blocks.mkString("\n\n")))
        .flatMap(inserted =>
          entities.foldLeftM(inserted)((source, entity) =>
            SourceEdit.addSchemaEntity(
              source,
              ScalaIdentifier.render(ScalaIdentifier.schemaLabel(entity, scaffoldContext.snapshot)),
              entity.ref
            )
          )
        )
      planned(before, after, enums.map(_.ref) ++ entities.map(_.ref))

  private def editCopy(path: Path, enums: List[ContractEnum]): PlannedEdit =
    if enums.isEmpty || !Files.isRegularFile(path) then Right(None)
    else
      val before = read(path)
      val refs = enums.map(_.ref)
      planned(
        before,
        refs.foldLeftM(before)((source, ref) =>
          SourceEdit.addCopyEnum(source, NonEmptyList.one(ref))
        ),
        refs
      )

  private def editCommands(
      path: Path,
      scaffoldContext: ScaffoldContext,
      crud: List[Crud]
  ): PlannedEdit =
    if crud.isEmpty then Right(None)
    else
      val before = read(path)
      val withoutPlaceholder =
        ScaffoldSourceEditor.removeLine(before, "private object Commands")
      val shapes = crud
        .collect { case Crud(_, entity, CrudKind.Update(argument)) => argument.patch -> entity }
        .distinctBy(_._1.shape)
        .filterNot((patch, _) => scaffoldContext.isDeclared(patch.shape))
      val blocks = shapes.map(ScaffoldRendering.patchShapeDeclaration(_, _, scaffoldContext)) ++
        crud.map(renderCrud(_, scaffoldContext))
      val after = ScaffoldRendering.appendBlocks(withoutPlaceholder, blocks)
      planned(before, Right(after), shapes.map(_._1.shape) ++ crud.map(_.command.ref))

  private def editHandlers(path: Path, crud: List[Crud]): PlannedEdit =
    if crud.isEmpty then Right(None)
    else
      val before = read(path)
      val declarations = crud.map(value =>
        s"object ${DerivedProducts.handlerName(value.command.ref)} " +
          s"extends PureHandler(${value.command.ref})"
      )
      val after = ScaffoldRendering.appendBlocks(before, List(declarations.mkString("\n")))
      planned(before, Right(after), crud.map(handlerNameOf))

  private def editAppMain(path: Path, crud: List[Crud]): PlannedEdit =
    val handlers = crud.map(handlerNameOf)
    if handlers.isEmpty then Right(None)
    else
      val before = read(path)
      val after = SourceEdit
        .addHandlerTypes(before, handlers)
        .flatMap(SourceEdit.addHandlerRegistration(_, handlers))
      planned(before, after, handlers)

  private def editAccess(
      path: Path,
      entities: List[Entity],
      crud: List[Crud],
      visibilityRule: Visibility.Custom => Rule
  ): PlannedEdit =
    if entities.isEmpty then Right(None)
    else
      val before = read(path)
      val readEntries =
        entities.flatMap(entity => renderReadRule(entity, visibilityRule).map(entity -> _))
      val after = readEntries.foldLeftM(before) { case (source, (entity, readEntry)) =>
        val writeEntry = renderWriteRule(entity, crud.filter(_.entity.ref == entity.ref))
        SourceEdit
          .insertIntoCall(source, RegistryCall.ReadRules, readEntry)
          .flatMap(SourceEdit.insertIntoCall(_, RegistryCall.WriteRules, writeEntry))
      }
      planned(before, after, entities.map(_.ref))

  private enum VerbAccess(val ruleName: String):
    case Public extends VerbAccess("public")
    case Authenticated extends VerbAccess("authenticated")

  private def renderWriteRule(entity: Entity, crud: List[Crud]): String =
    if entity.ownership.nonEmpty then s"WriteRule.ownedBy[${entity.ref}]"
    else
      def access(isVerb: CrudKind => Boolean): VerbAccess =
        if crud.exists(value => isVerb(value.kind) && value.command.access == Access.Public) then
          VerbAccess.Public
        else VerbAccess.Authenticated
      val create = access(_ == CrudKind.Create)
      val update = access {
        case _: CrudKind.Update => true
        case _ => false
      }
      val delete = access {
        case _: CrudKind.Delete => true
        case _ => false
      }
      if Set(create, update, delete).size == 1 then s"WriteRule.${create.ruleName}[${entity.ref}]"
      else
        List(
          s"WriteRule.perVerb[Schema, AppAccess.AuthContext, ${entity.ref}](",
          s"  create = AccessRule.${create.ruleName},",
          s"  update = AccessRule.${update.ruleName},",
          s"  delete = AccessRule.${delete.ruleName}",
          ")"
        ).mkString("\n")

  private def editInvariants(path: Path, entities: List[Entity]): PlannedEdit =
    if entities.isEmpty then Right(None)
    else
      val before = read(path)
      val after = entities.foldLeftM(before)((source, entity) =>
        SourceEdit.insertIntoCall(source, RegistryCall.Invariants, s"Invariant.none[${entity.ref}]")
      )
      planned(before, after, entities.map(_.ref))

  private def transitionAccess(
      entity: Entity,
      transition: Transition,
      sourceStateCount: Int,
      contract: Contract
  ): Option[String] =
    val guard = if sourceStateCount == 1 then "" else ",\n      guard = Transitions.noGuard"
    if contract.document.isDriven(entity.id, transition.id) then Some("")
    else
      transition.access match
        case Access.Authenticated => Some("")
        case Access.Public => Some(s",\n      access = AccessRule.public$guard")
        case scoped: Access.Scoped =>
          ScaffoldRendering
            .scopedAccess("Any", entity.ref, contract.scopes(scoped), scoped.mode)
            .map(expression => s",\n      access = $expression$guard")
        case _: Access.Owner | _: Access.Custom => None

  private def renderTransitionDeclaration(
      entity: Entity,
      edge: LifecycleEdge,
      enumRef: String,
      access: String,
      contract: Contract
  ): String =
    val transition = edge.transition
    val name = ScalaIdentifier.render(ScalaIdentifier.camel(transition.id))
    val from = edge.from.map(state => s"$enumRef.${state.ref}")
    val fromExpression = if from.length == 1 then from.head else s"List(${from.mkString_(", ")})"
    val owningCases = contract.document.drivers(entity.id, transition.id)
    val note =
      if owningCases.isEmpty then ""
      else s"  // ${transition.id} <- ${owningCases.map(_.ref).mkString(", ")}\n"
    s"""$note  val $name = transition[${entity.ref}, $enumRef](
      ${ScaffoldRendering.stringLiteral(transition.id)},
      from = $fromExpression,
      to = $enumRef.${edge.to.ref}$access
    )"""

  /** Owned edges use their owning command as the access-control door. */
  private def renderLifecycle(value: Entity, contract: Contract): Option[String] =
    for
      lifecycle <- value.lifecycle.filter(_.transitions.nonEmpty)
      accesses <- lifecycle.transitions.traverse(transition =>
        transitionAccess(value, transition, transition.from.size, contract)
      )
    yield
      val enumeration = contract.enumeration(lifecycle)
      val enumRef = enumeration.ref
      val values = enumeration.values
      val declarations = contract
        .edges(lifecycle)
        .zip(accesses)
        .map((edge, access) => renderTransitionDeclaration(value, edge, enumRef, access, contract))
      val transitionNames = lifecycle.transitions
        .map(transition => ScalaIdentifier.render(ScalaIdentifier.camel(transition.id)))
      val outgoing = lifecycle.transitions.flatMap(_.from.toList).toSet
      val terminals = values.filterNot(item => outgoing(item.id))
      val terminal =
        if terminals.isEmpty then "Set.empty"
        else s"Set(${terminals.map(item => s"$enumRef.${item.ref}").mkString(", ")})"
      s"""object ${value.ref} extends MarcelEntityCompanion[${value.ref}]:
${declarations.mkString("\n")}

  given workflow: Transitions[${value.ref}, $enumRef] =
    Transitions[${value.ref}, $enumRef](_.${ScalaIdentifier.render(lifecycle.field)})(
      initial = $enumRef.${contract.initialState(lifecycle).ref},
      ${transitionNames.mkString(",\n      ")}
    )(terminal = $terminal)"""

  private def renderCrud(value: Crud, scaffoldContext: ScaffoldContext): String =
    val command = value.command
    val entityLabel =
      ScalaIdentifier.render(ScalaIdentifier.schemaLabel(value.entity, scaffoldContext.snapshot))
    val hint = value.kind match
      case CrudKind.Create =>
        val args =
          value.entity.callerSuppliedFields.map { field =>
            val fieldName = ScalaIdentifier.render(field.name)
            s"            $fieldName = args.$fieldName"
          }
        s"""List(
      ${value.entity.ref}
        .create(
          ${ScalaIdentifier.render(s"New${value.entity.ref}")}(
${args.mkString(",\n")}
          )
        )
        .draft
    )"""
      case CrudKind.Update(argument) =>
        s"List(EventDraft.updateEntity(args.${ScalaIdentifier.render(argument.name)}))"
      case CrudKind.Delete(idArg) =>
        s"db.$entityLabel.find(args.${ScalaIdentifier.render(idArg.name)}).map(_.delete).toList"
    ScaffoldRendering.commandSpec(
      command.ref,
      ScaffoldRendering.argumentLines(command.args, command.ref, scaffoldContext),
      command.access,
      ScaffoldRendering
        .accessExpression(command.access, command.ref, scaffoldContext.contract.scopes),
      validation = "Nil",
      optimisticHint = hint
    )

  // Keep custom reads hidden until their rule is implemented.
  private[cli] def renderReadRule(
      entity: Entity,
      visibilityRule: Visibility.Custom => Rule
  ): Option[String] =
    def entry(rule: String): String =
      s"ReadRuleEntry.of[Schema, AuthContext, ${entity.ref}]($rule)"
    entity.visibility match
      case Visibility.Public => Some(entry("ReadRule.public"))
      case Visibility.Authenticated => Some(entry("ReadRule.authenticated"))
      case Visibility.Hidden => Some(entry("ReadRule.hidden"))
      case Visibility.Owner =>
        entity.ownership.map(owner =>
          entry(
            s"ReadRule.sameUser[Schema, AuthContext, ${entity.ref}](_.${ScalaIdentifier.render(owner.ownerField)})"
          )
        )
      case custom @ Visibility.Custom(ruleId) =>
        val intent = visibilityRule(custom).description
          .map(text => s": ${text.linesIterator.map(_.trim).filter(_.nonEmpty).mkString(" ")}")
          .getOrElse("")
        Some(s"// TODO visibility rule $ruleId$intent\n${entry("ReadRule.hidden")}")

  private def handlerNameOf(crud: Crud): String = DerivedProducts.handlerName(crud.command.ref)

  private def read(path: Path): String = Files.readString(path, StandardCharsets.UTF_8)

  private def planned(
      before: String,
      after: Either[ScaffoldEditFailure, String],
      declarations: List[String]
  ): PlannedEdit =
    after.map(text => Option.when(text != before)(PlannedWrite(text, declarations.sorted)))
