package marcel.cli.contract

import cats.data.NonEmptyList
import marcel.cli.commands.{AppScaffoldCommand, AppVerifyCommand}
import marcel.cli.contract.load.*
import marcel.cli.contract.model.*
import marcel.cli.drift.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.scaffold.*
import marcel.cli.workspace.*

import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import io.circe.syntax.*
import io.circe.{Json, Printer}
import io.circe.parser.parse
import scala.concurrent.duration.*

final class ContractValidatorSpec extends FunSuite:
  override val munitTimeout: scala.concurrent.duration.Duration = 5.minutes

  private lazy val emptyReferences: ShapeReferences = ContractFixtures.emptyContract

  private def copyTree(source: Path, target: Path): Unit =
    val stream = Files.walk(source)
    try
      stream.forEach { path =>
        val relative = source.relativize(path)
        val destination = target.resolve(relative.toString)
        if Files.isDirectory(path) then Files.createDirectories(destination): Unit
        else
          Files.createDirectories(destination.getParent): Unit
          Files.copy(path, destination, StandardCopyOption.REPLACE_EXISTING): Unit
      }
    finally stream.close()

  private def run(command: List[String], cwd: Path): String =
    val process =
      new ProcessBuilder(command*).directory(cwd.toFile).redirectErrorStream(true).start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val exit = process.waitFor()
    if exit != 0 then fail(s"command failed (${command.mkString(" ")}):\n$output")
    output

  test("pristine contract is valid") {
    assertEquals(ContractFixtures.issuesOf(ContractDocument.Empty), Nil)
  }

  test("contract header and model diagnostics retain their public validation order") {
    val invalidEntity = Entity(
      id = "bad-id",
      title = " ",
      ref = "BadRef",
      description = " ",
      visibility = Visibility.Authenticated
    )
    val document = ContractDocument.Empty.copy(model =
      ContractModel(entities = List(invalidEntity, invalidEntity.copy(id = "other-id")))
    )

    assertEquals(
      ContractFixtures.findingsOf(document),
      List(
        ContractCode.AppHeaderRequired -> "app",
        ContractCode.AccessPolicyRequired -> "accessPolicy",
        ContractCode.DuplicateEntityRef -> "model.entities[1].ref",
        ContractCode.TitleRequired -> "model.entities[0].title",
        ContractCode.DescriptionRequired -> "model.entities[0].description",
        ContractCode.TitleRequired -> "model.entities[1].title",
        ContractCode.DescriptionRequired -> "model.entities[1].description"
      )
    )
  }

  test("every validated prose field of Unicode blanks is required like an empty one") {
    val status = ContractEnum(
      "task-status",
      "Estado da tarefa",
      "TaskStatus",
      "Estado atual.",
      NonEmptyList.of(EnumValue("open", "Aberta", "Open", "Ainda aberta."))
    )
    val dueAt = Field("dueAt", "Prazo", ValueShape.DateTime)
    val task = Entity(
      "task",
      "Tarefa",
      "Task",
      "Uma tarefa com prazo.",
      List(dueAt, Field("status", "Estado", ValueShape.EnumRef("task-status"))),
      visibility = Visibility.Custom("own-tasks")
    )
    val remind = UseCase.Command(
      "remind-task",
      "Lembrar tarefa",
      "RemindTaskCommand",
      description = Some("Lembra a pessoa responsável pela tarefa."),
      effects = NonEmptyList.of(Effect.EmitEvent("TaskReminded")),
      schedule = Some(ScheduleMechanism.TemporalRule)
    )
    val ownTasks = Rule(
      "own-tasks",
      "Cada pessoa vê as próprias tarefas",
      Some("Only the task's owner can read it."),
      List(remind.id),
      RuleSeverity.Blocking,
      NonEmptyList.of(Enforcement.AccessRule("own-tasks", "OWN_TASKS_ONLY"))
    )
    val flow = Diagram("task-flow", DiagramType.Flow, "Fluxo", None, Nil, "graph TD; a-->b")
    val firstNotice = ContractTemporalStep(
      "first-notice",
      "Primeiro aviso",
      offset = TemporalOffset.At,
      emits = NonEmptyList.of(TemporalEmission("TaskDueSoon", None))
    )
    val dueReminder = ContractTemporalRule(
      "due-reminder",
      "Lembrar antes do prazo",
      "Avisa a pessoa responsável.",
      NonEmptyList.of(remind.id),
      "task",
      "due",
      TemporalAnchor("dueAt"),
      AlreadyPast.Skip,
      action = TemporalAction.Escalate(NonEmptyList.of(firstNotice))
    )
    def documentWith(
        entity: Entity = task,
        useCase: UseCase = remind,
        rule: Rule = ownTasks,
        diagram: Diagram = flow,
        temporalRule: ContractTemporalRule = dueReminder
    ): ContractDocument =
      ContractFixtures.initializedDocument.copy(
        model = ContractModel(entities = List(entity), enums = List(status)),
        domains = List(Domain("tasks", None, None, List(useCase), List(rule), List(diagram))),
        temporalRules = List(temporalRule)
      )
    assertEquals(ContractFixtures.issuesOf(documentWith()), Nil)

    final case class BlankProseField(
        code: ContractCode,
        path: String,
        message: String,
        documentWithBlank: String => ContractDocument
    )
    val fields = List(
      BlankProseField(
        ContractCode.TitleRequired,
        "model.entities[0].title",
        "title cannot be blank",
        blank => documentWith(entity = task.copy(title = blank))
      ),
      BlankProseField(
        ContractCode.DescriptionRequired,
        "model.entities[0].description",
        "description cannot be blank",
        blank => documentWith(entity = task.copy(description = blank))
      ),
      BlankProseField(
        ContractCode.LabelRequired,
        "model.entities[0].fields[0].label",
        "label cannot be blank",
        blank =>
          documentWith(entity = task.copy(fields = dueAt.copy(label = blank) :: task.fields.tail))
      ),
      BlankProseField(
        ContractCode.TitleRequired,
        "domains[0].cases[0].title",
        "title cannot be blank",
        blank => documentWith(useCase = remind.copy(title = blank))
      ),
      BlankProseField(
        ContractCode.VisibilityRuleDescriptionRequired,
        "model.entities[0].visibility.rule",
        "visibility rule 'own-tasks' description cannot be blank",
        blank => documentWith(rule = ownTasks.copy(description = Some(blank)))
      ),
      BlankProseField(
        ContractCode.TemporalRuleTitleRequired,
        "temporalRules[0].title",
        "temporal rule title cannot be blank",
        blank => documentWith(temporalRule = dueReminder.copy(title = blank))
      ),
      BlankProseField(
        ContractCode.TemporalRuleDescriptionRequired,
        "temporalRules[0].description",
        "temporal rule description cannot be blank",
        blank => documentWith(temporalRule = dueReminder.copy(description = blank))
      ),
      BlankProseField(
        ContractCode.TemporalStepTitleRequired,
        "temporalRules[0].action.steps[0].title",
        "temporal step title cannot be blank",
        blank =>
          documentWith(temporalRule =
            dueReminder.copy(action =
              TemporalAction.Escalate(NonEmptyList.of(firstNotice.copy(title = blank)))
            )
          )
      ),
      BlankProseField(
        ContractCode.MermaidRequired,
        "domains[0].diagrams[0].mermaid",
        "diagram source cannot be blank",
        blank => documentWith(diagram = flow.copy(mermaid = blank))
      )
    )
    for
      field <- fields
      blank <- ContractFixtures.blankProse.filter(_.nonEmpty)
    do
      val clue = (field.path, blank.map(_.toInt))
      val issues = ContractFixtures.issuesOf(field.documentWithBlank(blank))
      assertEquals(
        issues.map(issue => issue.code -> issue.path),
        List(field.code -> field.path),
        clue
      )
      assertEquals(issues.map(_.message), List(field.message), clue)
      assert(issues.forall(_.hint.exists(_.contains("Unicode separators"))), clue)
  }

  test("a contract initialized without a header or access policy requires both") {
    val command = UseCase.Command(
      "place-order",
      "Fazer pedido",
      "PlaceOrderCommand",
      description = Some("Faz um pedido."),
      effects = NonEmptyList.of(Effect.EmitEvent("OrderPlaced"))
    )
    val domains = List(Domain("main", None, None, List(command), Nil, Nil))
    val headless = ContractDocument.Empty.copy(domains = domains)
    assertEquals(
      ContractFixtures.findingsOf(headless),
      List(
        ContractCode.AppHeaderRequired -> "app",
        ContractCode.AccessPolicyRequired -> "accessPolicy"
      )
    )
    val mixed = ContractFixtures.initializedWithIdentity(IdentityMode.Mixed).copy(domains = domains)
    assertEquals(ContractFixtures.findingsOf(mixed), Nil)
  }

  test("canonical schema rejects unknown properties before Circe decoding") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-schema-test"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    Files.copy(
      ContractFixtures.canonicalSchemaPath,
      studio.resolve("app-contract.schema.json")
    )
    val json = ContractDocument.Empty.asJson.deepMerge(Json.obj("unexpected" -> true.asJson))
    Files.writeString(workspace.appContract, json.spaces2)
    val issues =
      ContractLoader.load(workspace).fold(_.report.issues, _ => Nil)
    assert(issues.exists(_.code == ContractCode.ContractSchemaError))
  }

  test("an entity without visibility fails the canonical schema") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-schema-test"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    Files.copy(
      ContractFixtures.canonicalSchemaPath,
      studio.resolve("app-contract.schema.json")
    )
    val entity = Entity(
      "order",
      "Pedido",
      "Order",
      "Pedido do cliente.",
      List(Field("number", "Número", ValueShape.Text())),
      visibility = Visibility.Authenticated
    )
    val contract =
      ContractFixtures.initializedDocument.copy(model = ContractModel(entities = List(entity)))
    val withoutVisibility = contract.asJson.hcursor
      .downField("model")
      .downField("entities")
      .downArray
      .downField("visibility")
      .delete
      .top
      .get
    Files.writeString(workspace.appContract, withoutVisibility.spaces2)
    val issues =
      ContractLoader.load(workspace).fold(_.report.issues, _ => Nil)
    assert(
      issues.exists(issue =>
        issue.code == ContractCode.ContractSchemaError && issue.message.contains("visibility")
      ),
      issues
    )
  }

  test("scaffolding is inactive and idempotent") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-contract-test"))
    val entity = Entity(
      "order",
      "Pedido",
      "Order",
      "Compra feita pelo cliente.",
      List(Field("number", "Número", ValueShape.Text(minLength = Some(1)))),
      visibility = Visibility.Authenticated
    )
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      description = Some("Registra um pedido."),
      args = List(Field("number", "Número", ValueShape.Text(minLength = Some(1)))),
      effects = NonEmptyList.of(Effect.Create("order"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity)),
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    val first = ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        workspace,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    )
    val second =
      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(
          workspace,
          ContractFixtures.loadedContract(contract),
          AppContractSnapshot()
        )
      )
    assert(first.nonEmpty)
    assertEquals(second, Nil)
    val shared =
      Files.readString(
        workspace.resolve("shared/MarcelContractPending.scala"),
        StandardCharsets.UTF_8
      )
    assert(shared.contains("marcel-pending: CreateOrderCommand"))
    assert(shared.contains("Generated from .studio/app-contract.json"))
  }

  test("fresh skeleton receives active entity CRUD wiring and reference accessors") {
    val workspace = ContractFixtures.skeletonWorkspace("marcel-active-scaffold-test")
    val project = Entity(
      "project",
      "Projeto",
      "Project",
      "Um projeto.",
      List(Field("name", "Nome", ValueShape.Text(minLength = Some(1)))),
      visibility = Visibility.Authenticated
    )
    val task = Entity(
      "task",
      "Tarefa",
      "Task",
      "Uma tarefa do projeto.",
      List(
        Field("title", "Título", ValueShape.Text(minLength = Some(1))),
        Field("projectId", "Projeto", ValueShape.Reference("project"))
      ),
      visibility = Visibility.Authenticated
    )
    def command(
        id: String,
        ref: String,
        args: List[Argument],
        effect: Effect
    ): UseCase.Command =
      UseCase.Command(id, id, ref, args = args, effects = NonEmptyList.of(effect))
    val commands = List(
      command("create-project", "CreateProjectCommand", project.fields, Effect.Create("project")),
      command(
        "update-project",
        "UpdateProjectCommand",
        List(
          PatchArgument(
            "project",
            "Projeto",
            PatchOf("project", "ProjectName", NonEmptyList.one("name"))
          )
        ),
        Effect.Update("project")
      ),
      command(
        "delete-project",
        "DeleteProjectCommand",
        List(Field("projectId", "Projeto", ValueShape.Reference("project"))),
        Effect.Delete("project")
      ),
      command("create-task", "CreateTaskCommand", task.fields, Effect.Create("task")).copy(
        access = Access.Public
      )
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(project, task)),
      domains = List(Domain("main", None, None, commands, Nil, Nil))
    )

    val first = ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        workspace,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    )
    assert(first.nonEmpty)
    // AppScaffoldCommand covers idempotence with a fresh compiled inventory.
    assertEquals(
      SourceScaffolder
        .pending(WorkspaceSourceSnapshot.read(workspace))
        .map(_.split("marcel-pending: ").last)
        .toSet,
      Set("test:create-project", "test:update-project", "test:delete-project", "test:create-task")
    )

    val entities = Files.readString(workspace.resolve("shared/Entities.scala"))
    assert(entities.contains("case class Schema(projects: Project, tasks: Task)"))
    assert(entities.contains("def project(using db: Db): Option[Project] = projectId.resolve"))
    assert(entities.contains("def tasks(using db: Db): List[Task]"))
    val commandSource = Files.readString(workspace.resolve("shared/Commands.scala"))
    assert(commandSource.contains("object CreateProjectCommand extends Authed"))
    assert(
      commandSource.contains(
        "case class ProjectName(\n    name: NonEmptyString\n) extends PatchShape[Project] derives PatchSchema"
      ),
      commandSource
    )
    assert(commandSource.contains("project: marcel.entity.Patch[ProjectName]"), commandSource)
    assert(commandSource.contains("List(EventDraft.updateEntity(args.project))"))
    assert(!commandSource.contains("_.copy("))
    assert(commandSource.contains("map(_.delete).toList"))
    val handlers = Files.readString(workspace.resolve("jvm/Handlers.scala"))
    assert(handlers.contains("object CreateProjectHandler extends PureHandler"))
    val appMain = Files.readString(workspace.resolve("jvm/AppMain.scala"))
    assert(appMain.contains("CreateProjectHandler.type"))
    assert(appMain.contains("CreateProjectHandler,"))
    val access = Files.readString(workspace.resolve("shared/Access.scala"))
    assert(
      access.contains("ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.authenticated)")
    )
    assert(access.contains("WriteRule.perVerb[Schema, AppAccess.AuthContext, Task]("))
    assert(access.contains("\n      create = AccessRule.public,\n"), access)
    assert(access.contains("delete = AccessRule.authenticated\n    )"), access)
    assert(access.contains("update = AccessRule.authenticated"))
    assert(access.contains("delete = AccessRule.authenticated"))
    val invariants = Files.readString(workspace.resolve("shared/Invariants.scala"))
    assert(invariants.contains("Invariant.none[Project]"))
    assert(invariants.contains("Invariant.none[Task]"))
  }

  private val editableTask = Entity(
    "task",
    "Tarefa",
    "Task",
    "Uma tarefa.",
    List(
      Field("title", "Título", ValueShape.Text(minLength = Some(1))),
      Field("description", "Descrição", ValueShape.Text(), required = false)
    ),
    visibility = Visibility.Authenticated
  )

  test("a patch edit with an extra argument stays pending, its shape declared, and compiles") {
    val repository = Path.of(".").toAbsolutePath.normalize
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-patch-scaffold"))
    copyTree(repository.resolve("framework/.skeleton"), workspace.root)
    FrameworkJars.renderDevProject(workspace.root)
    val create = UseCase.Command(
      "create-task",
      "Criar tarefa",
      "CreateTaskCommand",
      args = editableTask.fields,
      effects = NonEmptyList.of(Effect.Create("task")),
      description = Some("Cria uma tarefa.")
    )
    val edit = UseCase.Command(
      "edit-task",
      "Editar tarefa",
      "EditTaskCommand",
      args = List(
        PatchArgument(
          "task",
          "Tarefa",
          PatchOf("task", "TaskDetails", NonEmptyList.of("title", "description"))
        ),
        Field("notifyAssignee", "Avisar", ValueShape.Bool)
      ),
      effects = NonEmptyList.of(Effect.Update("task")),
      description = Some("Edita a tarefa.")
    )
    val home = UseCase.Navigation(
      "home-page",
      "Início",
      "HomePage",
      description = Some("Mostra as tarefas."),
      route = "/",
      triggers = List("create-task", "edit-task")
    )
    val contract = ContractFixtures.initializedDocument.copy(
      header = Some(ContractFixtures.appHeader("Tarefas", "Edita tarefas.", IdentityMode.LoggedIn)),
      model = ContractModel(entities = List(editableTask)),
      domains = List(Domain("main", None, None, List(home, create, edit), Nil, Nil))
    )
    Files.writeString(
      workspace.resolve(".studio/app-contract.json"),
      Printer.spaces2.copy(dropNullValues = true).print(contract.asJson)
    )
    Files.copy(
      repository.resolve("framework/contract/app-contract.schema.json"),
      workspace.resolve(".studio/app-contract.schema.json"),
      StandardCopyOption.REPLACE_EXISTING
    )

    val report = AppScaffoldCommand.run(workspace)
    assertEquals(
      report.status,
      ReportStatus.Changed,
      clues(report.renderHuman(ReportSubject.Scaffold))
    )
    val pending = Files.readString(workspace.resolve("shared/MarcelContractPending.scala"))
    assert(
      pending.contains(
        """case class TaskDetails(
    title: NonEmptyString,
    description: Option[String]
) extends PatchShape[Task] derives PatchSchema"""
      ),
      pending
    )
    assert(
      pending.contains(
        "    task: marcel.entity.Patch[TaskDetails],\n    notifyAssignee: Boolean\n)"
      ),
      pending
    )
    assertEquals(
      SourceScaffolder
        .pending(WorkspaceSourceSnapshot.read(workspace))
        .map(_.split("marcel-pending: ").last)
        .filter(Set("EditTaskCommand", "CreateTaskCommand")),
      List("EditTaskCommand")
    )
    run(
      List("scala-cli", "compile", "project.scala", "shared", "jvm", AppWorkspace.bloopHeapOpt),
      workspace.root
    ): Unit
  }

  test("rule-bearing command stays pending and unregistered") {
    val workspace = ContractFixtures.skeletonWorkspace("marcel-pending-rule-scaffold-test")
    val entity = Entity(
      "order",
      "Pedido",
      "Order",
      "Um pedido.",
      List(Field("number", "Número", ValueShape.Text())),
      visibility = Visibility.Authenticated
    )
    val rule = Rule(
      "valid-order",
      "Pedido válido",
      None,
      List("create-order"),
      RuleSeverity.Blocking,
      Enforcement.Validation("INVALID_ORDER")
    )
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      args = entity.fields,
      effects = NonEmptyList.of(Effect.Create("order")),
      rules = List(rule.id)
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity)),
      domains = List(Domain("main", None, None, List(command), List(rule), Nil))
    )

    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        workspace,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    )
    assert(
      SourceScaffolder
        .pending(WorkspaceSourceSnapshot.read(workspace))
        .exists(_.contains("CreateOrderCommand"))
    )
    val pendingHandler =
      Files.readString(workspace.resolve("jvm/MarcelContractPendingHandlers.scala"))
    assertEquals(
      "TODO rule valid-order".r.findAllMatchIn(pendingHandler).length,
      1
    )
    val appMain = Files.readString(workspace.resolve("jvm/AppMain.scala"))
    assert(!appMain.contains("CreateOrderHandler.type"))
  }

  // The derived result type is scaffolded; the missing query remains.
  test("an object-shaped result is scaffolded, not refused") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-object-scaffold-test"))
    val query = UseCase.ExternalQuery(
      "order-summary",
      "Resumo do pedido",
      "OrderSummaryQuery",
      result = ValueShape.ObjectOf(List(Field("total", "Total", ValueShape.Integer())))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(query), Nil, Nil))
    )
    val changes =
      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(
          workspace,
          ContractFixtures.loadedContract(contract),
          AppContractSnapshot()
        )
      )
    assert(changes.exists(_.path.endsWith("MarcelContractPendingSpec.scala")))
    val pending = Files.readString(workspace.resolve("shared/MarcelContractPending.scala"))
    assert(pending.contains("case class OrderSummaryResult("), pending)
    assert(pending.contains("object OrderSummaryQuery extends AuthedQuery"), pending)
    assert(pending.contains("OrderSummaryQuery, OrderSummaryResult]"), pending)
    val codes = ContractDiff
      .compare(ContractFixtures.loadedContract(contract), AppContractSnapshot())
      .map(_.code)
      .toSet
    assert(codes(DriftCode.MissingOperationDeclaration))
  }

  test("entity object fields are scaffolded under a derived name") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-entity-object-scaffold-test"))
    val entity = Entity(
      "order",
      "Pedido",
      "Order",
      "Pedido com endereço estruturado.",
      List(
        Field(
          "address",
          "Endereço",
          ValueShape.ObjectOf(List(Field("city", "Cidade", ValueShape.Text())))
        )
      ),
      visibility = Visibility.Authenticated
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity)),
      domains = Nil
    )
    assert(
      ScaffoldFixtures
        .cleanScaffold(
          SourceScaffolder
            .addMissing(workspace, ContractFixtures.loadedContract(contract), AppContractSnapshot())
        )
        .nonEmpty
    )
    val pending = Files.readString(workspace.resolve("shared/MarcelContractPending.scala"))
    assert(pending.contains("case class OrderAddress("), pending)
    assert(pending.contains("    address: OrderAddress"), pending)
  }

  // Canonical simple names let nested product types compare structurally.
  test("semantic types match a canonical list of products") {
    val shape = ValueShape.ListOf(
      ValueShape.ObjectOf(List(Field("name", "Nome", ValueShape.Text())))
    )
    val products = Map(
      "Line" -> ActualProduct(
        "Line",
        List(ActualField("name", "String", "String")),
        SourceLocation("shared/Lines.scala", 1)
      )
    )
    assert(
      ShapeConformance.isConformant(shape, "List[Line]", ShapeLookup(emptyReferences, products))
    )
  }

  test("text length ranges and phone labels map to real shared primitives") {
    assertEquals(
      SemanticTypes
        .expected(ValueShape.Text(minLength = Some(2), maxLength = Some(8)), emptyReferences),
      "LengthString[2,8]"
    )
    // Phone formats must reject alphabetic values.
    assertEquals(
      SemanticTypes.expected(ValueShape.Text(format = TextFormatKind.Phone), emptyReferences),
      "PhoneNumber"
    )
    assertEquals(
      SemanticTypes.expected(
        ValueShape.Text(format = TextFormatKind.Phone, minLength = Some(8), maxLength = Some(20)),
        emptyReferences
      ),
      "PhoneNumber"
    )
  }

  test("hex-color maps only to its nominal type and preserves length-facet warnings") {
    val shape = ValueShape.Text(format = TextFormatKind.HexColor)
    assertEquals(SemanticTypes.expected(shape, emptyReferences), "marcel.HexColor")
    assert(
      ShapeConformance.isConformant(
        shape,
        "marcel.HexColor",
        ShapeLookup(emptyReferences, Map.empty)
      )
    )
    assert(!ShapeConformance.isConformant(shape, "String", ShapeLookup(emptyReferences, Map.empty)))
    assert(
      !ShapeConformance.isConformant(
        ValueShape.Text(),
        "marcel.HexColor",
        ShapeLookup(emptyReferences, Map.empty)
      )
    )
    assertEquals(
      SemanticTypes.degraded(shape.copy(minLength = Some(9)), emptyReferences),
      List(SemanticTypes.DegradedFacet("minLength", "marcel.HexColor"))
    )
  }

  test("a facet the emitted type cannot carry is a warning, naming what the app really gets") {
    // Warn so authors cannot weaken the facet to pass the gate.
    assertEquals(
      SemanticTypes.degraded(
        ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Range(Some(15), Some(240))),
        emptyReferences
      ),
      List(
        SemanticTypes.DegradedFacet("min", "marcel.PositiveDuration"),
        SemanticTypes.DegradedFacet("max", "marcel.PositiveDuration")
      )
    )
    assertEquals(
      SemanticTypes.degraded(
        ValueShape.Duration(
          TimeUnit.Minutes,
          NumericDomain.Allowed(AllowedValueSet.unsafe(15, 30))
        ),
        emptyReferences
      ),
      List(SemanticTypes.DegradedFacet("allowedValues", "marcel.PositiveDuration"))
    )
    assertEquals(
      SemanticTypes.degraded(
        ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Range(Some(0), Some(240))),
        emptyReferences
      ),
      List(SemanticTypes.DegradedFacet("max", "marcel.NonNegativeDuration"))
    )
    assertEquals(
      SemanticTypes.degraded(
        ValueShape.Duration(TimeUnit.Hours, NumericDomain.Range(Some(1), None)),
        emptyReferences
      ),
      List(SemanticTypes.DegradedFacet("min", "marcel.PositiveDuration"))
    )
    assertEquals(
      SemanticTypes.degraded(
        ValueShape.Money(ContractFixtures.currency("BRL"), Some(0), None),
        emptyReferences
      ),
      List(SemanticTypes.DegradedFacet("minCents", "MoneyCents[\"BRL\"]"))
    )
    // PhoneNumber already enforces its digit and length bounds.
    assertEquals(
      SemanticTypes
        .degraded(ValueShape.Text(TextFormatKind.Phone, Some(8), Some(20)), emptyReferences),
      List(
        SemanticTypes.DegradedFacet("minLength", "PhoneNumber"),
        SemanticTypes.DegradedFacet("maxLength", "PhoneNumber")
      )
    )
  }

  test("a facet the emitted type does carry is silent") {
    // Report only facets that the mapped domain type can lose.
    List(
      ValueShape.Integer(NumericDomain.Range(Some(1), Some(5))),
      ValueShape.Integer(NumericDomain.Range(Some(1), None)),
      ValueShape.Integer(NumericDomain.Range(Some(0), None)),
      ValueShape.Integer(NumericDomain.Unbounded),
      ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Range(Some(0), None)),
      ValueShape.Duration(TimeUnit.Days),
      ValueShape.Text(minLength = Some(2), maxLength = Some(8)),
      ValueShape.Text(format = TextFormatKind.Phone),
      ValueShape.DateTime
    ).foreach(shape =>
      assertEquals(SemanticTypes.degraded(shape, emptyReferences), Nil, shape.toString)
    )
  }

  test("a rule with no declared deadline asks its test only for the rejection") {
    val rule = Rule(
      "customer-cancel-window",
      "Customers cancel up to three hours before",
      Some("A customer may cancel only while the start is more than three hours away."),
      List("cancel-appointment-by-customer"),
      RuleSeverity.Blocking,
      NonEmptyList.of(Enforcement.Validation("CANCEL_WINDOW_CLOSED"))
    )
    assertEquals(SourceScaffolder.ruleObligation(rule), "prove the rejection")
  }

  test("a min-time-before rule asks for the boundary by name, because the contract knows it") {
    // The rejection test must cover the exact boundary, not only a late case.
    val rule = Rule(
      "customer-cancel-window",
      "Customers cancel up to three hours before",
      None,
      List("cancel-appointment-by-customer"),
      RuleSeverity.Blocking,
      NonEmptyList.of(
        Enforcement.MinTimeBefore(
          "CANCEL_WINDOW_CLOSED",
          "appointment",
          TemporalAnchor("startAt"),
          TimeAmount(3, TimeUnit.Hours)
        )
      )
    )
    assertEquals(
      SourceScaffolder.ruleObligation(rule),
      "prove the boundary: exactly 3 hours before startAt is still allowed, a moment later is not"
    )
  }

  test("a one-unit window reads as a person would say it") {
    val rule = Rule(
      "minimum-lead-time",
      "Bookings need at least one hour of notice",
      None,
      List("book-appointment"),
      RuleSeverity.Blocking,
      NonEmptyList.of(
        Enforcement.MinTimeBefore(
          "BOOKING_TOO_SOON",
          "appointment",
          TemporalAnchor("startAt"),
          TimeAmount(1, TimeUnit.Hours)
        )
      )
    )
    assertEquals(
      SourceScaffolder.ruleObligation(rule),
      "prove the boundary: exactly 1 hour before startAt is still allowed, a moment later is not"
    )
  }

  test("scaffold dedupe uses pending refs but a bare same-named object is not a handler") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-scaffold-ref-test"))
    val shared = workspace.resolve("shared/MarcelContractPending.scala")
    val jvm = workspace.resolve("jvm/Handlers.scala")
    Files.createDirectories(shared.getParent)
    Files.createDirectories(jvm.getParent)
    Files.writeString(shared, "package app\n// marcel-pending: LeadNote\nobject LeadNote\n")
    Files.writeString(jvm, "package app\nobject CreateLeadHandler\n")
    val entity =
      Entity("lead", "Lead", "Lead", "Um contato.", Nil, visibility = Visibility.Authenticated)
    val command = UseCase.Command(
      "create-lead",
      "Criar lead",
      "CreateLeadCommand",
      effects = NonEmptyList.of(Effect.Create("lead"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity)),
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    val actual = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "CreateLeadCommand",
          OperationKind.Command,
          Nil,
          None,
          SpecAccess.Declared(ActualAccess.Authenticated),
          None,
          SourceLocation("shared/Commands.scala", 1),
          SourceLocation("shared/Commands.scala", 1)
        )
      )
    )
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(workspace, ContractFixtures.loadedContract(contract), actual)
    )
    assert(Files.readString(shared).contains("marcel-pending: Lead\n"))
    assert(Files.readString(jvm).contains("object CreateLeadHandler"))
    assert(
      Files
        .readString(workspace.resolve("jvm/MarcelContractPendingHandlers.scala"))
        .contains("object CreateLeadHandler extends Handler(CreateLeadCommand)")
    )
  }

  test("managed comment refresh never crosses code and removes obsolete valid blocks") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-comment-safety-test"))
    val source = workspace.resolve("shared/Commands.scala")
    Files.createDirectories(source.getParent)
    Files.writeString(
      source,
      """// marcel-contract:start Orphan
// bloco interrompido
val mustSurvive = 1
// marcel-contract:start CreateOrderCommand
// antigo
// marcel-contract:end
case class CreateOrderCommand()
// marcel-contract:start RemovedCommand
// removido da spec
// marcel-contract:end
object Unrelated
"""
    )
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      effects = NonEmptyList.of(Effect.EmitEvent("OrderCreated"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    ManagedComments.refresh(workspace, ContractFixtures.loadedContract(contract))
    val refreshed = Files.readString(source)
    assert(refreshed.contains("val mustSurvive = 1"))
    assert(refreshed.contains("marcel-contract:start Orphan"))
    assert(refreshed.contains("Use case: Criar pedido"))
    assert(!refreshed.contains("RemovedCommand"))
  }

  test("navigation and test scaffolds are compile-safe pending implementation shells") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-page-test-scaffold-test"))
    val page = UseCase.Navigation(
      "orders-page",
      "Pedidos",
      "OrdersPage",
      route = "/orders"
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(page), Nil, Nil))
    )

    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        workspace,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    )
    val pageSource =
      Files.readString(workspace.resolve("js/pages/MarcelContractPendingPages.scala"))
    val testSource = Files.readString(workspace.resolve("test/MarcelContractPendingSpec.scala"))
    assert(pageSource.contains("object OrdersPage:"))
    assert(
      pageSource.contains(
        "Contract route to wire in shared/AppPaths.scala and js/AppRoutes.scala: /orders"
      )
    )
    assert(testSource.contains("contract-ref: orders-page"))
    assert(testSource.contains("class OrdersPageContractTestPending extends FunSuite"))
    assert(
      SourceScaffolder
        .pending(WorkspaceSourceSnapshot.read(workspace))
        .exists(_.contains("test:orders-page"))
    )
  }

  test("test obligations do not retrofit legacy declarations") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-legacy-test-obligation-test"))
    val page = UseCase.Navigation(
      "orders-page",
      "Pedidos",
      "OrdersPage",
      route = "/orders"
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(page), Nil, Nil))
    )
    val actual = AppContractSnapshot(
      navigations = List(
        ActualNavigation("OrdersPage", "/orders", SourceLocation("js/App.scala", 1))
      )
    )

    val changes =
      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(workspace, ContractFixtures.loadedContract(contract), actual)
      )

    assert(!changes.exists(_.path.endsWith("MarcelContractPendingSpec.scala")))
    assertEquals(
      SourceScaffolder
        .missingObligationMarkers(
          WorkspaceSourceSnapshot.read(workspace),
          ContractFixtures.loadedContract(contract)
        ),
      Nil
    )
  }

  test("a transition rule's TODO lands once, in its owning command's pending handler") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-transition-rule-todo-test"))
    val finishTicket = UseCase.Command(
      "finish-ticket",
      "Concluir chamado",
      "FinishTicketCommand",
      description = Some("Conclui o chamado."),
      args = List(Field("ticketId", "Chamado", ValueShape.Reference("ticket"))),
      effects = NonEmptyList.of(Effect.Transition("ticket", "finish"))
    )
    val rule = Rule(
      "may-finish",
      "Pode concluir",
      None,
      List(finishTicket.id),
      RuleSeverity.Blocking,
      Enforcement.Workflow("finish", "MAY_NOT_FINISH")
    )
    val entity = Entity(
      "ticket",
      "Chamado",
      "Ticket",
      "Um chamado.",
      List(Field("status", "Estado", ValueShape.EnumRef("ticket-status"))),
      lifecycle = Some(
        Lifecycle(
          "status",
          "ticket-status",
          "draft",
          List(
            Transition(
              "finish",
              NonEmptyList.of("draft"),
              "done",
              "TicketFinishCommand",
              rules = List(rule.id)
            )
          )
        )
      ),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    val enumeration = ContractEnum(
      "ticket-status",
      "Estado",
      "TicketStatus",
      "Estado do chamado.",
      NonEmptyList.of(
        EnumValue("draft", "Rascunho", "Draft", "Em aberto."),
        EnumValue("done", "Concluído", "Done", "Concluído.")
      )
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(List(entity), List(enumeration)),
      domains = List(Domain("main", None, None, List(finishTicket), List(rule), Nil))
    )

    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        workspace,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    )
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        workspace,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    )
    val generated = Files.readString(workspace.resolve("jvm/MarcelContractPendingHandlers.scala"))
    assertEquals("TODO rule may-finish: Pode concluir".r.findAllMatchIn(generated).length, 1)
    assert(!Files.exists(workspace.resolve("shared/MarcelContractPendingLifecycle.scala")))
  }

  test("real fresh-skeleton sync compiles both platforms, is idempotent and checks clean") {
    val repository = Path.of(".").toAbsolutePath.normalize
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-real-sync-fixture"))
    val framework = repository.resolve("framework")
    copyTree(framework.resolve(".skeleton"), workspace.root)
    val bloop = AppWorkspace.bloopHeapOpt

    FrameworkJars.renderDevProject(workspace.root)

    val status = ContractEnum(
      "ticket-status",
      "Estado",
      "TicketStatus",
      "Estado do chamado.",
      NonEmptyList.of(
        EnumValue("draft", "Rascunho", "Draft", "Ainda em rascunho."),
        EnumValue("rejected", "Rejeitado", "Rejected", "Foi rejeitado."),
        EnumValue("approved", "Aprovado", "Approved", "Foi aprovado.")
      )
    )
    val ticket = Entity(
      "ticket",
      "Chamado",
      "Ticket",
      "Um chamado.",
      List(Field("status", "Estado", ValueShape.EnumRef("ticket-status"))),
      lifecycle = Some(
        Lifecycle(
          "status",
          "ticket-status",
          "draft",
          List(
            Transition(
              "finish",
              NonEmptyList.of("draft", "rejected"),
              "approved",
              "TicketFinishCommand",
              Access.Public,
              rules = List("may-finish")
            )
          )
        )
      ),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    val page = UseCase.Navigation(
      "tickets-page",
      "Chamados",
      "TicketsPage",
      description = Some("Lista os chamados."),
      access = Access.Public,
      route = "/tickets"
    )
    val home = UseCase.Navigation(
      "home-page",
      "Início",
      "HomePage",
      description = Some("Mostra a página inicial."),
      access = Access.Public,
      route = "/"
    )
    val create = UseCase.Command(
      "create-ticket",
      "Criar chamado",
      "CreateTicketCommand",
      description = Some("Cria um novo chamado."),
      args = List(Field("title", "Título", ValueShape.Text())),
      // A public transition with rules needs an owning use case.
      effects = NonEmptyList.of(Effect.Create("ticket"), Effect.Transition("ticket", "finish")),
      rules = List("valid-title")
    )
    val validTitle = Rule(
      "valid-title",
      "Título válido",
      None,
      List("create-ticket"),
      RuleSeverity.Blocking,
      Enforcement.Validation("INVALID_TITLE")
    )
    val mayFinish = Rule(
      "may-finish",
      "Pode concluir",
      None,
      List("create-ticket"),
      RuleSeverity.Blocking,
      Enforcement.Workflow("finish", "MAY_NOT_FINISH")
    )
    val contract = ContractFixtures.initializedDocument.copy(
      header =
        Some(ContractFixtures.appHeader("Chamados", "Gerencia chamados.", IdentityMode.LoggedIn)),
      model = ContractModel(List(ticket), List(status)),
      domains = List(
        Domain("main", None, None, List(home, page, create), List(validTitle, mayFinish), Nil)
      )
    )
    Files.writeString(
      workspace.resolve(".studio/app-contract.json"),
      Printer.spaces2.copy(dropNullValues = true).print(contract.asJson)
    )
    Files.copy(
      repository.resolve("framework/contract/app-contract.schema.json"),
      workspace.resolve(".studio/app-contract.schema.json"),
      StandardCopyOption.REPLACE_EXISTING
    )

    val first = AppScaffoldCommand.run(workspace)
    assertEquals(
      first.status,
      ReportStatus.Changed,
      clues(first.renderHuman(ReportSubject.Scaffold))
    )
    assert(first.changes.exists(_.path == "shared/Entities.scala"))
    assert(first.changes.exists(_.path == "shared/RuleErrors.scala"))
    val ruleErrors = Files.readString(workspace.resolve("shared/RuleErrors.scala"))
    assert(ruleErrors.contains("""inline val InvalidTitle = "INVALID_TITLE""""), ruleErrors)
    assert(ruleErrors.contains("""inline val MayNotFinish = "MAY_NOT_FINISH""""), ruleErrors)
    assert(first.changes.exists(_.path.endsWith("MarcelContractPendingPages.scala")))
    assert(first.changes.exists(_.path.endsWith("MarcelContractPendingSpec.scala")))
    assert(first.changes.exists(_.path.endsWith("MarcelContractPendingHandlers.scala")))
    // Owned transition rules stay on the owning handler.
    assert(!first.changes.exists(_.path.endsWith("MarcelContractPendingLifecycle.scala")))
    assert(first.pending.exists(_.contains("test:transition:ticket:finish")))

    run(
      List(
        "scala-cli",
        "compile",
        "project.scala",
        "test/project.scala",
        "test",
        "shared",
        "jvm",
        bloop,
        "--platform",
        "jvm"
      ),
      workspace.root
    )

    val second = AppScaffoldCommand.run(workspace)
    assertEquals(second.changes, Nil)
    assertEquals(second.status, ReportStatus.Conflict)

    val originalPendingTests =
      Files.readString(workspace.resolve("test/MarcelContractPendingSpec.scala"))
    Files.writeString(
      workspace.resolve("test/MarcelContractPendingSpec.scala"),
      originalPendingTests.linesIterator
        .filterNot(_.trim == "// marcel-contract-test: create-ticket")
        .mkString("\n") + "\n"
    )
    val missingEvidence = AppVerifyCommand.run(workspace)
    assert(
      missingEvidence.issues.exists(issue =>
        issue.code == DriftCode.MissingContractObligationMarker && issue.message.contains(
          "create-ticket"
        )
      )
    )
    Files.writeString(
      workspace.resolve("test/MarcelContractPendingSpec.scala"),
      originalPendingTests
    )

    def rewrite(relative: String)(change: String => String): Unit =
      val path = workspace.resolve(relative)
      Files.writeString(path, change(Files.readString(path)))
    rewrite("js/pages/MarcelContractPendingPages.scala")(
      _.linesIterator.filterNot(_.contains("marcel-pending:")).mkString("\n") + "\n"
    )
    rewrite("test/MarcelContractPendingSpec.scala")(
      _.linesIterator.filterNot(_.contains("marcel-pending:")).mkString("\n") + "\n"
    )
    rewrite("jvm/MarcelContractPendingHandlers.scala")(
      _.linesIterator.filterNot(_.contains("marcel-pending:")).mkString("\n") + "\n"
    )
    rewrite("shared/MarcelContractPending.scala")(
      _.linesIterator.filterNot(_.contains("marcel-pending:")).mkString("\n") + "\n"
    )
    rewrite("jvm/AppMain.scala") { source =>
      source
        .replace(
          "MarcelApp[Schema, AuthContext, CommandPorts, Ports, EmptyTuple]",
          "MarcelApp[Schema, AuthContext, CommandPorts, Ports, CreateTicketHandler.type *: EmptyTuple]"
        )
        .replace(
          "val handlers: EmptyTuple = EmptyTuple",
          "val handlers: CreateTicketHandler.type *: EmptyTuple = CreateTicketHandler *: EmptyTuple"
        )
    }
    rewrite("shared/AppPaths.scala")(
      _ + "  transparent inline def tickets = \"/tickets\"\n"
    )
    rewrite("js/AppRoutes.scala")(
      _.replace(
        "Route.static[Page.Home](AppPaths.home)(Page.Home(HomePage.init))",
        "Route.static[Page.Home](AppPaths.home)(Page.Home(HomePage.init)),\n    Route.static[Page.Tickets](AppPaths.tickets)(Page.Tickets(TicketsPage.init))"
      )
    )
    rewrite("js/App.scala") { source =>
      source
        .replace(
          "case Home(model: HomePage.Model) extends Page[HomePage.Model], PublicPage",
          "case Home(model: HomePage.Model) extends Page[HomePage.Model], PublicPage\n    case Tickets(model: TicketsPage.Model) extends Page[TicketsPage.Model], PublicPage"
        )
        .replace(
          "case Home(m: HomePage.Msg)",
          "case Home(m: HomePage.Msg)\n    case Tickets(m: TicketsPage.Msg)"
        )
        .replace(
          "case Page.Home(pm) => HomePage.view(pm, db, viewer, authContext).map(PageMsg.Home(_))",
          "case Page.Home(pm) => HomePage.view(pm, db, viewer, authContext).map(PageMsg.Home(_))\n    case Page.Tickets(pm) => TicketsPage.view(pm, db, viewer, authContext).map(PageMsg.Tickets(_))"
        )
        .replace(
          "(newPm, effect.map(PageMsg.Home(_)))",
          "(newPm, effect.map(PageMsg.Home(_)))\n    case (Page.Tickets(pm), PageMsg.Tickets(m)) =>\n      val (newPm, effect) = TicketsPage.update(pm, db, viewer, authContext, m)\n      (newPm, effect.map(PageMsg.Tickets(_)))\n    case _ => throw new MatchError((page, msg))"
        )
        .replace(
          "case Page.Home(model) => HomePage.subscriptions(model).map(PageMsg.Home(_))",
          "case Page.Home(model) => HomePage.subscriptions(model).map(PageMsg.Home(_))\n    case Page.Tickets(_) => Sub.None"
        )
    }

    val checked = AppVerifyCommand.run(workspace)
    assertEquals(
      checked.status,
      ReportStatus.Clean,
      clues(checked.renderHuman(ReportSubject.PublishGate))
    )
    assertEquals(checked.pending, Nil)
    val completedMutation = AppScaffoldCommand.run(workspace)
    assertEquals(completedMutation.status, ReportStatus.Clean)
    assertEquals(completedMutation.changes, Nil)

    AppWorkspace.write(
      workspace,
      "js/pages/DomTitlePage.scala",
      "package app\n\nobject DomTitlePage:\n  def title(): String = org.scalajs.dom.document.title\n"
    )
    rewrite("test/MarcelContractPendingSpec.scala")(
      _.linesIterator
        .filterNot(_.trim == "// marcel-contract-test: create-ticket")
        .mkString("\n") + "\n"
    )
    rewrite("jvm/MarcelContractPendingHandlers.scala") { source =>
      assert(source.contains("  ) = ???"), source)
      source.replace(
        "  ) = ???",
        "  ) =\n    val _ = java.nio.file.Files.exists(java.nio.file.Path.of(\"x\"))\n    ???"
      )
    }
    val violating = AppVerifyCommand.run(workspace)
    assertEquals(
      violating.status,
      ReportStatus.Conflict,
      clues(violating.renderHuman(ReportSubject.PublishGate))
    )
    val violatingCodes = violating.issues.map(_.code).toSet
    assert(
      violatingCodes(InspectionCode.FrontendBoundaryViolation),
      clues(violating.renderHuman(ReportSubject.PublishGate))
    )
    assert(
      violatingCodes(InspectionCode.DirectIoInHandler),
      clues(violating.renderHuman(ReportSubject.PublishGate))
    )
    assert(
      violatingCodes(DriftCode.MissingContractObligationMarker),
      clues(violating.renderHuman(ReportSubject.PublishGate))
    )
    val applied = AppScaffoldCommand.run(workspace)
    val appliedCodes = applied.issues.map(_.code).toSet
    assert(
      !appliedCodes(InspectionCode.FrontendBoundaryViolation),
      clues(applied.renderHuman(ReportSubject.Scaffold))
    )
    assert(
      !appliedCodes(InspectionCode.DirectIoInHandler),
      clues(applied.renderHuman(ReportSubject.Scaffold))
    )
  }

  test("managed comments include JSON-owned rules, shows and triggers in Portuguese") {
    val entity = Entity(
      "order",
      "Pedido",
      "Order",
      "Pedido do cliente.",
      Nil,
      visibility = Visibility.Authenticated
    )
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      schedule = Some(ScheduleMechanism.Delayed),
      effects = NonEmptyList.of(Effect.Create("order")),
      rules = List("valid-order")
    )
    val navigation = UseCase.Navigation(
      "orders",
      "Pedidos",
      "OrdersPage",
      shows = List("order"),
      triggers = List("create-order"),
      route = "/orders"
    )
    val rule = Rule(
      "valid-order",
      "Pedido válido",
      Some("O pedido deve estar completo."),
      List("create-order"),
      RuleSeverity.Warning,
      Enforcement.Advisory
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity)),
      domains = List(Domain("main", None, None, List(command, navigation), List(rule), Nil))
    )
    val commandBlock =
      ManagedComments.useCaseBlock(command, ContractFixtures.loadedContract(contract))
    val navigationBlock =
      ManagedComments.useCaseBlock(navigation, ContractFixtures.loadedContract(contract))
    assert(commandBlock.contains("Pedido válido — O pedido deve estar completo."))
    assert(commandBlock.contains("Schedule: delayed"))
    assert(navigationBlock.contains("Shows: Pedido"))
    assert(navigationBlock.contains("Triggers: Criar pedido"))
  }

  test("managed comments can be checked without modifying source") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-comment-check"))
    val shared = workspace.resolve("shared")
    Files.createDirectories(shared)
    val source = shared.resolve("Commands.scala")
    val original = "case class CreateOrderCommand()\n"
    Files.writeString(source, original)
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      description = Some("Registra um pedido."),
      effects = NonEmptyList.of(Effect.EmitEvent("OrderCreated"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )

    assert(
      ManagedComments
        .staleDiagnostics(workspace, ContractFixtures.loadedContract(contract))
        .nonEmpty
    )
    assertEquals(Files.readString(source), original)
    assert(ManagedComments.refresh(workspace, ContractFixtures.loadedContract(contract)).nonEmpty)
    assertEquals(
      ManagedComments.staleDiagnostics(workspace, ContractFixtures.loadedContract(contract)),
      Nil
    )
  }

  test("TASTy extraction reads app declarations without running them") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-tasty-test"))
    def write(relative: String, value: String): Unit =
      val path = workspace.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)
    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write(
      "shared/Marcel.scala",
      """package marcel

package core {
trait Entity[A]
trait CommandSpec[S, C, A, P]
}

package read {
trait QuerySpec[S, C, A, P, R]
trait LiveQuerySpec[S, C, A, P, R]
}
"""
    )
    write(
      "shared/App.scala",
      """package app
import java.time.Instant
import marcel.core.*
import marcel.read.*
enum OrderStatus:
  case Open, Closed
case class Order(id: String, createdAt: Instant, updatedAt: Instant, number: String, status: OrderStatus) extends Entity[Order]
case class CreateOrderCommand(number: String)
object CreateOrderCommand extends CommandSpec[Any, Any, CreateOrderCommand, Any]
case class CloseOrderCommand(number: String)
object CloseOrderCommand extends CommandSpec[Any, Any, CloseOrderCommand, Any]
case class TrackOrderArgs(number: String)
object TrackOrderQuerySpec extends QuerySpec[Any, Any, TrackOrderArgs, Any, String]
case class OpenOrderCountArgs(status: OrderStatus)
object OpenOrderCount extends LiveQuerySpec[Any, Any, OpenOrderCountArgs, Any, Long]
object OpenOrderTotal extends LiveQuerySpec[Any, Any, OpenOrderCountArgs, Unit, Long]
case class Schema(order: Order)
"""
    )
    write(
      "jvm/MarcelJvm.scala",
      """package marcel

package handlers {
import marcel.read.*

trait CommandHandler[S, C, F, A, P]
trait ServerQueryHandler[S, C, F, A, P, R]
abstract class LiveQueryHandler[S, C, A, P, R](val spec: LiveQuerySpec[S, C, A, P, R])
abstract class PublicLiveQueryHandler[S, C, A, R](publicSpec: LiveQuerySpec[S, C, A, Unit, R])
    extends LiveQueryHandler[S, C, A, Unit, R](publicSpec)
}
"""
    )
    write(
      "jvm/AppMain.scala",
      """package app
import marcel.core.*, marcel.handlers.*, marcel.read.*
abstract class Handler[A](spec: CommandSpec[Any, Any, A, Any]) extends CommandHandler[Any, Any, Any, A, Any]
abstract class ServerQuery[A, R](spec: QuerySpec[Any, Any, A, Any, R]) extends ServerQueryHandler[Any, Any, Any, A, Any, R]
object CreateOrderHandler extends Handler(CreateOrderCommand)
object CloseOrderHandler extends Handler(CloseOrderCommand)
object TrackOrderQuery extends ServerQuery(TrackOrderQuerySpec)
object OpenOrderCountHandler extends LiveQueryHandler(OpenOrderCount)
object OpenOrderTotalHandler extends PublicLiveQueryHandler(OpenOrderTotal)
object AppMain:
  val handlers = (CreateOrderHandler)
  def queries = List(TrackOrderQuery)
  def liveQueries = List(OpenOrderCountHandler, OpenOrderTotalHandler)
  val unrelated = CloseOrderHandler
"""
    )
    write("js/Dummy.scala", "package app\nobject Dummy\n")

    val actual = AppWorkspace.inspectedJvmAt(workspace).contract
    assertEquals(actual.entities.map(_.ref), List("Order"))
    assertEquals(
      actual.enums.map(value => value.ref -> value.values),
      List("OrderStatus" -> List("Open", "Closed"))
    )
    assertEquals(
      actual.operations.map(_.ref),
      List(
        "CloseOrderCommand",
        "CreateOrderCommand",
        "OpenOrderCount",
        "OpenOrderTotal",
        "TrackOrderQuerySpec"
      )
    )
    assertEquals(
      actual.operations
        .filter(_.kind == OperationKind.LiveQuery)
        .map(live => (live.ref, live.resultType.map(_.contractSpelling), live.handler.map(_.line))),
      List(("OpenOrderCount", Some("Long"), Some(8)), ("OpenOrderTotal", Some("Long"), Some(9)))
    )
    assert(actual.operations.forall(_.handler.nonEmpty))
    assertEquals(
      actual.registrations.map(_.ref).sorted,
      List("CreateOrderCommand", "OpenOrderCount", "OpenOrderTotal", "TrackOrderQuerySpec")
    )
    assertEquals(actual.schemaEntities, List("Order"))
  }

  test("the schema bounds a temporal offset amount to 1..maxFiniteAmount of its unit") {
    val rule = ContractTemporalRule(
      "bounded-timer",
      "Temporizador limitado",
      "Exercita os limites concretos de duração.",
      NonEmptyList.of("remind"),
      "timed",
      "bounded",
      TemporalAnchor("dueAt"),
      AlreadyPast.FireNow,
      TemporalOffset.At,
      action = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("SpecOnly")))
    )
    val remind = UseCase.Command(
      "remind",
      "Lembrar",
      "RemindCommand",
      effects = NonEmptyList.of(Effect.EmitEvent("Reminded")),
      schedule = Some(ScheduleMechanism.TemporalRule)
    )
    val timed = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities =
        List(
          Entity(
            "timed",
            "Cronometrado",
            "Timed",
            "Algo com prazo.",
            List(Field("dueAt", "Prazo", ValueShape.DateTime)),
            visibility = Visibility.Authenticated
          )
        )
      ),
      domains = List(Domain("timers", None, None, List(remind), Nil, Nil))
    )
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-temporal-schema-bounds"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    Files.copy(
      ContractFixtures.canonicalSchemaPath,
      studio.resolve("app-contract.schema.json")
    )
    val contractPath = workspace.appContract
    def isOffSchema(loaded: Either[ContractRejected, LoadedContract]): Boolean = loaded match
      case Left(ContractRejected.Unreadable(_)) => true
      case _ => false
    TemporalUnit.values.foreach { unit =>
      val maximum = TemporalUnit.maxFiniteAmount(unit)
      val boundary = timed.copy(
        temporalRules = List(
          rule.copy(offset =
            TemporalOffset.Shifted(TemporalDirection.After, ContractFixtures.span(maximum, unit))
          )
        )
      )
      Files.writeString(contractPath, boundary.asJson.spaces2, StandardCharsets.UTF_8)
      val loadedBoundary = ContractLoader.load(workspace)
      assert(!isOffSchema(loadedBoundary), clues(unit, maximum, loadedBoundary))

      // No TemporalSpan holds the amount, so only the JSON can spell it.
      val outside = boundary.asJson.hcursor
        .downField("temporalRules")
        .downArray
        .downField("offset")
        .downField("amount")
        .set((maximum + 1).asJson)
        .top
        .getOrElse(fail("expected the boundary rule to carry an offset amount"))
      Files.writeString(contractPath, outside.spaces2, StandardCharsets.UTF_8)
      assert(isOffSchema(ContractLoader.load(workspace)), clues(unit, maximum))
    }
  }

  test("the temporal offset decoder rejects an amount the schema rejects") {
    TemporalUnit.values.foreach { unit =>
      val maximum = TemporalUnit.maxFiniteAmount(unit)
      def decoded(amount: Long) =
        Json
          .obj("kind" -> "before".asJson, "amount" -> amount.asJson, "unit" -> unit.asJson)
          .as[TemporalOffset]
      assertEquals(
        decoded(maximum),
        Right(
          TemporalOffset.Shifted(TemporalDirection.Before, ContractFixtures.span(maximum, unit))
        ),
        clues(unit)
      )
      assertEquals(
        decoded(1),
        Right(TemporalOffset.Shifted(TemporalDirection.Before, ContractFixtures.span(1, unit))),
        clues(unit)
      )
      assert(decoded(maximum + 1).isLeft, clues(unit))
      assert(decoded(0).isLeft, clues(unit))
    }
  }

  test("NumericDomain.range gives an unbounded domain one canonical representation") {
    assertEquals(NumericDomain.range(None, None), NumericDomain.Unbounded)
    assertEquals(
      NumericDomain.range(Some(15), None),
      NumericDomain.Range(Some(15), None)
    )
  }

  test("NumericDomain.encode writes each domain alternative directly") {
    assertEquals(NumericDomain.encode(NumericDomain.Unbounded).noSpaces, "{}")
    assertEquals(
      NumericDomain.encode(NumericDomain.Range(Some(15), None)).noSpaces,
      """{"min":15}"""
    )
    assertEquals(
      NumericDomain.encode(NumericDomain.Allowed(AllowedValueSet.unsafe(15, 30))).noSpaces,
      """{"allowedValues":[15,30]}"""
    )
  }

  test("NumericDomain.decode accepts each alternative and refuses a mixed domain") {
    def cursor(raw: String) = parse(raw).getOrElse(fail(s"invalid fixture: $raw")).hcursor

    assertEquals(
      NumericDomain.decode(cursor("""{"min":15}""")),
      Right(NumericDomain.Range(Some(15), None))
    )
    assertEquals(
      NumericDomain.decode(cursor("""{"allowedValues":[15,30]}""")),
      Right(NumericDomain.Allowed(AllowedValueSet.unsafe(15, 30)))
    )
    assert(
      NumericDomain.decode(cursor("""{"min":15,"allowedValues":[15,30]}""")).isLeft
    )
  }

  test("NumericDomain.decode refuses a single or repeated allowed value") {
    def cursor(raw: String) = parse(raw).getOrElse(fail(s"invalid fixture: $raw")).hcursor

    List("""{"allowedValues":[15]}""", """{"allowedValues":[15,15]}""").foreach: raw =>
      assertEquals(
        NumericDomain.decode(cursor(raw)).left.map(_.message),
        Left("an allowed-value set must contain at least two distinct values"),
        raw
      )
  }

  test("temporal extraction is compilation-gated and never runs app initializers") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-temporal-tasty-test"))
    val marker = workspace.resolve("initializer-ran")
    def write(relative: String, value: String): Unit =
      val path = workspace.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)
    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write(
      "shared/Marcel.scala",
      """package marcel

package core {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration

trait Entity[A]
}

package rules {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration

trait TemporalField[T]
given TemporalField[Instant] = new TemporalField[Instant] {}
final class TemporalRuleGroup
final class TemporalRuleSet[S]
final class AtBuilder[E]:
  def apply[T](field: E => T, key: String)(using TemporalField[T]): TemporalRuleBuilder[E] = new TemporalRuleBuilder[E]
enum AlreadyPast:
  case Skip, FireNow
final class TemporalRuleBuilder[E]:
  def minus(d: FiniteDuration): TemporalRuleBuilder[E] = this
  def onlyWhile(value: E => Boolean): TemporalRuleBuilder[E] = this
  def ifAlreadyPast(policy: AlreadyPast): TemporalRuleTerminal[E] = new TemporalRuleTerminal[E]
final class TemporalRuleTerminal[E]:
  def emit(value: E => List[Any]): TemporalRuleGroup = new TemporalRuleGroup
object TemporalRule:
  def at[E]: AtBuilder[E] = new AtBuilder[E]
object TemporalRules:
  def of[S](groups: TemporalRuleGroup*): TemporalRuleSet[S] = new TemporalRuleSet[S]
  def empty[S]: TemporalRuleSet[S] = new TemporalRuleSet[S]
}

package boot {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration
import marcel.rules.*

trait MarcelApp[S]:
  def temporalRules: TemporalRuleSet[S]
}
"""
    )
    write(
      "shared/App.scala",
      s"""package app
import marcel.core.*
import marcel.rules.*
import marcel.rules.given
import java.time.Instant
import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
case class Task(id: String, createdAt: Instant, updatedAt: Instant, dueAt: Instant, open: Boolean) extends Entity[Task]
case class Schema(task: Task)
val MustNotRun = Files.writeString(Path.of(${marker.toString.asJson.noSpaces}), "ran")
val AppTemporalRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "due-reminder")
    .minus(24.hours)
    .onlyWhile(_.open)
    .ifAlreadyPast(AlreadyPast.FireNow)
    .emit(_ => List(new Object))
)
val OtherTemporalRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema]()
"""
    )
    write(
      "jvm/AppMain.scala",
      """package app
import marcel.rules.*
object AppMain:
  def temporalRules: TemporalRuleSet[Schema] = AppTemporalRules
"""
    )
    val actual = AppWorkspace.inspectedJvmAt(workspace).contract
    assert(!Files.exists(marker))
    assertEquals(
      actual.temporalRules.map(rule =>
        (rule.entityRef, rule.key, rule.anchor.toString, rule.offsetMillis, rule.registered)
      ),
      List(("Task", "due-reminder", "dueAt", -86_400_000L, true))
    )
    assertEquals(actual.temporalRuleIssues, Nil)

    write(
      "jvm/AppMain.scala",
      """package app
import marcel.rules.*
object AppMain:
  val temporalRules: TemporalRuleSet[Schema] =
    println(AppTemporalRules)
    OtherTemporalRules
"""
    )
    val loggingActual = AppWorkspace.inspectedJvmAt(workspace).contract
    val registrations = loggingActual.temporalRuleSets.map(set => set.name -> set.registered).toMap
    assertEquals(registrations("AppTemporalRules"), false)
    assertEquals(registrations("OtherTemporalRules"), true)
    assertEquals(loggingActual.temporalRuleIssues, Nil)

    write(
      "jvm/AppMain.scala",
      """package app
import marcel.boot.*
import marcel.rules.*
object AppMain extends MarcelApp[Schema]:
  override def temporalRules: TemporalRuleSet[Schema] = marcel.rules.TemporalRules.empty[Schema]
"""
    )
    val emptyDefActual = AppWorkspace.inspectedJvmAt(workspace).contract
    assert(emptyDefActual.temporalRuleSets.forall(!_.registered))
    assertEquals(emptyDefActual.temporalRuleIssues, Nil)

    write(
      "jvm/AppMain.scala",
      """package app
import marcel.boot.*
import marcel.rules.*
object AppMain extends MarcelApp[Schema]:
  override val temporalRules: TemporalRuleSet[Schema] = TemporalRules.empty[Schema]
"""
    )
    val emptyValActual = AppWorkspace.inspectedJvmAt(workspace).contract
    assert(emptyValActual.temporalRuleSets.forall(!_.registered))
    assertEquals(emptyValActual.temporalRuleIssues, Nil)

    write(
      "jvm/AppMain.scala",
      """package app
import marcel.rules.*
object AppMain:
  def temporalRules: TemporalRuleSet[Schema] =
    if System.currentTimeMillis() >= 0 then AppTemporalRules else OtherTemporalRules
"""
    )
    val conditionalActual = AppWorkspace.inspectedJvmAt(workspace).contract
    assert(conditionalActual.temporalRuleSets.forall(!_.registered))
    assert(
      conditionalActual.temporalRuleIssues.exists(_.message.contains("conditional expression"))
    )
  }

  test("write constraint extraction normalizes registration and literal metadata") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-write-constraint-tasty-test"))
    def write(relative: String, value: String): Unit =
      val path = workspace.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)
    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write(
      "shared/Marcel.scala",
      """package marcel

package rules {
enum MutationVerb:
  case Create, Update, Delete
final class WriteConstraint
object WriteConstraint:
  def on[E](
      ruleId: String,
      code: String,
      verbs: Set[MutationVerb] = Set(MutationVerb.Create, MutationVerb.Update, MutationVerb.Delete),
      fields: Set[String] = Set.empty
  )(
      check: Any => Option[String]
  ): WriteConstraint = new WriteConstraint
final class WriteConstraintSet
object WriteConstraintSet:
  def apply(entries: WriteConstraint*): WriteConstraintSet = new WriteConstraintSet
  val empty: WriteConstraintSet = new WriteConstraintSet
}

package boot {
import marcel.rules.*

trait MarcelApp:
  def writeConstraints: WriteConstraintSet = WriteConstraintSet.empty
}
"""
    )
    write("shared/App.scala", "package app\ncase class Booking()\n")
    write(
      "jvm/services/BookingWriteConstraints.scala",
      """package app
import marcel.rules.*
object BookingWriteConstraints:
  val all: WriteConstraintSet = WriteConstraintSet(
    WriteConstraint.on[Booking](
      ruleId = "booking-hours",
      code = "OUTSIDE_BUSINESS_HOURS",
      verbs = Set(MutationVerb.Create, MutationVerb.Update),
      fields = Set("startsAt")
    )(_ => None)
  )
"""
    )
    def inspect(appMain: String): AppContractSnapshot =
      write("jvm/AppMain.scala", appMain)
      AppWorkspace.inspectedJvmAt(workspace).contract

    val actual = inspect(
      """package app
import marcel.boot.*
import marcel.rules.*
object AppMain extends MarcelApp:
  override val writeConstraints: WriteConstraintSet = BookingWriteConstraints.all
"""
    )
    assertEquals(actual.writeConstraintIssues, Nil)
    assertEquals(
      actual.writeConstraints.map(value =>
        (
          value.ruleId,
          value.code,
          value.entityRef,
          value.verbs.map(_.wireName),
          value.fields,
          value.registered
        )
      ),
      List(
        (
          "booking-hours",
          "OUTSIDE_BUSINESS_HOURS",
          "Booking",
          List("create", "update"),
          List("startsAt"),
          true
        )
      )
    )

    val emptyActual = inspect(
      """package app
import marcel.boot.*
import marcel.rules.*
object AppMain extends MarcelApp:
  override def writeConstraints: WriteConstraintSet = WriteConstraintSet.empty
"""
    )
    assert(emptyActual.writeConstraintSets.forall(!_.registered))
    assertEquals(emptyActual.writeConstraintIssues, Nil)
    assertEquals(emptyActual.writeConstraints.map(_.registered), List(false))

    write(
      "jvm/services/OtherWriteConstraints.scala",
      """package app
import marcel.rules.*
object OtherWriteConstraints:
  val all: WriteConstraintSet = WriteConstraintSet()
"""
    )
    val conditionalActual = inspect(
      """package app
import marcel.boot.*
import marcel.rules.*
object AppMain extends MarcelApp:
  override def writeConstraints: WriteConstraintSet =
    if System.currentTimeMillis() >= 0 then BookingWriteConstraints.all
    else OtherWriteConstraints.all
"""
    )
    assert(conditionalActual.writeConstraintSets.forall(!_.registered))
    assert(
      conditionalActual.writeConstraintIssues.exists(_.message.contains("conditional expression"))
    )

    write(
      "jvm/services/BookingWriteConstraints.scala",
      """package app
import marcel.rules.*
object BookingWriteConstraints:
  val all: WriteConstraintSet = WriteConstraintSet(
    WriteConstraint.on[Booking](
      ruleId = "booking-any-write",
      code = "BOOKING_INVALID"
    )(_ => None)
  )
"""
    )
    val defaultsActual = inspect(
      """package app
import marcel.boot.*
import marcel.rules.*
object AppMain extends MarcelApp:
  override val writeConstraints: WriteConstraintSet = BookingWriteConstraints.all
"""
    )
    assertEquals(defaultsActual.writeConstraintIssues, Nil)
    assertEquals(
      defaultsActual.writeConstraints.map(_.verbs.map(_.wireName)),
      List(List("create", "update", "delete"))
    )
    assertEquals(defaultsActual.writeConstraints.map(_.fields), List(Nil))

    write(
      "jvm/services/BookingWriteConstraints.scala",
      """package app
import marcel.rules.*
object BookingWriteConstraints:
  val all: WriteConstraintSet = WriteConstraintSet(
    WriteConstraint.on[Booking](
      "booking-positional",
      "BOOKING_POSITIONAL"
    )(_ => None)
  )
"""
    )
    val malformedActual = inspect(
      """package app
import marcel.boot.*
import marcel.rules.*
object AppMain extends MarcelApp:
  override val writeConstraints: WriteConstraintSet = BookingWriteConstraints.all
"""
    )
    assertEquals(malformedActual.writeConstraints, Nil)
    assert(
      malformedActual.writeConstraintIssues.exists(
        _.message.contains("requires literal named ruleId and code arguments")
      )
    )
  }

  test("temporal scaffold is inactive, idempotent and keeps ContractText in Portuguese comments") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-temporal-scaffold-test"))
    Files.writeString(
      workspace.resolve("project.scala"),
      "//> using scala 3.9.0\n//> using jvm 25\n",
      StandardCharsets.UTF_8
    )
    Files.createDirectories(workspace.resolve("shared"))
    Files.writeString(
      workspace.resolve("shared/Marcel.scala"),
      """package marcel

package core {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration

trait Entity[A]
}

package rules {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration
import marcel.async.*

trait TemporalField[T]
object TemporalField:
  given TemporalField[Instant] = new TemporalField[Instant] {}
final class TemporalRuleGroup
final class TemporalRuleSet[S]
final class AtBuilder[E]:
  def apply[T](field: E => T, key: String)(using TemporalField[T]): TemporalRuleBuilder[E] = new TemporalRuleBuilder[E]
enum AlreadyPast:
  case Skip, FireNow
final class TemporalRuleBuilder[E]:
  def minus(d: FiniteDuration): TemporalRuleBuilder[E] = this
  def plus(d: FiniteDuration): TemporalRuleBuilder[E] = this
  def withSystemWriteScope(scope: AsyncWriteScope): TemporalRuleBuilder[E] = this
  def ifAlreadyPast(policy: AlreadyPast): TemporalRuleTerminal[E] = new TemporalRuleTerminal[E]
final class TemporalRuleTerminal[E]:
  def emit(value: E => List[Any]): TemporalRuleGroup = new TemporalRuleGroup
  def escalate(steps: (String, Any)*): TemporalRuleGroup = new TemporalRuleGroup
object Step:
  def before(d: FiniteDuration)(drafts: Any => Any): Any = new Object
  def atDeadline(drafts: Any => Any): Any = new Object
  def after(d: FiniteDuration)(drafts: Any => Any): Any = new Object
object TemporalRule:
  def at[E]: AtBuilder[E] = new AtBuilder[E]
object TemporalRules:
  def of[S](groups: TemporalRuleGroup*): TemporalRuleSet[S] = new TemporalRuleSet[S]
}

package async {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration

final case class AsyncWriteScope(value: Int)
object AsyncWriteScope:
  val none: AsyncWriteScope = AsyncWriteScope(0)
}
""",
      StandardCharsets.UTF_8
    )
    Files.writeString(
      workspace.resolve("shared/Domain.scala"),
      """package app
import marcel.core.*
import java.time.Instant
case class Task(id: String, createdAt: Instant, updatedAt: Instant, dueAt: Instant) extends Entity[Task]
enum TaskStatus:
  case Open
case class Schema(task: Task)
""",
      StandardCharsets.UTF_8
    )
    val status = ContractEnum(
      "task-status",
      "Estado da tarefa",
      "TaskStatus",
      "Estado atual.",
      NonEmptyList.of(EnumValue("open", "Aberta", "Open", "Ainda aberta."))
    )
    val entity = Entity(
      "task",
      "Tarefa",
      "Task",
      "Uma tarefa.",
      List(
        Field("dueAt", "Prazo", ValueShape.DateTime),
        Field("status", "Estado", ValueShape.EnumRef("task-status"))
      ),
      visibility = Visibility.Authenticated
    )
    val remind = UseCase.Command(
      "remind-task",
      "Lembrar tarefa",
      "RemindTaskCommand",
      effects = NonEmptyList.of(Effect.EmitEvent("TaskReminded")),
      schedule = Some(ScheduleMechanism.TemporalRule)
    )
    val rule = ContractTemporalRule(
      "due-reminder",
      "Lembrar antes do prazo",
      "Avisa a pessoa responsável.",
      NonEmptyList.of(remind.id),
      "task",
      "due",
      TemporalAnchor("dueAt"),
      AlreadyPast.Skip,
      TemporalOffset
        .Shifted(TemporalDirection.Before, ContractFixtures.span(30, TemporalUnit.Minutes)),
      conditions = List(TemporalCondition("status", TemporalConditionOperator.Equals, "open")),
      action = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("TaskDueSoon")))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity), enums = List(status)),
      domains = List(Domain("tasks", None, None, List(remind), Nil, Nil)),
      temporalRules = List(rule)
    )
    val remindOperation = ActualOperation(
      "RemindTaskCommand",
      OperationKind.Command,
      Nil,
      None,
      SpecAccess.Uninspectable,
      Some(SourceLocation("jvm/Handlers.scala", 1)),
      SourceLocation("shared/Commands.scala", 1),
      SourceLocation("shared/Commands.scala", 1)
    )
    val actual = AppContractSnapshot(
      entities = List(
        ActualEntity(
          "Task",
          List(ActualField("dueAt", "Instant", "Instant")),
          SourceLocation("shared/Task.scala", 1)
        )
      ),
      enums = List(ActualEnum("TaskStatus", List("Open"), SourceLocation("shared/Task.scala", 1))),
      operations = List(remindOperation)
    )
    val first =
      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(workspace, ContractFixtures.loadedContract(contract), actual)
      )
    val second =
      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(workspace, ContractFixtures.loadedContract(contract), actual)
      )
    assert(first.exists(_.path.endsWith("MarcelContractPendingTemporalRules.scala")))
    assertEquals(second, Nil)
    ManagedComments.refresh(workspace, ContractFixtures.loadedContract(contract))
    val generated =
      Files.readString(workspace.resolve("shared/MarcelContractPendingTemporalRules.scala"))
    assert(generated.contains("marcel-pending: TemporalDueReminderContractPending"))
    assert(generated.contains("Temporal rule: Lembrar antes do prazo"))
    assert(generated.contains("Conditions"))
    assert(generated.contains("not"))
    assert(generated.contains("compared"))
    assert(generated.contains("status equals open"))
    assert(generated.contains(".minus("))
    assert(!generated.contains(".onlyWhile("))
    assert(!generated.contains("TaskDueSoon("))
    assert(generated.contains("import scala.concurrent.duration.DurationInt"))
    assert(generated.contains(".minus(30.minutes)"))
    // Scaffold the write-scope hop so emitted drafts fit the declared budget.
    assert(generated.contains(".withSystemWriteScope(AsyncWriteScope.none)"))
    assert(generated.contains("ASYNC_WRITE_SCOPE_DENIED"))
    // The generated past-time policy must match the approved contract.
    assert(generated.contains(".ifAlreadyPast(AlreadyPast.Skip)"), generated)

    val inspectedWorkspace = AppWorkspace.inspectedJvmAt(workspace).contract
    assertEquals(
      inspectedWorkspace.temporalRules.map(rule =>
        (rule.entityRef, rule.key, rule.anchor.toString, rule.offsetMillis, rule.registered)
      ),
      List(("Task", "due", "dueAt", -1_800_000L, false))
    )
    // The stub workspace declares no command, so the snapshot adds the app's.
    val inspected =
      inspectedWorkspace.copy(operations = remindOperation :: inspectedWorkspace.operations)
    assertEquals(
      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(workspace, ContractFixtures.loadedContract(contract), inspected)
      ),
      Nil
    )
    assertEquals(
      Files.readString(workspace.resolve("shared/MarcelContractPendingTemporalRules.scala")),
      generated
    )
  }

  test("findings group by facet, in the order validate lists the facets") {
    def command(id: String, ref: String): UseCase.Command =
      UseCase.Command(id, "Registrar", ref, effects = NonEmptyList.of(Effect.EmitEvent("Done")))
    val status = ContractEnum(
      "ticket-status",
      "Estado",
      "TicketStatus",
      "Estado do chamado.",
      NonEmptyList.of(
        EnumValue("open", "Aberto", "Open", "Aberto."),
        EnumValue("closed", "Fechado", "Closed", "Fechado.")
      )
    )
    val ticket = Entity(
      "ticket",
      " ",
      "Ticket",
      "Um chamado.",
      List(
        Field("status", "Estado", ValueShape.EnumRef("ticket-status")),
        Field("dueAt", "Prazo", ValueShape.DateTime)
      ),
      lifecycle = Some(
        Lifecycle(
          "status",
          "ticket-status",
          "open",
          List(Transition("close", NonEmptyList.of("open"), "closed", "CloseItCommand"))
        )
      ),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )
    val reminder = ContractTemporalRule(
      "ticket-due",
      " ",
      "Lembra no prazo.",
      NonEmptyList.of("first"),
      "ticket",
      "due",
      TemporalAnchor("dueAt"),
      AlreadyPast.FireNow,
      action = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("TicketDue", None)))
    )
    val untitledNote =
      Entity("note", " ", "Note", "Uma nota.", visibility = Visibility.Authenticated)
    val pagelessQuery = UseCase.ExternalQuery(
      "list-tickets",
      "Listar chamados",
      "ListTicketsQuery",
      description = Some("Lista os chamados."),
      result = ValueShape.Text()
    )
    val advisory = Rule(
      "first-rule",
      "Primeira regra",
      None,
      List("first"),
      RuleSeverity.Blocking,
      Enforcement.Advisory
    )
    val emptyDiagram = Diagram("flow", DiagramType.Flow, "Fluxo", None, Nil, " ")
    val first =
      command("first", "FirstCommand").copy(schedule = Some(ScheduleMechanism.TemporalRule))
    val document = ContractFixtures.initializedDocument.copy(
      model = ContractModel(List(ticket, untitledNote), List(status)),
      domains = List(
        Domain("main", None, None, List(first), List(advisory), List(emptyDiagram)),
        Domain(
          "main",
          None,
          None,
          List(
            pagelessQuery,
            command("second", "SecondCommand")
              .copy(schedule = Some(ScheduleMechanism.TemporalRule))
          ),
          Nil,
          Nil
        )
      ),
      temporalRules = List(reminder)
    )
    assertEquals(
      ContractFixtures.findingsOf(document),
      List(
        ContractCode.DuplicateDomainId -> "domains[1].id",
        ContractCode.TitleRequired -> "model.entities[0].title",
        ContractCode.TitleRequired -> "model.entities[1].title",
        ContractCode.TransitionRefMismatch -> "model.entities[0].lifecycle.transitions[0].ref",
        ContractCode.TemporalRuleTitleRequired -> "temporalRules[0].title",
        ContractCode.TemporalRuleDeclarationRequired -> "domains[1].cases[1].schedule",
        ContractCode.UseCaseDescriptionRecommended -> "domains[0].cases[0].description",
        ContractCode.UseCaseDescriptionRecommended -> "domains[1].cases[1].description",
        ContractCode.QueryWithoutPageEdge -> "domains[1].cases[0]",
        ContractCode.BlockingRuleNeedsEnforcement -> "domains[0].rules[0].enforcement",
        ContractCode.MermaidRequired -> "domains[0].diagrams[0].mermaid"
      )
    )
  }
