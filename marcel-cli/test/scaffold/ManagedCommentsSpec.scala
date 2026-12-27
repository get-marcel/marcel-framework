package marcel.cli.scaffold

import cats.data.NonEmptyList
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

/** Pins managed block rendering and byte-identical refresh behavior. */
class ManagedCommentsSpec extends FunSuite:

  private val orderStatus = ContractEnum(
    "order-status",
    "Situação do pedido",
    "OrderStatus",
    "Em que ponto do fluxo o pedido está.",
    NonEmptyList.of(
      EnumValue("open", "Aberto", "Open", "Pedido registrado."),
      EnumValue("paid", "Pago", "Paid", "Pagamento confirmado.")
    )
  )

  private val order = Entity(
    "order",
    "Pedido",
    "Order",
    "Compra feita pelo cliente.",
    List(
      Field("number", "Número", ValueShape.Text(minLength = Some(1))),
      Field("dueAt", "Vence em", ValueShape.DateTime),
      Field("status", "Situação", ValueShape.EnumRef("order-status"))
    ),
    visibility = Visibility.Authenticated
  )

  private val validOrder = Rule(
    "valid-order",
    "Pedido válido",
    Some("O pedido deve ter ao menos um item."),
    List("create-order"),
    RuleSeverity.Warning,
    Enforcement.Advisory
  )

  private val dueReminder = ContractTemporalRule(
    "due-reminder",
    "Lembrar antes do prazo",
    "Avisa o cliente meia hora antes do vencimento.",
    NonEmptyList.of("create-order"),
    "order",
    "due-reminder",
    TemporalAnchor("dueAt"),
    AlreadyPast.FireNow,
    TemporalOffset
      .Shifted(TemporalDirection.Before, ContractFixtures.span(30, TemporalUnit.Minutes)),
    List(TemporalCondition("status", TemporalConditionOperator.Equals, "open")),
    TemporalAction.Emit(NonEmptyList.of(TemporalEmission("OrderDueSoon")))
  )

  private val createOrder = UseCase.Command(
    "create-order",
    "Criar pedido",
    "CreateOrderCommand",
    description = Some("Registra um pedido novo."),
    precondition = Some("O cliente precisa estar identificado."),
    postcondition = Some("O pedido existe com situação aberta."),
    args = List(Field("number", "Número", ValueShape.Text(minLength = Some(1)))),
    effects = NonEmptyList.of(Effect.Create("order"), Effect.EmitEvent("OrderCreated")),
    rules = List("valid-order"),
    schedule = Some(ScheduleMechanism.TemporalRule)
  )

  private val viewOrders = UseCase.Navigation(
    "view-orders",
    "Ver pedidos",
    "ViewOrdersPage",
    description = Some("Lista os pedidos do cliente."),
    access = Access.Public,
    shows = List("order"),
    triggers = List("create-order"),
    uses = List("list-orders"),
    route = "/pedidos"
  )

  private val listOrders = UseCase.ExternalQuery(
    "list-orders",
    "Listar pedidos",
    "ListOrdersQuery",
    result = ValueShape.ListOf(ValueShape.Reference("order"))
  )

  private def documentOf(
      entities: List[Entity] = Nil,
      enums: List[ContractEnum] = Nil,
      cases: List[UseCase] = Nil,
      rules: List[Rule] = Nil,
      temporalRules: List[ContractTemporalRule] = Nil
  ): ContractDocument =
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = entities, enums = enums),
      domains = List(Domain("main", None, None, cases, rules, Nil)),
      temporalRules = temporalRules
    )

  private val richDocument = documentOf(
    entities = List(order),
    enums = List(orderStatus),
    cases = List(createOrder, viewOrders, listOrders),
    rules = List(validOrder),
    temporalRules = List(dueReminder)
  )

  private def workspace(name: String): WorkspaceLayout = WorkspaceLayout(
    Files.createTempDirectory(name)
  )

  private def sourcesUnder(root: WorkspaceLayout): Map[String, String] =
    List("shared", "jvm", "js", "test", "test-js")
      .map(root.resolve)
      .filter(Files.isDirectory(_))
      .flatMap { directory =>
        val stream = Files.walk(directory)
        try
          stream.toArray
            .map(_.asInstanceOf[Path])
            .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
            .toList
        finally stream.close()
      }
      .map(path => root.relativePath(path) -> Files.readString(path, StandardCharsets.UTF_8))
      .toMap

  /** Compare scaffold output with refresh of the same contract. */
  private def assertScaffoldSurvivesRefresh(
      name: String,
      document: ContractDocument
  ): WorkspaceLayout =
    val root = workspace(name)
    val scaffolded =
      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(
          root,
          ContractFixtures.loadedContract(document),
          AppContractSnapshot()
        )
      )
    assert(scaffolded.nonEmpty, "the fixture scaffolded nothing, so it pins nothing")
    val afterScaffold = sourcesUnder(root)
    val refreshed = ManagedComments.refresh(root, ContractFixtures.loadedContract(document))
    assertEquals(refreshed, Nil, "refresh rewrote a file the scaffolder had just written")
    assertEquals(sourcesUnder(root), afterScaffold)
    root

  private def scaffoldedSource(root: WorkspaceLayout, relative: String): String =
    Files.readString(root.resolve(relative), StandardCharsets.UTF_8)

  test("entityBlock renders title then definition between the markers") {
    assertEquals(
      ManagedComments.entityBlock(order),
      """// marcel-contract:start Order
// Generated from .studio/app-contract.json; local edits will be replaced.
// Entity: Pedido
// Definition: Compra feita pelo cliente.
// marcel-contract:end"""
    )
  }

  test("enumBlock renders title, definition and the value titles in declaration order") {
    assertEquals(
      ManagedComments.enumBlock(orderStatus),
      """// marcel-contract:start OrderStatus
// Generated from .studio/app-contract.json; local edits will be replaced.
// Enumeration: Situação do pedido
// Definition: Em que ponto do fluxo o pedido está.
// States/values: Aberto, Pago
// marcel-contract:end"""
    )
  }

  test("useCaseBlock omits every section the use case has nothing for") {
    val bare =
      UseCase.ExternalQuery("count-orders", "Contar pedidos", "CountOrdersQuery", ValueShape.Bool)
    assertEquals(
      ManagedComments
        .useCaseBlock(bare, ContractFixtures.loadedContract(documentOf(cases = List(bare)))),
      """// marcel-contract:start CountOrdersQuery
// Generated from .studio/app-contract.json; local edits will be replaced.
// Use case: Contar pedidos
// marcel-contract:end"""
    )
  }

  test("useCaseBlock renders every section a rich use case has, in a fixed order") {
    // Verify rich contract fields survive first-time scaffolding.
    assertEquals(
      ManagedComments.useCaseBlock(createOrder, ContractFixtures.loadedContract(richDocument)),
      """// marcel-contract:start CreateOrderCommand
// Generated from .studio/app-contract.json; local edits will be replaced.
// Use case: Criar pedido
// Intent: Registra um pedido novo.
// Precondition: O cliente precisa estar identificado.
// Result: O pedido existe com situação aberta.
// Schedule: declarative temporal rule
// Temporal rules: Lembrar antes do prazo — Avisa o cliente meia hora antes do vencimento.
// Temporal structure: order.dueAt, key due-reminder, 30 minutes before
// Temporal conditions (context, not compared): status equals open
// Temporal events (context, not compared): OrderDueSoon
// Effects: creates pedido, emits OrderCreated
// Rules: Pedido válido — O pedido deve ter ao menos um item.
// marcel-contract:end"""
    )
  }

  test("useCaseBlock renders a page's shows, triggers and uses") {
    assertEquals(
      ManagedComments.useCaseBlock(viewOrders, ContractFixtures.loadedContract(richDocument)),
      """// marcel-contract:start ViewOrdersPage
// Generated from .studio/app-contract.json; local edits will be replaced.
// Use case: Ver pedidos
// Intent: Lista os pedidos do cliente.
// Shows: Pedido
// Triggers: Criar pedido
// Uses: Listar pedidos
// marcel-contract:end"""
    )
  }

  test("useCaseBlock lists a page's live queries on its uses line") {
    val openOrders =
      UseCase.LiveQuery(
        "count-open-orders",
        "Contar pedidos abertos",
        "CountOpenOrdersQuery",
        ValueShape.Integer()
      )
    val page = viewOrders.copy(
      description = None,
      shows = Nil,
      triggers = Nil,
      uses = List("list-orders", "count-open-orders")
    )
    val document = documentOf(
      entities = List(order),
      enums = List(orderStatus),
      cases = List(page, listOrders, openOrders)
    )
    assertEquals(
      ManagedComments.useCaseBlock(page, ContractFixtures.loadedContract(document)),
      """// marcel-contract:start ViewOrdersPage
// Generated from .studio/app-contract.json; local edits will be replaced.
// Use case: Ver pedidos
// Uses: Listar pedidos, Contar pedidos abertos
// marcel-contract:end"""
    )
  }

  test("temporalRuleBlock renders structure, conditions and events under its declaration ref") {
    assertEquals(
      ManagedComments.temporalRuleBlock(dueReminder),
      """// marcel-contract:start TemporalDueReminderContractPending
// Generated from .studio/app-contract.json; local edits will be replaced.
// Temporal rule: Lembrar antes do prazo
// Intent: Avisa o cliente meia hora antes do vencimento.
// Structure: order.dueAt, key due-reminder, 30 minutes before
// Conditions (context, not compared): status equals open
// Events (context, not compared): OrderDueSoon
// marcel-contract:end"""
    )
  }

  test("temporalRuleBlock omits conditions when the rule declares none") {
    val bare = dueReminder.copy(conditions = Nil, offset = TemporalOffset.At)
    assertEquals(
      ManagedComments.temporalRuleBlock(bare),
      """// marcel-contract:start TemporalDueReminderContractPending
// Generated from .studio/app-contract.json; local edits will be replaced.
// Temporal rule: Lembrar antes do prazo
// Intent: Avisa o cliente meia hora antes do vencimento.
// Structure: order.dueAt, key due-reminder, at
// Events (context, not compared): OrderDueSoon
// marcel-contract:end"""
    )
  }

  test("temporalRuleBlock counts a one-unit offset in the singular") {
    val oneDayAfter = dueReminder.copy(
      conditions = Nil,
      offset = TemporalOffset
        .Shifted(TemporalDirection.After, ContractFixtures.span(1, TemporalUnit.Days))
    )
    assert(
      ManagedComments
        .temporalRuleBlock(oneDayAfter)
        .contains("// Structure: order.dueAt, key due-reminder, 1 day after\n")
    )
  }

  test("temporalDeclarationRef is the name the scaffolder gives the rule's val") {
    assertEquals(
      ManagedComments.temporalDeclarationRef(dueReminder),
      "TemporalDueReminderContractPending"
    )
  }

  test("long ContractText wraps at 100 characters per comment line and never mid-word") {
    val long = List.fill(40)("palavra").mkString(" ")
    val block = ManagedComments.entityBlock(order.copy(description = long))
    val body = block.linesIterator.toList.drop(2).dropRight(1).map(_.stripPrefix("// "))
    assert(body.sizeIs > 2, "the fixture is meant to be long enough to wrap")
    body.foreach(line => assert(line.length <= 100, s"line too long (${line.length}): $line"))
    assertEquals(body.mkString(" "), s"Entity: Pedido Definition: $long")
  }

  test("an embedded newline is folded into the wrapped text instead of breaking the comment") {
    // Escape newlines so managed blocks remain line-based comments.
    val block = ManagedComments.entityBlock(order.copy(description = "Primeira.\nSegunda."))
    block.linesIterator.foreach(line => assert(line.startsWith("//"), s"non-comment line: $line"))
    assert(block.contains("// Definition: Primeira. Segunda."))
  }

  test("block lines carry no indentation of their own, marker lines included") {
    val block =
      ManagedComments.useCaseBlock(createOrder, ContractFixtures.loadedContract(richDocument))
    block.linesIterator.foreach(line =>
      assertEquals(line, line.stripLeading(), "a managed line must start at column zero")
    )
    assert(block.startsWith("// marcel-contract:start CreateOrderCommand\n"))
    assert(block.endsWith("\n// marcel-contract:end"))
  }

  test("refresh puts a block at column zero above an indented declaration") {
    val root = workspace("marcel-managed-indent")
    val source = root.resolve("shared/Nested.scala")
    Files.createDirectories(source.getParent)
    Files.writeString(source, "object Wrapper:\n  case class Order()\n")
    val changes = ManagedComments.refresh(
      root,
      ContractFixtures.loadedContract(
        documentOf(entities = List(order), enums = List(orderStatus))
      )
    )
    assertEquals(changes.map(_.path), List("shared/Nested.scala"))
    assertEquals(
      Files.readString(source, StandardCharsets.UTF_8),
      s"object Wrapper:\n${ManagedComments.entityBlock(order)}\n  case class Order()\n"
    )
  }

  test("staleDiagnostics reports a stale block once and leaves the file untouched") {
    val root = workspace("marcel-managed-stale")
    val source = root.resolve("shared/Order.scala")
    Files.createDirectories(source.getParent)
    val before = "case class Order()\n"
    Files.writeString(source, before)
    val document = documentOf(entities = List(order), enums = List(orderStatus))
    assertEquals(
      ManagedComments
        .staleDiagnostics(root, ContractFixtures.loadedContract(document))
        .map(issue => issue.code -> issue.path),
      List(DriftCode.ManagedCommentsOutOfSync -> "shared/Order.scala")
    )
    assertEquals(Files.readString(source, StandardCharsets.UTF_8), before)
    assertEquals(
      ManagedComments.refresh(root, ContractFixtures.loadedContract(document)).map(_.path),
      List("shared/Order.scala")
    )
    assertEquals(
      ManagedComments.staleDiagnostics(root, ContractFixtures.loadedContract(document)),
      Nil
    )
  }

  test("verify accepts a managed block generated from the legacy AppContract path") {
    val root = workspace("marcel-managed-legacy-header")
    val source = root.resolve("shared/Order.scala")
    Files.createDirectories(source.getParent)
    val legacyBlock = ManagedComments
      .entityBlock(order)
      .replace(WorkspaceLayout.AppContractFile, WorkspaceLayout.LegacyAppContractFile)
    Files.writeString(source, s"$legacyBlock\ncase class Order()\n")
    val contract = ContractFixtures.loadedContract(
      documentOf(entities = List(order), enums = List(orderStatus))
    )

    assertEquals(ManagedComments.staleDiagnostics(root, contract), Nil)
    assertEquals(ManagedComments.refresh(root, contract).map(_.path), List("shared/Order.scala"))
    assert(Files.readString(source).contains(WorkspaceLayout.AppContractFile))
  }

  test("entity: the scaffolded block survives a refresh byte for byte") {
    val document = documentOf(entities = List(order), enums = List(orderStatus))
    val root = assertScaffoldSurvivesRefresh("marcel-managed-entity", document)
    assert(
      scaffoldedSource(root, "shared/MarcelContractPending.scala")
        .contains(ManagedComments.entityBlock(order))
    )
  }

  test("entity with annotations: the block sits below them, where refresh puts it back") {
    // Keep the managed block below annotations for stable refresh placement.
    val annotated = order.copy(
      fields = order.fields :+ Field("ownerId", "Dono", ValueShape.Reference("user")),
      boundedness = Boundedness.Unbounded,
      ownership = Some(Ownership("ownerId")),
      unique = List(UniqueConstraint(NonEmptyList.of("number")))
    )
    val document = documentOf(entities = List(annotated), enums = List(orderStatus))
    val root = assertScaffoldSurvivesRefresh("marcel-managed-entity-annotated", document)
    val shared = scaffoldedSource(root, "shared/MarcelContractPending.scala")
    assert(shared.contains(s"${ManagedComments.entityBlock(annotated)}\ncase class Order("))
  }

  test("enum: the scaffolded block survives a refresh byte for byte") {
    val document = documentOf(enums = List(orderStatus))
    val root = assertScaffoldSurvivesRefresh("marcel-managed-enum", document)
    assert(
      scaffoldedSource(root, "shared/MarcelContractPending.scala")
        .contains(ManagedComments.enumBlock(orderStatus))
    )
  }

  test("use case: the scaffolded command block survives a refresh byte for byte") {
    val root = assertScaffoldSurvivesRefresh("marcel-managed-usecase", richDocument)
    val shared = scaffoldedSource(root, "shared/MarcelContractPending.scala")
    assert(
      shared.contains(
        ManagedComments.useCaseBlock(createOrder, ContractFixtures.loadedContract(richDocument))
      )
    )
    assert(shared.contains("// Effects: creates pedido, emits OrderCreated"))
  }

  test("navigation page: the scaffolded block survives a refresh byte for byte") {
    val root = assertScaffoldSurvivesRefresh("marcel-managed-page", richDocument)
    val page = scaffoldedSource(root, "js/pages/MarcelContractPendingPages.scala")
    assert(
      page.contains(
        s"${ManagedComments.useCaseBlock(viewOrders, ContractFixtures.loadedContract(richDocument))}\nobject ViewOrdersPage:"
      )
    )
    // Keep the route note above the managed block for refresh anchoring.
    assert(
      page.contains(
        "// Contract route to wire in shared/AppPaths.scala and js/AppRoutes.scala: /pedidos."
      )
    )
  }

  test("temporal rule: the scaffolded block survives a refresh byte for byte") {
    val root = assertScaffoldSurvivesRefresh("marcel-managed-temporal", richDocument)
    val temporal = scaffoldedSource(root, "shared/MarcelContractPendingTemporalRules.scala")
    assert(temporal.contains(ManagedComments.temporalRuleBlock(dueReminder)))
    assert(temporal.contains("// marcel-pending: TemporalDueReminderContractPending"))
  }

  test("a second refresh over a refreshed workspace is a no-op too") {
    val root = assertScaffoldSurvivesRefresh("marcel-managed-idempotent", richDocument)
    assertEquals(
      ManagedComments.refresh(root, ContractFixtures.loadedContract(richDocument)),
      Nil
    )
  }
