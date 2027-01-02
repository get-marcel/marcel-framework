package marcel.cli.drift

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.Json
import io.circe.syntax.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

final class UseCaseDriftSpec extends FunSuite:

  test("uninitialized contract tolerates the fresh-app welcome navigation until initialized") {
    val source = SourceLocation("js/App.scala", 1)
    val welcome = AppContractSnapshot(
      navigations = List(ActualNavigation("HomePage", "/", source))
    )

    assertEquals(ContractDiff.compare(ContractFixtures.emptyContract, welcome), Nil)

    assert(
      ContractDiff
        .compare(ContractFixtures.loadedContract(ContractFixtures.initializedDocument), welcome)
        .exists(_.code == DriftCode.UnownedNavigationDeclaration)
    )
  }

  test("a static page satisfies the navigation with its address") {
    val landing = UseCase.Navigation("landing", "Landing", "LandingPage", "/")
    val contract = ContractFixtures.loadedContract(
      ContractFixtures.initializedDocument.copy(domains =
        List(Domain("main", None, None, List(landing), Nil, Nil))
      )
    )
    def codes(staticPageRoutes: String*): List[DiagnosticCode] =
      ContractDiff
        .compare(contract, AppContractSnapshot(staticPageRoutes = staticPageRoutes.toList))
        .map(_.code)
    assertEquals(codes("/", "/terms"), Nil)
    assertEquals(codes("/terms"), List(DriftCode.MissingNavigationDeclaration))
  }

  test("a live query drifts when its declaration, handler or contract case is missing") {
    val source = SourceLocation("shared/Queries.scala", 1)
    val openSlots =
      UseCase.LiveQuery("open-slots", "Open slots", "OpenSlotsQuery", ValueShape.Integer())
    val page = UseCase.Navigation("home", "Home", "HomePage", "/", uses = List("open-slots"))
    def contract(cases: UseCase*): Contract = ContractFixtures.loadedContract(
      ContractFixtures.initializedDocument.copy(domains =
        List(Domain("main", None, None, cases.toList, Nil, Nil))
      )
    )
    def operation(kind: OperationKind, handler: Option[SourceLocation]): ActualOperation =
      ActualOperation(
        "OpenSlotsQuery",
        kind,
        Nil,
        resultType = Some(ActualResultType("Long", "Long")),
        access = SpecAccess.Declared(ActualAccess.Authenticated),
        handler = handler,
        specSource = source,
        argumentSource = source
      )
    def codes(expected: Contract, operations: List[ActualOperation]): List[DiagnosticCode] =
      val actual = AppContractSnapshot(
        operations = operations,
        registrations =
          operations.filter(_.handler.nonEmpty).map(found => ActualRegistration(found.ref, source)),
        navigations = List(ActualNavigation("HomePage", "/", source))
      )
      ContractDiff.compare(expected, actual).map(_.code)
    val declared = contract(openSlots, page)
    val live = operation(OperationKind.LiveQuery, Some(source))

    assertEquals(codes(declared, List(live)), Nil)
    assertEquals(codes(declared, Nil), List(DriftCode.MissingOperationDeclaration))
    assertEquals(
      codes(declared, List(operation(OperationKind.LiveQuery, None))),
      List(DriftCode.MissingHandler, DriftCode.MissingRegistration)
    )
    assertEquals(
      codes(declared, List(operation(OperationKind.ExternalQuery, Some(source)))),
      List(DriftCode.OperationKindMismatch)
    )
    assertEquals(
      codes(contract(page.copy(uses = Nil)), List(live)),
      List(DriftCode.UnownedExposedOperation)
    )
  }

  test("a command that writes an argument to an existing row must decide what a conflict does") {
    val source = SourceLocation("shared/Commands.scala", 1)
    val limit = Field("limit", "Limit", ValueShape.Integer())
    val budget = Entity(
      id = "budget",
      title = "Budget",
      ref = "Budget",
      description = "A budget.",
      fields = List(limit, limit.copy(name = "spent")),
      visibility = Visibility.Authenticated
    )
    def codes(
        effects: NonEmptyList[Effect],
        argument: Argument = limit,
        isUndecided: Boolean = true,
        durability: Durability = Durability.Durable
    ): List[DiagnosticCode] =
      val command = UseCase.Command(
        "set-budget",
        "Set a budget",
        "SetBudgetCommand",
        effects,
        args = List(argument)
      )
      val contract = ContractFixtures.initializedDocument.copy(
        model = ContractModel(entities = List(budget.copy(durability = durability))),
        domains = List(Domain("main", None, None, List(command), Nil, Nil))
      )
      val operation = ActualOperation(
        command.ref,
        OperationKind.Command,
        List(ActualField(argument.name, "Int", "Int")),
        None,
        SpecAccess.Declared(ActualAccess.Authenticated),
        Some(source),
        source,
        source,
        isConflictUndecided = isUndecided
      )
      val actual = AppContractSnapshot(
        operations = List(operation),
        registrations = List(ActualRegistration(command.ref, source))
      )
      UseCaseDrift
        .diagnostics(ContractFixtures.loadedContract(contract), actual)
        .map(_.code)
        .filter(_ == DriftCode.MissingConflictDecision)
    val createOrUpdate = NonEmptyList.of(Effect.Create("budget"), Effect.Update("budget"))
    val missing = List(DriftCode.MissingConflictDecision)
    assertEquals(codes(createOrUpdate), missing)
    assertEquals(codes(createOrUpdate, isUndecided = false), Nil)
    assertEquals(codes(createOrUpdate, durability = Durability.Ephemeral), Nil)
    assertEquals(codes(NonEmptyList.one(Effect.Create("budget"))), Nil)
    assertEquals(codes(createOrUpdate, limit.copy(name = "amount")), Nil)
    assertEquals(codes(NonEmptyList.one(Effect.Update("budget", List("limit")))), missing)
    assertEquals(codes(NonEmptyList.one(Effect.Update("budget", List("spent")))), Nil)
    val patch = PatchArgument(
      "edit",
      "Edit",
      PatchOf("budget", "BudgetLimit", NonEmptyList.one("limit"))
    )
    assertEquals(codes(NonEmptyList.one(Effect.Update("budget")), patch), missing)
    assertEquals(codes(NonEmptyList.one(Effect.Update("budget")), patch, isUndecided = false), Nil)
  }

  test("a coder's own DTO name for an object result raises no diagnostic") {
    val query = UseCase.ExternalQuery(
      "order-summary",
      "Resumo do pedido",
      "OrderSummaryQuery",
      result = ValueShape.ObjectOf(List(Field("total", "Total", ValueShape.Integer())))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(query), Nil, Nil))
    )
    val source = SourceLocation("shared/Queries.scala", 1)
    def snapshot(product: ActualProduct): AppContractSnapshot = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "OrderSummaryQuery",
          OperationKind.ExternalQuery,
          Nil,
          resultType = Some(ActualResultType("OrderSummary", "OrderSummary")),
          access = SpecAccess.Declared(ActualAccess.Authenticated),
          handler = Some(source),
          specSource = source,
          argumentSource = source
        )
      ),
      registrations = List(ActualRegistration("OrderSummaryQuery", source)),
      products = List(product)
    )
    val matching =
      snapshot(ActualProduct("OrderSummary", List(ActualField("total", "Long", "Long")), source))
    assertEquals(ContractDiff.compare(ContractFixtures.loadedContract(contract), matching), Nil)

    val divergent =
      snapshot(ActualProduct("OrderSummary", List(ActualField("amount", "Long", "Long")), source))
    val mismatch = ContractDiff
      .compare(ContractFixtures.loadedContract(contract), divergent)
      .find(_.code == DriftCode.QueryResultTypeMismatch)
      .getOrElse(fail("expected QUERY_RESULT_TYPE_MISMATCH"))
    assert(mismatch.message.contains("missing 'total'"), mismatch.message)
    assert(mismatch.message.contains("unexpected 'amount'"), mismatch.message)

    val wrongType =
      snapshot(
        ActualProduct("OrderSummary", List(ActualField("total", "String", "String")), source)
      )
    val typeMismatch = ContractDiff
      .compare(ContractFixtures.loadedContract(contract), wrongType)
      .find(_.code == DriftCode.QueryResultTypeMismatch)
      .getOrElse(fail("expected QUERY_RESULT_TYPE_MISMATCH"))
    assert(
      typeMismatch.message.contains("total: expected Long, found String"),
      typeMismatch.message
    )
  }

  test("an argument drift points at the arguments class, not at the spec object") {
    val specSource = SourceLocation("shared/Specs.scala", 9)
    val argumentSource = SourceLocation("shared/Commands.scala", 3)
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      args = List(Field("number", "Número", ValueShape.Text())),
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    val actual = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "CreateOrderCommand",
          OperationKind.Command,
          List(ActualField("number", "Long", "Long")),
          None,
          SpecAccess.Uninspectable,
          None,
          specSource,
          argumentSource
        )
      )
    )
    val mismatches = ContractDiff
      .compare(ContractFixtures.loadedContract(contract), actual)
      .filter(_.code == DriftCode.ParameterTypeMismatch)
    assertEquals(mismatches.map(_.source), List(Some(argumentSource)))
  }

  test("semantic diff checks operation access and kind") {
    val source = SourceLocation("shared/App.scala", 1)
    val command = UseCase.Command(
      "create-order",
      "Criar pedido",
      "CreateOrderCommand",
      args = List(Field("number", "Número", ValueShape.Text())),
      access = Access.Public,
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    val contract = ContractFixtures.initializedDocument.copy(
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    val actual = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "CreateOrderCommand",
          OperationKind.Command,
          List(ActualField("number", "String", "String")),
          None,
          SpecAccess.Declared(ActualAccess.Public),
          Some(source),
          source,
          source
        )
      ),
      registrations = List(ActualRegistration("CreateOrderCommand", source))
    )
    assertEquals(ContractDiff.compare(ContractFixtures.loadedContract(contract), actual), Nil)
    val drifted = actual.copy(operations =
      actual.operations.map(_.copy(access = SpecAccess.Declared(ActualAccess.Authenticated)))
    )
    assertEquals(
      ContractDiff.compare(ContractFixtures.loadedContract(contract), drifted).map(_.code),
      List(DriftCode.AccessMismatch)
    )

    val asQuery =
      actual.copy(operations = actual.operations.map(_.copy(kind = OperationKind.ExternalQuery)))
    assertEquals(
      ContractDiff
        .compare(ContractFixtures.loadedContract(contract), asQuery)
        .collect {
          case issue if issue.code == DriftCode.OperationKindMismatch =>
            (issue.path.endsWith(".type"), issue.expected, issue.actual)
        },
      List((true, Some("command".asJson), Some("external-query".asJson)))
    )
  }

  test("an owner command matches the custom rule the app writes, and nothing else") {
    val source = SourceLocation("shared/App.scala", 1)
    val ownerCancel =
      ContractFixtures.clientCancel.copy(access = Access.Owner("appointmentId", "appointment"))
    val contract = ContractFixtures.loadedContract(
      ContractFixtures.valid.copy(domains =
        List(Domain("booking", None, None, List(ownerCancel), Nil, Nil))
      )
    )
    def accessFindings(access: ActualAccess): List[(DiagnosticCode, Option[Json])] =
      val operation = ActualOperation(
        "ClientCancelCommand",
        OperationKind.Command,
        List(ActualField("appointmentId", "RefTo[Appointment]", "RefTo[Appointment]")),
        None,
        SpecAccess.Declared(access),
        Some(source),
        source,
        source
      )
      UseCaseDrift
        .diagnostics(contract, AppContractSnapshot(operations = List(operation)))
        .filter(_.code == DriftCode.AccessMismatch)
        .map(issue => (issue.code, issue.actual))

    assertEquals(accessFindings(ActualAccess.Custom), Nil)
    assertEquals(
      accessFindings(ActualAccess.Authenticated),
      List((DriftCode.AccessMismatch, Some(Json.obj("kind" -> "authenticated".asJson))))
    )
  }

  test("two roles sharing one scope expect it once, and a mismatch carries only kind facts") {
    val source = SourceLocation("shared/App.scala", 1)
    val command = UseCase.Command(
      "approve-order",
      "Aprovar pedido",
      "ApproveOrderCommand",
      access = Access.Scoped(NonEmptyList.of("staff", "lead"), ScopeMode.Any),
      effects = NonEmptyList.one(Effect.EmitEvent("Approved"))
    )
    val roles = List(
      Role("staff", "Equipe", "staff", "Atende pedidos."),
      Role("lead", "Líder", "staff", "Lidera a equipe.")
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = ContractModel(roles = roles),
      domains = List(Domain("main", None, None, List(command), Nil, Nil))
    )
    def withAccess(access: ActualAccess): AppContractSnapshot = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "ApproveOrderCommand",
          OperationKind.Command,
          Nil,
          None,
          SpecAccess.Declared(access),
          Some(source),
          source,
          source
        )
      ),
      registrations = List(ActualRegistration("ApproveOrderCommand", source))
    )
    val oneScope = withAccess(ActualAccess.Scoped(NonEmptySet.of("staff"), ScopeMode.All))
    assertEquals(ContractDiff.compare(ContractFixtures.loadedContract(contract), oneScope), Nil)
    val authenticated = withAccess(ActualAccess.Authenticated)
    assertEquals(
      ContractDiff
        .compare(ContractFixtures.loadedContract(contract), authenticated)
        .map(issue => (issue.code, issue.expected, issue.actual)),
      List(
        (
          DriftCode.AccessMismatch,
          Some(
            Json.obj(
              "kind" -> "scoped".asJson,
              "scopes" -> List("staff").asJson,
              "mode" -> "all".asJson
            )
          ),
          Some(Json.obj("kind" -> "authenticated".asJson))
        )
      )
    )
  }
