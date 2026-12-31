package marcel.cli.inspection

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

class SourceRootOwnershipSpec extends FunSuite:

  private val shared = SourceLocation("shared/Orders.scala", 3)
  private val jvmFile = SourceLocation("jvm/Handlers.scala", 7)
  private val jsFile = SourceLocation("js/pages/OrdersPage.scala", 11)

  private def product(ref: String, source: SourceLocation): ActualProduct =
    ActualProduct(ref, List(ActualField("total", "Long", "Long")), source)

  private def declaration(ref: String, source: SourceLocation): ActualDeclaration =
    ActualDeclaration(ref, s"app.$ref", DeclarationKind.CaseClass, source)

  private def temporalRule(source: SourceLocation): ActualTemporalRule =
    ActualTemporalRule(
      "Order",
      "due",
      TemporalAnchor("dueAt"),
      0L,
      AlreadyPast.FireNow,
      registered = true,
      source
    )

  private val entity =
    ActualEntity("Order", List(ActualField("number", "String", "String")), shared)
  private val operation = ActualOperation(
    "CreateOrderCommand",
    OperationKind.Command,
    List(ActualField("number", "String", "String")),
    None,
    SpecAccess.Declared(ActualAccess.Authenticated),
    None,
    shared,
    shared
  )

  private val everyFieldUnderJs = AppContractSnapshot(
    entities = List(entity.copy(source = jsFile)),
    enums = List(ActualEnum("Tab", List("Home"), jsFile)),
    operations = List(operation.copy(specSource = jsFile)),
    navigations = List(ActualNavigation("OrdersPage", "/orders", jsFile)),
    registrations = List(ActualRegistration("CreateOrderCommand", jsFile)),
    schemaEntities = List("Order"),
    schemaLabels = List(ActualSchemaLabel("Order", "orders")),
    products = List(product("Model", jsFile)),
    lifecycles = List(ActualLifecycle("Order", "status", "OrderStatus", "open", Nil, Nil, jsFile)),
    lifecycleIssues = List(
      ActualLifecycleIssue("Order", DriftCode.AmbiguousLifecycleDeclaration, "twice", jsFile)
    ),
    unreadableLifecycleDeclarations = List(
      UnreadableLifecycleDeclaration(
        "Order",
        "OrderStatus",
        "approve",
        UnreadableLifecycleReason.NameNotLiteral,
        jsFile
      )
    ),
    temporalRuleSets = List(ActualTemporalRuleSet("OrderRules", registered = true, jsFile)),
    temporalRules = List(temporalRule(jsFile)),
    temporalRuleIssues = List(ActualTemporalRuleIssue("not literal", jsFile)),
    writeConstraintSets =
      List(ActualWriteConstraintSet("OrderConstraints", registered = true, jsFile)),
    writeConstraints = List(
      ActualWriteConstraint(
        "rule",
        "CODE",
        "Order",
        List(ContractMutationVerb.Create),
        Nil,
        registered = true,
        jsFile
      )
    ),
    writeConstraintIssues = List(ActualWriteConstraintIssue("not literal", jsFile)),
    declarations = List(declaration("Model", jsFile)),
    handlers = List(
      ActualHandler("OrderHandler", "app.OrderHandler", Nil, jsFile, registered = true)
    ),
    pageWirings = List(ActualPageWiring("OrdersPage", source = jsFile)),
    builtCommandHandleRefs = List("CreateOrderCommand"),
    staticPageRoutes = List("/terms"),
    access = List(ActualAccessDeclaration.Unreadable(UnreadableAccess.NotDeclaredAccess, jsFile))
  )

  private def fieldSizes(snapshot: AppContractSnapshot): Map[String, Int] =
    snapshot.productElementNames
      .zip(snapshot.productIterator)
      .collect { case (name, values: List[?]) => name -> values.size }
      .toMap

  test("a source root contains exactly the files under its directory") {
    assert(SourceRoot.Shared.contains(shared))
    assert(SourceRoot.Js.contains(jsFile))
    assert(!SourceRoot.Js.contains(jvmFile))
    assert(!SourceRoot.Js.contains(SourceLocation("jsx/Page.scala", 1)))
    assert(!SourceRoot.Shared.contains(SourceLocation("test/shared/Spec.scala", 1)))
    assert(SourceRoot.Jvm.containsFile("jvm/services/Orders.scala"))
    assert(!SourceRoot.Jvm.containsFile("jvmx/Orders.scala"))
    assertEquals(SourceRoot.Js.subdirectory("widgets"), "js/widgets/")
  }

  test("the all-fields fixture fills every snapshot field, so no field goes untested") {
    val sizes = fieldSizes(everyFieldUnderJs)
    assertEquals(sizes.size, everyFieldUnderJs.productArity)
    assertEquals(sizes.filter((_, size) => size != 1), Map.empty[String, Int])
  }

  test("++ appends every field of the right snapshot after the left one") {
    val doubled = everyFieldUnderJs ++ everyFieldUnderJs
    assertEquals(fieldSizes(doubled).filter((_, size) => size != 2), Map.empty[String, Int])
    assertEquals(
      AppContractSnapshot(products = List(product("Summary", shared))) ++
        AppContractSnapshot(products = List(product("Model", jsFile))),
      AppContractSnapshot(products = List(product("Summary", shared), product("Model", jsFile)))
    )
    assertEquals(AppContractSnapshot() ++ everyFieldUnderJs, everyFieldUnderJs)
  }

  test("declaredUnder keeps every sourced field under the root and no unsourced one") {
    assertEquals(
      everyFieldUnderJs.declaredUnder(SourceRoot.Js),
      everyFieldUnderJs
        .copy(
          schemaEntities = Nil,
          schemaLabels = Nil,
          builtCommandHandleRefs = Nil,
          staticPageRoutes = Nil
        )
    )
    assertEquals(everyFieldUnderJs.declaredUnder(SourceRoot.Jvm), AppContractSnapshot())
    assertEquals(everyFieldUnderJs.declaredUnder(SourceRoot.Shared), AppContractSnapshot())
  }

  test("combine reads shared/ and jvm/ from jvm, js/ and route facts from Scala.js") {
    val handled = operation.copy(handler = Some(jvmFile))
    val sharedRoute = ActualNavigation("OrdersPage", "/orders", shared)
    val jvm = AppContractSnapshot(
      entities = List(entity),
      operations = List(handled),
      products = List(product("Summary", shared), product("ServerRow", jvmFile)),
      schemaEntities = List("Order")
    )
    val scalaJs = AppContractSnapshot(
      entities = List(entity.copy(fields = Nil)),
      operations = List(operation),
      products = List(product("Summary", shared), product("Model", jsFile)),
      schemaEntities = List("Order"),
      navigations = List(sharedRoute),
      pageWirings = List(ActualPageWiring("OrdersPage", source = jsFile)),
      builtCommandHandleRefs = List("CreateOrderCommand"),
      staticPageRoutes = List("/terms")
    )
    assertEquals(
      SourceRootOwnership.combine(jvm, scalaJs),
      jvm.copy(
        products = product("Model", jsFile) :: jvm.products,
        navigations = List(sharedRoute),
        pageWirings = List(ActualPageWiring("OrdersPage", source = jsFile)),
        builtCommandHandleRefs = List("CreateOrderCommand"),
        staticPageRoutes = List("/terms")
      )
    )
  }

  test("a js/ product never shadows the shared product of the same simple name") {
    val sharedItem =
      ActualProduct("TaskItem", List(ActualField("title", "String", "String")), shared)
    val pageItem =
      ActualProduct("TaskItem", List(ActualField("isOpen", "Boolean", "Boolean")), jsFile)
    val combined = SourceRootOwnership.combine(
      AppContractSnapshot(products = List(sharedItem)),
      AppContractSnapshot(products = List(sharedItem, pageItem))
    )
    assertEquals(
      combined.products.map(value => value.ref -> value).toMap,
      Map("TaskItem" -> sharedItem)
    )
  }

  test("every contract surface outside shared/ is reported at its own file") {
    val lifecycle = ActualLifecycle("Order", "status", "OrderStatus", "open", Nil, Nil, jsFile)
    val snapshot = AppContractSnapshot(
      entities = List(entity, entity.copy(ref = "Draft", source = jvmFile)),
      enums = List(ActualEnum("Tab", List("Home"), jsFile)),
      operations = List(operation, operation.copy(ref = "SyncCommand", specSource = jvmFile)),
      lifecycles = List(lifecycle),
      temporalRules = List(temporalRule(jvmFile)),
      products = List(product("Model", jsFile))
    )
    val issues = SourceRootOwnership.contractSurfacesOutsideShared(snapshot)
    assertEquals(
      issues.map(issue => (issue.code, issue.path, issue.message)),
      List(
        (
          InspectionCode.ContractSurfaceOutsideShared,
          "jvm/Handlers.scala",
          "entity Draft is declared in jvm/Handlers.scala, outside shared/"
        ),
        (
          InspectionCode.ContractSurfaceOutsideShared,
          "js/pages/OrdersPage.scala",
          "enum Tab is declared in js/pages/OrdersPage.scala, outside shared/"
        ),
        (
          InspectionCode.ContractSurfaceOutsideShared,
          "jvm/Handlers.scala",
          "operation SyncCommand is declared in jvm/Handlers.scala, outside shared/"
        ),
        (
          InspectionCode.ContractSurfaceOutsideShared,
          "js/pages/OrdersPage.scala",
          "lifecycle Order is declared in js/pages/OrdersPage.scala, outside shared/"
        ),
        (
          InspectionCode.ContractSurfaceOutsideShared,
          "jvm/Handlers.scala",
          "temporal rule Order.due is declared in jvm/Handlers.scala, outside shared/"
        )
      )
    )
    assert(issues.forall(issue => issue.source.exists(_.file == issue.path)), issues)
  }

  test("a shared/ file only one build compiled is reported once, naming what it hides") {
    val region = ActualEnum("Region", List("North"), SourceLocation("shared/Region.scala", 3))
    val summaries = SourceLocation("shared/Summaries.scala", 5)
    val sharedAgreement = AppContractSnapshot(
      entities = List(entity),
      declarations = List(declaration("Order", shared))
    )
    val jvm = sharedAgreement.copy(
      enums = List(region),
      declarations = sharedAgreement.declarations :+ declaration(
        "JvmHelper",
        SourceLocation("shared/H.scala", 1)
      )
    )
    val scalaJs = sharedAgreement.copy(
      operations = List(operation),
      enums = List(ActualEnum("Tab", List("Home"), jsFile)),
      declarations = sharedAgreement.declarations ++ List(
        declaration("CreateOrderCommand", shared),
        declaration("TaskSummary", summaries),
        declaration("Model", jsFile)
      )
    )
    val issues = SourceRootOwnership.sharedSourcesOnOnePlatform(jvm, scalaJs)
    assertEquals(
      issues.map(issue => (issue.code, issue.path, issue.message, issue.source)),
      List(
        (
          InspectionCode.SharedSourceOnOnePlatform,
          "shared/Region.scala",
          "shared/Region.scala is compiled only by the jvm build (it declares Region)",
          Some(region.source)
        ),
        (
          InspectionCode.SharedSourceOnOnePlatform,
          "shared/Orders.scala",
          "shared/Orders.scala is compiled only by the scala-js build " +
            "(it declares CreateOrderCommand)",
          Some(shared)
        ),
        (
          InspectionCode.SharedSourceOnOnePlatform,
          "shared/Summaries.scala",
          "shared/Summaries.scala is compiled only by the scala-js build " +
            "(it declares TaskSummary)",
          Some(summaries)
        )
      )
    )
    assertEquals(
      SourceRootOwnership.sharedSourcesOnOnePlatform(sharedAgreement, sharedAgreement),
      Nil
    )
  }

  test("a Scala.js-only file of top-level definitions is named by its members") {
    val formatting = SourceLocation("shared/Formatting.scala", 3)
    val packageObject = ActualDeclaration(
      "Formatting$package",
      "app.Formatting$package",
      DeclarationKind.Object,
      formatting,
      methods = List("formatMoney"),
      values = List("currency"),
      isTopLevel = true
    )
    val issues = SourceRootOwnership.sharedSourcesOnOnePlatform(
      AppContractSnapshot(),
      AppContractSnapshot(declarations = List(packageObject))
    )
    assertEquals(
      issues.map(_.message),
      List(
        "shared/Formatting.scala is compiled only by the scala-js build " +
          "(it declares currency, formatMoney)"
      )
    )
  }

  test("inspected answers the combined snapshot, or every misplaced surface instead") {
    val jvm = AppContractSnapshot(entities = List(entity))
    val scalaJs =
      AppContractSnapshot(entities = List(entity), products = List(product("Model", jsFile)))
    assertEquals(
      SourceRootOwnership.inspected(jvm, scalaJs),
      Right(SourceRootOwnership.combine(jvm, scalaJs))
    )
    val misplaced = scalaJs.copy(enums = List(ActualEnum("Tab", List("Home"), jsFile)))
    assertEquals(
      SourceRootOwnership.inspected(jvm, misplaced).left.map(_.toList.map(_.code)),
      Left(List(InspectionCode.ContractSurfaceOutsideShared))
    )
    assertEquals(
      SourceRootOwnership.inspected(jvm, AppContractSnapshot()).left.map(_.toList.map(_.code)),
      Left(List(InspectionCode.SharedSourceOnOnePlatform))
    )
  }
