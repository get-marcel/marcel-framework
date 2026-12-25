package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.inspection.inventory.*
import marcel.cli.report.SourceLocation
import munit.FunSuite

class SourceEditSpec extends FunSuite:
  private def edited(result: Either[ScaffoldEditFailure, String]): String =
    result.fold(failure => fail(s"edit failed: $failure"), identity)

  test("insertBeforeSchema keeps the comment block above Schema attached to it") {
    val source =
      "package app\n\ncase class Other()\n\n// Schema note.\n// Second line.\ncase class Schema()\n"
    assertEquals(
      edited(SourceEdit.insertBeforeSchema(source, "enum Status derives EnumCodec:\n  case A")),
      "package app\n\ncase class Other()\n\nenum Status derives EnumCodec:\n  case A\n\n" +
        "// Schema note.\n// Second line.\ncase class Schema()\n"
    )
  }

  test("insertBeforeSchema ignores a Schema spelled only inside a comment or string") {
    val source = "package app\n\n// case class Schema()\nval note = \"type Schema = (a: A)\"\n"
    assertEquals(
      SourceEdit.insertBeforeSchema(source, "enum Status"),
      Left(ScaffoldEditFailure.AnchorNotFound(ScaffoldAnchor.SchemaDeclaration))
    )
  }

  test("addSchemaEntity fills an empty case class and keeps a derives clause") {
    assertEquals(
      edited(SourceEdit.addSchemaEntity("case class Schema()\n", "orders", "Order")),
      "case class Schema(orders: Order)\n"
    )
    assertEquals(
      edited(
        SourceEdit.addSchemaEntity(
          "case class Schema(existing: Existing) derives SchemaCodec\n",
          "orders",
          "Order"
        )
      ),
      "case class Schema(existing: Existing, orders: Order) derives SchemaCodec\n"
    )
  }

  test("insertBeforeSchema keeps a scaladoc attached and adds no leading blank lines") {
    assertEquals(
      edited(
        SourceEdit.insertBeforeSchema("/** All entities. */\ncase class Schema()\n", "enum A")
      ),
      "enum A\n\n/** All entities. */\ncase class Schema()\n"
    )
  }

  test("insertBeforeSchema never lands inside a block comment") {
    val withBlankLine = "package app\n\n/* Notes\n\n - keep users first\n*/\ncase class Schema()\n"
    assertEquals(
      edited(SourceEdit.insertBeforeSchema(withBlankLine, "enum E")),
      "package app\n\nenum E\n\n/* Notes\n\n - keep users first\n*/\ncase class Schema()\n"
    )
    val afterCode = "package app\n\nval x = 1 /* trailing\n\n note */\ncase class Schema()\n"
    assertEquals(
      edited(SourceEdit.insertBeforeSchema(afterCode, "enum E")),
      "package app\n\nval x = 1 /* trailing\n\n note */\n\nenum E\n\ncase class Schema()\n"
    )
  }

  test("insertBeforeSchema rejects a Schema nested in an object or package block") {
    List(
      "object Model:\n  case class Schema()\n",
      "package app:\n  case class Schema()\n"
    ).foreach(source =>
      SourceEdit.insertBeforeSchema(source, "enum A") match
        case Left(ScaffoldEditFailure.UnsupportedShape(ScaffoldAnchor.SchemaDeclaration, _)) => ()
        case other => fail(s"expected UnsupportedShape for $source, got $other")
    )
  }

  test("addSchemaEntity keeps the comments of an empty Schema") {
    assertEquals(
      edited(
        SourceEdit.addSchemaEntity("case class Schema(\n  // entities\n)\n", "orders", "Order")
      ),
      "case class Schema(\n  // entities\n  orders: Order\n)\n"
    )
  }

  test("addSchemaEntity extends a named tuple Schema") {
    assertEquals(
      edited(SourceEdit.addSchemaEntity("type Schema = (a: A, b: B)\n", "orders", "Order")),
      "type Schema = (a: A, b: B, orders: Order)\n"
    )
  }

  test("addSchemaEntity rejects a Schema alias it cannot extend") {
    assertEquals(
      SourceEdit.addSchemaEntity("type Schema = AppSchema\n", "orders", "Order"),
      Left(
        ScaffoldEditFailure.UnsupportedShape(ScaffoldAnchor.SchemaDeclaration, "AppSchema")
      )
    )
  }

  test("addHandlerTypes renders and extends valid handler tuples") {
    val empty =
      "object AppMain extends MarcelApp[Schema, AuthContext, CommandPorts, Ports, EmptyTuple]:\n  val name = 1\n"
    val singleton = edited(SourceEdit.addHandlerTypes(empty, List("CreateOrderHandler")))
    assert(
      singleton.contains(
        "MarcelApp[Schema, AuthContext, CommandPorts, Ports, Tuple1[CreateOrderHandler.type]]"
      ),
      singleton
    )
    val extended = edited(SourceEdit.addHandlerTypes(singleton, List("UpdateOrderHandler")))
    assert(extended.contains("(CreateOrderHandler.type, UpdateOrderHandler.type)"), extended)
  }

  test("addHandlerTypes appends to a multi-line tuple in place, past a trailing comment") {
    val source = """object AppMain extends MarcelApp[Schema, AuthContext, CommandPorts, Ports, (
    CreateOrderHandler.type,
    UpdateOrderHandler.type // order edits
  )]:
  val name = 1
"""
    assertEquals(
      edited(SourceEdit.addHandlerTypes(source, List("DeleteOrderHandler"))),
      """object AppMain extends MarcelApp[Schema, AuthContext, CommandPorts, Ports, (
    CreateOrderHandler.type,
    UpdateOrderHandler.type, DeleteOrderHandler.type // order edits
  )]:
  val name = 1
"""
    )
  }

  test("addHandlerTypes respells a commented one-handler tuple and keeps its layout") {
    val source = """object AppMain extends MarcelApp[
  Schema,
  Tuple1[CreateOrderHandler.type] // orders
]:
  val name = 1
"""
    assertEquals(
      edited(SourceEdit.addHandlerTypes(source, List("UpdateOrderHandler"))),
      """object AppMain extends MarcelApp[
  Schema,
  (CreateOrderHandler.type, UpdateOrderHandler.type) // orders
]:
  val name = 1
"""
    )
  }

  test("addHandlerTypes is not misled by brackets inside comments") {
    val source = """object AppMain extends MarcelApp[
  Schema,
  // handlers (see docs)
  (
    CreateOrderHandler.type, // edits come later)]
    UpdateOrderHandler.type
  )
]:
  val name = 1
"""
    assertEquals(
      edited(SourceEdit.addHandlerTypes(source, List("DeleteOrderHandler"))),
      """object AppMain extends MarcelApp[
  Schema,
  // handlers (see docs)
  (
    CreateOrderHandler.type, // edits come later)]
    UpdateOrderHandler.type, DeleteOrderHandler.type
  )
]:
  val name = 1
"""
    )
  }

  test("addHandlerTypes reports an AppMain without MarcelApp or a tuple alias") {
    assertEquals(
      SourceEdit.addHandlerTypes("object AppMain:\n  val x = 1\n", List("A")),
      Left(ScaffoldEditFailure.AnchorNotFound(ScaffoldAnchor.AppMainHandlerType))
    )
    assertEquals(
      SourceEdit.addHandlerTypes("object AppMain extends MarcelApp[Schema, Handlers]\n", List("A")),
      Left(ScaffoldEditFailure.UnsupportedShape(ScaffoldAnchor.AppMainHandlerType, "Handlers"))
    )
  }

  test("an unparseable source is a failure with its line, not an exception") {
    SourceEdit.addHandlerTypes("object AppMain extends (\n", List("A")) match
      case Left(ScaffoldEditFailure.Unparseable(line, _)) => assert(line >= 1)
      case other => fail(s"expected Unparseable, got $other")
  }

  test("addHandlerRegistration drops the ascription an empty tuple outgrows") {
    val empty = "object AppMain:\n  val handlers: EmptyTuple = EmptyTuple\n"
    val singleton = edited(SourceEdit.addHandlerRegistration(empty, List("CreateOrderHandler")))
    assertEquals(singleton, "object AppMain:\n  val handlers = Tuple1(CreateOrderHandler)\n")
    assertEquals(
      edited(SourceEdit.addHandlerRegistration(singleton, List("UpdateOrderHandler"))),
      "object AppMain:\n  val handlers = (CreateOrderHandler, UpdateOrderHandler)\n"
    )
  }

  test("addHandlerRegistration keeps comments around the tuple") {
    assertEquals(
      edited(
        SourceEdit.addHandlerRegistration(
          "object AppMain:\n  val handlers = /* all (of them */ (A, B)\n",
          List("C")
        )
      ),
      "object AppMain:\n  val handlers = /* all (of them */ (A, B, C)\n"
    )
    assertEquals(
      edited(
        SourceEdit.addHandlerRegistration(
          "object AppMain:\n  val handlers = (A, B /* later: C */)\n",
          List("D")
        )
      ),
      "object AppMain:\n  val handlers = (A, B, D /* later: C */)\n"
    )
  }

  test("addHandlerRegistration reuses a trailing comma as the separator") {
    val source = """object AppMain:
  val handlers = (
    CreateOrderHandler,
    UpdateOrderHandler,
    // more to come
  )
"""
    assertEquals(
      edited(SourceEdit.addHandlerRegistration(source, List("DeleteOrderHandler"))),
      """object AppMain:
  val handlers = (
    CreateOrderHandler,
    UpdateOrderHandler, DeleteOrderHandler
    // more to come
  )
"""
    )
  }

  test("addHandlerRegistration reports a handlers value it cannot extend") {
    assertEquals(
      SourceEdit.addHandlerRegistration("object AppMain:\n  val handlers = all\n", List("A")),
      Left(ScaffoldEditFailure.UnsupportedShape(ScaffoldAnchor.AppMainHandlerValue, "all"))
    )
  }

  test("handler edits skip handlers the tuple already has") {
    val source = "object AppMain extends MarcelApp[Schema, (A.type, B.type)]:\n" +
      "  val handlers: (A.type, B.type) = (A, B)\n"
    val types = edited(SourceEdit.addHandlerTypes(source, List("B", "C")))
    assertEquals(types, source.replace("(A.type, B.type)]", "(A.type, B.type, C.type)]"))
    assertEquals(edited(SourceEdit.addHandlerTypes(types, List("A", "C"))), types)
    assertEquals(edited(SourceEdit.addHandlerRegistration(source, List("A", "B"))), source)
  }

  test("a one-handler tuple keeps the comment beside its element") {
    assertEquals(
      edited(
        SourceEdit.addHandlerRegistration(
          "object AppMain:\n  val handlers = Tuple1(A /* first */)\n",
          List("B")
        )
      ),
      "object AppMain:\n  val handlers = (A, B /* first */)\n"
    )
  }

  private val accessSource = """object AppReadPolicy:
  def rules: ReadRules[Schema, AuthContext] =
    ReadRules.exhaustive[Schema, AuthContext]()
"""

  test("insertIntoCall indents every line of a multi-line entry and stays idempotent") {
    val entry =
      "// TODO visibility rule\nReadRuleEntry.of[Schema, AuthContext, Match](ReadRule.hidden)"
    val inserted = edited(SourceEdit.insertIntoCall(accessSource, RegistryCall.ReadRules, entry))
    assertEquals(
      inserted,
      """object AppReadPolicy:
  def rules: ReadRules[Schema, AuthContext] =
    ReadRules.exhaustive[Schema, AuthContext](
      // TODO visibility rule
      ReadRuleEntry.of[Schema, AuthContext, Match](ReadRule.hidden)
    )
"""
    )
    assertEquals(
      edited(SourceEdit.insertIntoCall(inserted, RegistryCall.ReadRules, entry)),
      inserted
    )
  }

  test("insertIntoCall puts the comma after the last argument, not in its comment") {
    val source =
      "val rules =\n  Invariants.exhaustive[Schema](\n    Invariant.none[A] // first\n  )\n"
    assertEquals(
      edited(SourceEdit.insertIntoCall(source, RegistryCall.Invariants, "Invariant.none[B]")),
      "val rules =\n  Invariants.exhaustive[Schema](\n    Invariant.none[A], // first\n" +
        "    Invariant.none[B]\n  )\n"
    )
  }

  test("insertIntoCall extends a single-line call whose last argument meets the parenthesis") {
    assertEquals(
      edited(
        SourceEdit.insertIntoCall(
          "val rules = Invariants.exhaustive[Schema](Invariant.none[A])\n",
          RegistryCall.Invariants,
          "Invariant.none[B]"
        )
      ),
      "val rules = Invariants.exhaustive[Schema](Invariant.none[A],\n  Invariant.none[B]\n)\n"
    )
    assertEquals(
      edited(
        SourceEdit.insertIntoCall(
          "object P:\n  def rules = ReadRules.exhaustive[Schema, AuthContext](a)\n",
          RegistryCall.ReadRules,
          "b"
        )
      ),
      "object P:\n  def rules = ReadRules.exhaustive[Schema, AuthContext](a,\n    b\n  )\n"
    )
  }

  test("insertIntoCall keeps the comments of an empty argument list") {
    val source = "val rules =\n  Invariants.exhaustive[Schema](\n    // Add each entity.\n  )\n"
    assertEquals(
      edited(SourceEdit.insertIntoCall(source, RegistryCall.Invariants, "Invariant.none[A]")),
      "val rules =\n  Invariants.exhaustive[Schema](\n    // Add each entity.\n" +
        "    Invariant.none[A]\n  )\n"
    )
  }

  test("insertIntoCall rejects a call whose arguments are not in parentheses") {
    val braces = "val rules = Invariants.exhaustive[Schema] { Invariant.none[A] }\n"
    val colon = "val rules = Invariants.exhaustive[Schema]:\n  f(x)\n"
    List(braces, colon).foreach(source =>
      SourceEdit.insertIntoCall(source, RegistryCall.Invariants, "Invariant.none[B]") match
        case Left(ScaffoldEditFailure.UnsupportedShape(anchor, _)) =>
          assertEquals(anchor, ScaffoldAnchor.Registry(RegistryCall.Invariants))
        case other => fail(s"expected UnsupportedShape for $source, got $other")
    )
  }

  test("insertIntoCall ignores a same-named call inside a string") {
    val source = "val hint = \"ReadRules.exhaustive(x)\"\n"
    assertEquals(
      SourceEdit.insertIntoCall(source, RegistryCall.ReadRules, "x"),
      Left(ScaffoldEditFailure.AnchorNotFound(ScaffoldAnchor.Registry(RegistryCall.ReadRules)))
    )
  }

  test("addCopyEnum declares the copy above the catalog and registers it once") {
    val source = """object Copy:
  val welcome = copy("Welcome (home)")

  // The manifest.
  val definitions = CopyCatalog.complete[Schema](
    welcome
  )
"""
    val expected = """object Copy:
  val welcome = copy("Welcome (home)")

  given orderStatus: EnumCopy[OrderStatus] = enumCopy[OrderStatus]

  // The manifest.
  val definitions = CopyCatalog.complete[Schema](
    welcome,
    orderStatus
  )
"""
    val once = edited(SourceEdit.addCopyEnum(source, NonEmptyList.one("OrderStatus")))
    assertEquals(once, expected)
    assertEquals(edited(SourceEdit.addCopyEnum(once, NonEmptyList.one("OrderStatus"))), expected)
  }

  test("addCopyEnum extends a single-line catalog") {
    val source = "object Copy:\n  val definitions = CopyCatalog.complete[Schema](a)\n"
    assertEquals(
      edited(SourceEdit.addCopyEnum(source, NonEmptyList.one("Status"))),
      "object Copy:\n\n  given status: EnumCopy[Status] = enumCopy[Status]\n\n" +
        "  val definitions = CopyCatalog.complete[Schema](a,\n    status\n  )\n"
    )
  }

  test("addCopyEnum registers an existing copy under its own name, once") {
    val declared = "object Copy:\n  given statusCopy : EnumCopy[ Status ] = enumCopy[Status]\n\n"
    val source = declared + "  val definitions = CopyCatalog.complete[Schema](\n    a\n  )\n"
    val registered = edited(SourceEdit.addCopyEnum(source, NonEmptyList.one("Status")))
    assertEquals(
      registered,
      declared + "  val definitions = CopyCatalog.complete[Schema](\n    a,\n    statusCopy\n  )\n"
    )
    assertEquals(edited(SourceEdit.addCopyEnum(registered, NonEmptyList.one("Status"))), registered)
  }

  test("addCopyEnum matches a qualified enum only by its full path, inside the catalog object") {
    val aliased = "import Other.DomainScope as AppScope\n\nobject Copy:\n" +
      "  given appScope: EnumCopy[AppScope] = enumCopy[AppScope]\n\n" +
      "  val definitions = CopyCatalog.complete[Schema](appScope)\n"
    assertEquals(
      edited(SourceEdit.addCopyEnum(aliased, NonEmptyList.of("AppAccess", "AppScope"))),
      "import Other.DomainScope as AppScope\n\nobject Copy:\n" +
        "  given appScope: EnumCopy[AppScope] = enumCopy[AppScope]\n\n" +
        "  given appScopeCopy: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]\n\n" +
        "  val definitions = CopyCatalog.complete[Schema](appScope,\n    appScopeCopy\n  )\n"
    )
    val outside = "object Other:\n  given scope: EnumCopy[AppAccess.AppScope] = ???\n\n" +
      "object Copy:\n  val definitions = CopyCatalog.complete[Schema](a)\n"
    assertEquals(
      edited(SourceEdit.addCopyEnum(outside, NonEmptyList.of("AppAccess", "AppScope"))),
      "object Other:\n  given scope: EnumCopy[AppAccess.AppScope] = ???\n\n" +
        "object Copy:\n\n  given appScope: EnumCopy[AppAccess.AppScope] = " +
        "enumCopy[AppAccess.AppScope]\n\n" +
        "  val definitions = CopyCatalog.complete[Schema](a,\n    appScope\n  )\n"
    )
  }

  test("addCopyEnum reuses a simple enum's copy only when it names the same enum") {
    val nested = "object Copy:\n  given appScope: EnumCopy[AppAccess.AppScope] = ???\n\n" +
      "  val definitions = CopyCatalog.complete[Schema](appScope)\n"
    assertEquals(
      edited(SourceEdit.addCopyEnum(nested, NonEmptyList.one("AppScope"))),
      "object Copy:\n  given appScope: EnumCopy[AppAccess.AppScope] = ???\n\n" +
        "  given appScopeCopy: EnumCopy[AppScope] = enumCopy[AppScope]\n\n" +
        "  val definitions = CopyCatalog.complete[Schema](appScope,\n    appScopeCopy\n  )\n"
    )
    val packaged = "object Copy:\n  given status: EnumCopy[app.Status] = ???\n\n" +
      "  val definitions = CopyCatalog.complete[Schema](a)\n"
    assertEquals(
      edited(SourceEdit.addCopyEnum(packaged, NonEmptyList.one("Status"))),
      "object Copy:\n  given status: EnumCopy[app.Status] = ???\n\n" +
        "  val definitions = CopyCatalog.complete[Schema](a,\n    status\n  )\n"
    )
  }

  test("declarationLine finds the one declaration a TASTy symbol key and kind name") {
    def declared(symbol: String, kind: DeclarationKind) =
      ActualDeclaration(symbol.split('.').last, symbol, kind, SourceLocation("a.scala", 1))
    val source = "package app\n\nobject AppAccess:\n  enum AppScope:\n    case Admin\n\n" +
      "object Other:\n  enum AppScope:\n    case X\n\ncase class Note(id: Int)\n" +
      "object Note\n"
    def line(declaration: ActualDeclaration) = SourceEdit.declarationLine(source, declaration)
    assertEquals(line(declared("app.AppAccess$.AppScope", DeclarationKind.Enum)), Some(4))
    assertEquals(line(declared("app.Other$.AppScope", DeclarationKind.Enum)), Some(8))
    assertEquals(line(declared("app.Note", DeclarationKind.CaseClass)), Some(11))
    assertEquals(line(declared("app.Note", DeclarationKind.Object)), Some(12))
    assertEquals(line(declared("app.AppScope", DeclarationKind.Enum)), None)
    assertEquals(
      SourceEdit.declarationLine(
        "object Broken:\n  val = \n",
        declared("Broken", DeclarationKind.Object)
      ),
      None
    )
  }

  test("addCopyEnum rejects an anonymous copy it cannot name in the catalog") {
    val source = "object Copy:\n  given EnumCopy[Status] = enumCopy[Status]\n\n" +
      "  val definitions = CopyCatalog.complete[Schema](a)\n"
    SourceEdit.addCopyEnum(source, NonEmptyList.one("Status")) match
      case Left(ScaffoldEditFailure.UnsupportedShape(anchor, found)) =>
        assertEquals(anchor, ScaffoldAnchor.Registry(RegistryCall.CopyDefinitions))
        assert(found.startsWith("given EnumCopy[Status]"), found)
      case other => fail(s"expected UnsupportedShape, got $other")
  }

  test("addCopyEnum keeps a scaladoc attached to the catalog") {
    val source = "object Copy:\n  val a = copy(\"A\")\n\n  /** The manifest.\n    * Complete.\n" +
      "    */\n  val definitions = CopyCatalog.complete[Schema](a)\n"
    assertEquals(
      edited(SourceEdit.addCopyEnum(source, NonEmptyList.one("Status"))),
      "object Copy:\n  val a = copy(\"A\")\n\n  given status: EnumCopy[Status] = enumCopy[Status]\n\n" +
        "  /** The manifest.\n    * Complete.\n    */\n" +
        "  val definitions = CopyCatalog.complete[Schema](a,\n    status\n  )\n"
    )
  }

  test("addCopyEnum keeps a block comment with a blank line attached to the catalog") {
    val comment = "  /** Catalog.\n\n    Keep last.\n    */\n"
    val source = "object Copy:\n  val a = copy(\"A\")\n\n" + comment +
      "  val definitions = CopyCatalog.complete[Schema](a)\n"
    assertEquals(
      edited(SourceEdit.addCopyEnum(source, NonEmptyList.one("Status"))),
      "object Copy:\n  val a = copy(\"A\")\n\n  given status: EnumCopy[Status] = enumCopy[Status]\n\n" +
        comment + "  val definitions = CopyCatalog.complete[Schema](a,\n    status\n  )\n"
    )
  }

  test("addCopyEnum names the copy apart from a member that already takes the name") {
    val source = "object Copy:\n  val priority = copy(\"Priority\")\n\n" +
      "  val definitions = CopyCatalog.complete[Schema](priority)\n"
    val once = edited(SourceEdit.addCopyEnum(source, NonEmptyList.one("Priority")))
    assert(
      once.contains("  given priorityCopy: EnumCopy[Priority] = enumCopy[Priority]\n"),
      once
    )
    assert(once.contains("complete[Schema](priority,\n    priorityCopy\n  )"), once)
    assertEquals(edited(SourceEdit.addCopyEnum(once, NonEmptyList.one("Priority"))), once)
    val definitions = edited(
      SourceEdit.addCopyEnum(
        "object Copy:\n  val definitions = CopyCatalog.complete(a)\n",
        NonEmptyList.one("Definitions")
      )
    )
    assert(definitions.contains("given definitionsCopy: EnumCopy[Definitions]"), definitions)
  }

  test("addCopyEnum sees names bound by destructuring and by lowercase classes") {
    List(
      "  val (orderStatus, other) = (1, 2)\n",
      "  case class orderStatus()\n",
      "  enum orderStatus:\n    case A\n"
    ).foreach { member =>
      val source = "object Copy:\n" + member + "  val definitions = CopyCatalog.complete(a)\n"
      val copied = edited(SourceEdit.addCopyEnum(source, NonEmptyList.one("OrderStatus")))
      assert(copied.contains("given orderStatusCopy: EnumCopy[OrderStatus]"), copied)
    }
  }

  test("addCopyEnum refuses when both copy names are taken") {
    val source = "object Copy:\n  val priority = 1\n  val priorityCopy = 2\n" +
      "  val definitions = CopyCatalog.complete(priority)\n"
    assertEquals(
      SourceEdit.addCopyEnum(source, NonEmptyList.one("Priority")),
      Left(
        ScaffoldEditFailure.NameTaken(
          ScaffoldAnchor.Registry(RegistryCall.CopyDefinitions),
          "priorityCopy"
        )
      )
    )
  }

  test("registry and AppMain edits refuse a second candidate instead of picking one") {
    val access = "object P:\n  val old = ReadRules.exhaustive[Schema, AuthContext]()\n" +
      "  def rules = ReadRules.exhaustive[Schema, AuthContext]()\n"
    assertEquals(
      SourceEdit.insertIntoCall(access, RegistryCall.ReadRules, "x"),
      Left(
        ScaffoldEditFailure.AmbiguousAnchor(
          ScaffoldAnchor.Registry(RegistryCall.ReadRules),
          NonEmptyList.of(2, 3)
        )
      )
    )
    val twoAppMains = "object AppMain:\n  val handlers = EmptyTuple\n\n" +
      "object Other:\n  object AppMain:\n    val handlers = EmptyTuple\n"
    assertEquals(
      edited(SourceEdit.addHandlerRegistration(twoAppMains, List("A"))),
      twoAppMains.replaceFirst("EmptyTuple", "Tuple1(A)")
    )
  }

  test("an edit whose result no longer parses is refused") {
    SourceEdit.addSchemaEntity("type Schema = (User, Note)\n", "orders", "Order") match
      case Left(ScaffoldEditFailure.EditBrokeSource(message)) => assert(message.nonEmpty)
      case other => fail(s"expected EditBrokeSource, got $other")
  }

  test("a scalameta crash on malformed input is a failure value, not an exception") {
    SourceEdit.checkParses("package app\n\ncase class Schema(\n") match
      case Left(ScaffoldEditFailure.ParserCrashed(crash)) => assert(crash.nonEmpty)
      case Left(ScaffoldEditFailure.Unparseable(_, _)) => ()
      case other => fail(s"expected a parse failure, got $other")
  }

  test("checkParses answers the parse failure of the text it was given") {
    assertEquals(SourceEdit.checkParses("object A\n"), Right(()))
    SourceEdit.checkParses("package app\n\nobject A:\n  val x = (\n") match
      case Left(ScaffoldEditFailure.Unparseable(line, _)) => assert(line >= 4, line)
      case other => fail(s"expected Unparseable, got $other")
  }
