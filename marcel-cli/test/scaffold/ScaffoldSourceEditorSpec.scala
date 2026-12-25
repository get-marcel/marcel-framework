package marcel.cli.scaffold

import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

class ScaffoldSourceEditorSpec extends FunSuite:

  test("containsIdentifier matches a standalone occurrence") {
    assert(ScaffoldSourceEditor.containsIdentifier("val x = CancelBooking", "CancelBooking"))
  }

  test("containsIdentifier rejects an occurrence that is only part of a longer identifier") {
    assert(!ScaffoldSourceEditor.containsIdentifier("CancelBookingCommand", "CancelBooking"))
    assert(!ScaffoldSourceEditor.containsIdentifier("MyCancelBooking", "CancelBooking"))
    assert(!ScaffoldSourceEditor.containsIdentifier("my_CancelBooking_2", "CancelBooking"))
  }

  test("containsIdentifier finds a later standalone occurrence after a longer-identifier one") {
    val source = "import app.CancelBookingCommand\nval spec = CancelBooking\n"
    assert(ScaffoldSourceEditor.containsIdentifier(source, "CancelBooking"))
  }

  test("containsIdentifier accepts occurrences delimited by punctuation and line boundaries") {
    assert(ScaffoldSourceEditor.containsIdentifier("app.CancelBooking.spec", "CancelBooking"))
    assert(ScaffoldSourceEditor.containsIdentifier("CancelBooking", "CancelBooking"))
    assert(ScaffoldSourceEditor.containsIdentifier("(CancelBooking)", "CancelBooking"))
    assert(ScaffoldSourceEditor.containsIdentifier("CancelBooking\n", "CancelBooking"))
  }

  test("containsIdentifier is a text probe: comments and string literals count as references") {
    assert(ScaffoldSourceEditor.containsIdentifier("// TODO cover CancelBooking", "CancelBooking"))
    assert(ScaffoldSourceEditor.containsIdentifier("""val s = "CancelBooking"""", "CancelBooking"))
  }

  test("containsIdentifier reports no match for an absent identifier") {
    assert(!ScaffoldSourceEditor.containsIdentifier("val x = ConfirmBooking", "CancelBooking"))
    assert(!ScaffoldSourceEditor.containsIdentifier("", "CancelBooking"))
  }

  test("containsIdentifier treats '$' as a delimiter, not an identifier part") {
    assert(ScaffoldSourceEditor.containsIdentifier("CancelBooking$package", "CancelBooking"))
  }

  test("removeLine drops the matching line and keeps the rest verbatim") {
    assertEquals(
      ScaffoldSourceEditor
        .removeLine("package app\n\nprivate object Commands\n", "private object Commands"),
      "package app\n\n"
    )
  }

  test("removeLine returns the source untouched when the line is absent") {
    val source = "package app\n\nobject Commands\n"
    assertEquals(ScaffoldSourceEditor.removeLine(source, "private object Commands"), source)
  }

  test("removeLine drops only the first of two matching lines") {
    assertEquals(
      ScaffoldSourceEditor.removeLine("val a = 1\nmarker\nval b = 2\nmarker\n", "marker"),
      "val a = 1\nval b = 2\nmarker\n"
    )
  }

  test("removeLine matches an indented line and removes it whole, indentation included") {
    assertEquals(
      ScaffoldSourceEditor.removeLine("object Wrapper:\n    marker\nval b = 2\n", "marker"),
      "object Wrapper:\nval b = 2\n"
    )
  }

  test("removeLine does not match a line that merely contains the declaration") {
    val source = "private object CommandsRegistry\n"
    assertEquals(ScaffoldSourceEditor.removeLine(source, "private object Commands"), source)
  }

  test("removeLine preserves a source with no trailing newline") {
    assertEquals(ScaffoldSourceEditor.removeLine("marker\nval b = 2", "marker"), "val b = 2")
  }

  test("removeLine on a single-line source leaves the file empty but newline-terminated") {
    assertEquals(ScaffoldSourceEditor.removeLine("marker\n", "marker"), "\n")
  }

  private def declarationAt(line: Int, kind: DeclarationKind, enumCases: List[String] = Nil) =
    ActualDeclaration(
      "Decl",
      "app.Decl",
      kind,
      SourceLocation("jvm/AppMain.scala", line),
      enumCases = enumCases
    )

  private val scopeRegistryMember =
    "override def scopeRegistry: ScopeRegistry[?] = summon[ScopeRegistry[AppAccess.AppScope]]"

  /** Fixture for inserting into a wrapped MarcelApp declaration. */
  private val wrappedAppMainSource =
    """package app
      |
      |import marcel.boot.*
      |import marcel.policy.*
      |import marcel.rules.*
      |
      |import java.nio.file.{Path, Paths}
      |
      |/** Wiring for the Agendamento template. Entities/commands/queries/access/invariants live in
      |  * `shared/`; handlers in `jvm/Handlers.scala`; the seed in `jvm/SeedDataMigration.scala`.
      |  */
      |object AppMain
      |    extends MarcelApp[
      |      Schema,
      |      AuthContext,
      |      CommandPorts,
      |      Ports,
      |      (
      |          CreateServiceHandler.type,
      |          UpdateServiceHandler.type,
      |          CreateProfessionalHandler.type,
      |          UpdateProfessionalHandler.type,
      |          SetProfessionalServiceHandler.type,
      |          SetBusinessHoursHandler.type,
      |          CreateBookingHandler.type,
      |          CancelBookingByCodeHandler.type,
      |          CancelBookingAdminHandler.type,
      |          CompleteBookingHandler.type,
      |          MarkNoShowBookingHandler.type
      |      )
      |    ]:
      |
      |  val name: String = "agendamento"
      |""".stripMargin

  test("insertMember opens the body on the line that closes a wrapped MarcelApp header") {
    val edited = ScaffoldSourceEditor.insertMember(
      wrappedAppMainSource,
      declarationAt(12, DeclarationKind.Object),
      scopeRegistryMember
    )
    assertEquals(edited, wrappedAppMainSource + "\n  " + scopeRegistryMember + "\n")
    assert(edited.contains("object AppMain\n    extends MarcelApp[\n"), edited)
    assert(!edited.contains("object AppMain:"), edited)
    assertEquals(edited.linesIterator.count(_.trim.endsWith(":")), 1, edited)
  }

  test("insertMember into a wrapped header lands in the body, above the next declaration") {
    val source = wrappedAppMainSource + "object Other:\n  val x = 1\n"
    assertEquals(
      ScaffoldSourceEditor
        .insertMember(source, declarationAt(12, DeclarationKind.Object), scopeRegistryMember),
      wrappedAppMainSource + "\n  " + scopeRegistryMember + "\nobject Other:\n  val x = 1\n"
    )
  }

  test("insertMember finds a declaration that an earlier edit moved off its TASTy line") {
    val compiled = "package app\n\nobject Copy:\n  val a = 1\n\ncase class Note(id: Int):\n" +
      "  val label = \"note\"\n"
    val shifted = compiled.replace("  val a = 1\n", "  val a = 1\n\n  given b: Int = 2\n")
    val note = declarationAt(6, DeclarationKind.Class).copy(ref = "Note", symbol = "app.Note")
    assertEquals(
      ScaffoldSourceEditor.insertMember(shifted, note, "def size: Int = 1"),
      shifted + "\n  def size: Int = 1\n"
    )
  }

  test("insertMember opens the body on a wrapped header's derives line") {
    val source =
      """package app
        |
        |case class Order(
        |    id: Int,
        |    total: Int
        |) derives Codec
        |""".stripMargin
    assertEquals(
      ScaffoldSourceEditor
        .insertMember(source, declarationAt(3, DeclarationKind.Class), "val label = \"order\""),
      """package app
        |
        |case class Order(
        |    id: Int,
        |    total: Int
        |) derives Codec:
        |
        |  val label = "order"
        |""".stripMargin
    )
  }

  test("insertMember on a single-line header appends at the end of the body") {
    val source =
      """package app
        |
        |object AppMain extends MarcelApp[Schema, AuthContext, CPorts, Ports, EmptyTuple]:
        |  def name = "bookings"
        |""".stripMargin
    assertEquals(
      ScaffoldSourceEditor
        .insertMember(source, declarationAt(3, DeclarationKind.Object), scopeRegistryMember),
      source + "\n  " + scopeRegistryMember + "\n"
    )
  }

  test("a header with no terminator anchors on its own line instead of running to end of file") {
    val source =
      """package app
        |
        |case class Order(id: Int)
        |
        |object Other:
        |  val x = 1
        |""".stripMargin
    assertEquals(
      ScaffoldSourceEditor
        .insertMember(source, declarationAt(3, DeclarationKind.Class), "val label = \"order\""),
      """package app
        |
        |case class Order(id: Int):
        |
        |
        |  val label = "order"
        |object Other:
        |  val x = 1
        |""".stripMargin
    )
  }

  test("insertEnumCases appends the missing case to a wrapped enum header's body") {
    val source =
      """package app
        |
        |object AppAccess:
        |  enum AppScope
        |      extends MarcelScope
        |      derives ScopeRegistry:
        |    case Admin
        |  val label = "access"
        |""".stripMargin
    assertEquals(
      ScaffoldSourceEditor.insertEnumCases(
        source,
        declarationAt(4, DeclarationKind.Enum, List("Admin")),
        List("Admin", "QualityReview")
      ),
      """package app
        |
        |object AppAccess:
        |  enum AppScope
        |      extends MarcelScope
        |      derives ScopeRegistry:
        |    case Admin
        |    case QualityReview
        |  val label = "access"
        |""".stripMargin
    )
  }

  test("insertEnumCases writes below a wrapped enum header that closes at its own indentation") {
    val source =
      """package app
        |
        |object AppAccess:
        |  enum AppScope(
        |      val label: String
        |  ) extends MarcelScope derives ScopeRegistry:
        |    case Admin
        |""".stripMargin
    assertEquals(
      ScaffoldSourceEditor.insertEnumCases(
        source,
        declarationAt(4, DeclarationKind.Enum, List("Admin")),
        List("Admin", "QualityReview")
      ),
      source + "    case QualityReview\n"
    )
  }

  test("insertEnumCases on a single-line enum header appends at the end of the body") {
    val source =
      """package app
        |
        |object AppAccess:
        |  enum AppScope extends MarcelScope derives ScopeRegistry:
        |    case Admin
        |""".stripMargin
    assertEquals(
      ScaffoldSourceEditor.insertEnumCases(
        source,
        declarationAt(4, DeclarationKind.Enum, List("Admin")),
        List("Admin", "QualityReview")
      ),
      source + "    case QualityReview\n"
    )
  }
