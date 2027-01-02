package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

class ScaffoldRenderingSpec extends FunSuite:
  private val scaffoldContext =
    ScaffoldContext(ContractFixtures.emptyContract, AppContractSnapshot())

  test("declaredFields puts the Instant timestamps before the contract fields") {
    val title = Field("title", "Title", ValueShape.Text())
    val note = Entity(
      "note",
      "Note",
      "Note",
      "A note",
      fields = List(title),
      visibility = Visibility.Authenticated
    )
    assertEquals(
      ScaffoldRendering.declaredFields(note).map(field => field.name -> field.`type`),
      List(
        "createdAt" -> ValueShape.DateTime,
        "updatedAt" -> ValueShape.DateTime,
        "title" -> ValueShape.Text()
      )
    )
  }

  test("scopedAccess picks the scope rule the mode and scope count call for") {
    def expression(scopes: NonEmptyList[String], mode: ScopeMode): Option[String] =
      ScaffoldRendering.scopedAccess("Schema", "Booking", scopes, mode)
    assertEquals(
      expression(NonEmptyList.of("manage-bookings"), ScopeMode.All),
      Some("AccessRule.requireScope[Schema, Booking](AppAccess.AppScope.ManageBookings)")
    )
    assertEquals(
      expression(NonEmptyList.of("staff", "admin"), ScopeMode.All),
      Some(
        "AccessRule.requireAllScopes[Schema, Booking]" +
          "(AppAccess.AppScope.Staff, AppAccess.AppScope.Admin)"
      )
    )
    assertEquals(
      expression(NonEmptyList.of("staff"), ScopeMode.Any),
      Some("AccessRule.requireAnyScope[Schema, Booking](AppAccess.AppScope.Staff)")
    )
    assertEquals(expression(NonEmptyList.of("staff", "Not_Kebab"), ScopeMode.Any), None)
  }

  test("stringLiteral escapes what would end or corrupt a Scala string") {
    assertEquals(ScaffoldRendering.stringLiteral("SLOT_TAKEN"), "\"SLOT_TAKEN\"")
    assertEquals(
      ScaffoldRendering.stringLiteral("a \"b\" \\ c\nd\te"),
      "\"a \\\"b\\\" \\\\ c\\nd\\te\""
    )
  }

  test("enumDeclaration lists the cases on one line") {
    val status = ContractEnum(
      "status",
      "Status",
      "Status",
      "A status.",
      NonEmptyList.of(
        EnumValue("open", "Open", "Open", "Open."),
        EnumValue("done", "Done", "Done", "Done.")
      )
    )
    assertEquals(
      ScaffoldRendering.enumDeclaration(status),
      "enum Status derives EnumCodec:\n  case Open, Done"
    )
  }

  test(
    "commandSpec leaves an edit's conflict decision open and puts a longer hint below its signature"
  ) {
    val oneLine = ScaffoldRendering.commandSpec(
      "ArchiveCommand",
      List(Field("note", "Note", ValueShape.Text())),
      Access.Public,
      "AccessRule.public[Schema, ArchiveCommand]",
      validation = "???",
      optimisticHint = "???",
      canOverwriteNewerData = false,
      scaffoldContext
    )
    assertEquals(
      oneLine,
      """case class ArchiveCommand(
    note: String
) derives MarcelCodec

object ArchiveCommand extends Public[ArchiveCommand]:
  def access = AccessRule.public[Schema, ArchiveCommand]
  def validate(args: ArchiveCommand, db: Db, clock: Clock): List[OperationError] = ???
  def optimisticHint(args: ArchiveCommand, db: Db): List[EventDraft] = ???"""
    )
    val multiLine = ScaffoldRendering.commandSpec(
      "ArchiveCommand",
      List(
        PatchArgument("order", "Order", PatchOf("order", "OrderNote", NonEmptyList.one("note")))
      ),
      Access.Authenticated,
      "access",
      validation = "Nil",
      optimisticHint = "List(\n      draft\n    )",
      canOverwriteNewerData = true,
      scaffoldContext
    )
    assert(
      multiLine.contains(
        "extends Authed[ArchiveCommand]:\n  def access = access\n" +
          "  override def whenDataChangedSinceSeen(conflict: Conflict[ArchiveCommand]): " +
          "ConflictDecision = ???\n"
      ),
      multiLine
    )
    assert(
      multiLine.endsWith("List[EventDraft] =\n    List(\n      draft\n    )"),
      multiLine
    )
  }

  test("accessExpression spells preset access and leaves the rest to the coder") {
    def scopes(scoped: Access.Scoped): NonEmptyList[String] = scoped.roles
    assertEquals(
      ScaffoldRendering.accessExpression(Access.Authenticated, "X", scopes),
      "AccessRule.authenticated[Schema, X]"
    )
    assertEquals(ScaffoldRendering.accessExpression(Access.Custom("rule"), "X", scopes), "???")
    assertEquals(
      ScaffoldRendering.accessExpression(Access.Owner("orderId", "order"), "X", scopes),
      "???"
    )
  }

  test("aliases follow whether the caller may be anonymous") {
    assertEquals(ScaffoldRendering.commandAlias(Access.Public), "Public")
    assertEquals(ScaffoldRendering.commandAlias(Access.Scoped(NonEmptyList.of("admin"))), "Authed")
    assertEquals(ScaffoldRendering.queryAlias(Access.Public), "PublicQuery")
    assertEquals(ScaffoldRendering.queryAlias(Access.Authenticated), "AuthedQuery")
    assertEquals(ScaffoldRendering.proofType(Access.Public), "Unit")
    assertEquals(ScaffoldRendering.proofType(Access.Owner("orderId", "order")), "User")
    assertEquals(
      ScaffoldRendering.liveQuerySpec(Access.Public, "CountOpenQuery", "Int"),
      "LiveQuerySpec[Schema, AuthContext, CountOpenQuery, Unit, Int]"
    )
    assertEquals(
      ScaffoldRendering.liveQuerySpec(Access.Authenticated, "OwnOrdersQuery", "List[Order]"),
      "LiveQuerySpec[Schema, AuthContext, OwnOrdersQuery, User, List[Order]]"
    )
  }

  test("appendBlocks separates blocks by one blank line and ends with a newline") {
    assertEquals(
      ScaffoldRendering.appendBlocks("package app\n\n\n", List("object A", "object B")),
      "package app\n\nobject A\n\nobject B\n"
    )
  }

  test("entityDeclarations puts annotations, then the managed comment, above the class") {
    val note = Entity(
      "note",
      "Note",
      "Note",
      "A note.",
      List(Field("authorId", "Author", ValueShape.Reference(SystemEntity.User.id))),
      ownership = Some(Ownership("authorId")),
      visibility = Visibility.Owner
    )
    val rendered = ScaffoldRendering.entityDeclarations(
      note,
      ScaffoldRendering.plainCompanion("Note"),
      Some("// managed"),
      scaffoldContext,
      Set.empty
    )
    assert(rendered.startsWith("@ownedBy(\"authorId\")\n// managed\ncase class Note(\n"), rendered)
    assert(rendered.contains("\n\nobject Note extends MarcelEntityCompanion[Note]\n\n"), rendered)
    assert(rendered.endsWith("case class NewNote(\n\n) derives MarcelCodec"), rendered)
  }

  test("plainCompanion extends the entity companion") {
    assertEquals(
      ScaffoldRendering.plainCompanion("Note"),
      "object Note extends MarcelEntityCompanion[Note]"
    )
  }

  test("argumentLines indents one declaration per field") {
    assertEquals(
      ScaffoldRendering.argumentLines(
        List(Field("title", "Title", ValueShape.Text(minLength = Some(1)))),
        "Note",
        scaffoldContext
      ),
      List("    title: NonEmptyString")
    )
  }
