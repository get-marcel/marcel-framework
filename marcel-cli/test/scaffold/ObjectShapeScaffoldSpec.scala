package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.drift.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.Files

/** Covers generated names for anonymous query result shapes. */
final class ObjectShapeScaffoldSpec extends FunSuite:

  private def field(name: String, shape: ValueShape, required: Boolean = true): Field =
    Field(name, name.capitalize, shape, required)

  private val slots = UseCase.ExternalQuery(
    "get-available-slots",
    "List the free slots of a day",
    "GetAvailableSlotsQuery",
    args = List(field("date", ValueShape.Date)),
    access = Access.Public,
    result = ValueShape.ListOf(
      ValueShape.ObjectOf(
        List(
          field("startAt", ValueShape.DateTime),
          field("professionalName", ValueShape.Text(minLength = Some(1))),
          field("note", ValueShape.Text(), required = false)
        )
      )
    )
  )

  private val lookup = UseCase.ExternalQuery(
    "lookup-appointment",
    "Look an appointment up by code",
    "LookupAppointmentQuery",
    args = List(field("code", ValueShape.Text(minLength = Some(10), maxLength = Some(10)))),
    result = ValueShape.ObjectOf(
      List(
        field("priceCents", ValueShape.Money(ContractFixtures.currency("BRL"))),
        field("contact", ValueShape.ObjectOf(List(field("customerName", ValueShape.Text()))))
      )
    )
  )

  private val contract = ContractFixtures.initializedDocument.copy(
    domains = List(Domain("scheduling", None, None, List(slots, lookup), Nil, Nil))
  )

  private def scaffold(
      actual: AppContractSnapshot = AppContractSnapshot(),
      document: ContractDocument = contract
  ): (String, String) =
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-object-shape-scaffold"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(root, ContractFixtures.loadedContract(document), actual)
    ): Unit
    val shared = root.resolve("shared/MarcelContractPending.scala")
    val handlers = root.resolve("jvm/MarcelContractPendingHandlers.scala")
    (
      Files.readString(shared),
      if Files.isRegularFile(handlers) then Files.readString(handlers) else ""
    )

  private def scaffoldedPages(document: ContractDocument): String =
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-object-shape-scaffold"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(document),
        AppContractSnapshot()
      )
    ): Unit
    Files.readString(root.resolve("js/pages/MarcelContractPendingPages.scala"))

  test("a list result scaffolds its element as <Operation>Item") {
    val (shared, handlers) = scaffold()
    assert(
      shared.contains("""// marcel-pending: GetAvailableSlotsItem
case class GetAvailableSlotsItem(
    startAt: Instant,
    professionalName: NonEmptyString,
    note: Option[String]
) derives MarcelCodec"""),
      shared
    )
    assert(
      shared.contains(
        "object GetAvailableSlotsQuery extends PublicQuery[GetAvailableSlotsQuery, " +
          "List[GetAvailableSlotsItem]]:"
      ),
      shared
    )
    assert(
      handlers.contains("): Either[OperationError, List[GetAvailableSlotsItem]] = ???"),
      handlers
    )
  }

  test("a live query scaffolds its spec, a handler whose run takes no ports and the page read") {
    val openSlots = UseCase.LiveQuery(
      "count-open-slots",
      "Count the open slots of a day",
      "CountOpenSlotsQuery",
      args = List(field("date", ValueShape.Date)),
      access = Access.Public,
      result = ValueShape.Integer()
    )
    val ownBookings = UseCase.LiveQuery(
      "list-own-bookings",
      "List the reader's bookings",
      "ListOwnBookingsQuery",
      result = ValueShape.ListOf(ValueShape.ObjectOf(List(field("startAt", ValueShape.DateTime))))
    )
    val page = UseCase.Navigation(
      "agenda",
      "Agenda",
      "AgendaPage",
      route = "/agenda",
      uses = List("count-open-slots", "list-own-bookings")
    )
    val document = ContractFixtures.initializedDocument.copy(domains =
      List(Domain("scheduling", None, None, List(openSlots, ownBookings, page), Nil, Nil))
    )
    val (shared, handlers) = scaffold(document = document)
    assert(
      shared.contains(
        "object CountOpenSlotsQuery extends LiveQuerySpec[Schema, AuthContext, " +
          "CountOpenSlotsQuery, Unit, Long]:"
      ),
      shared
    )
    assert(
      shared.contains(
        "object ListOwnBookingsQuery extends LiveQuerySpec[Schema, AuthContext, " +
          "ListOwnBookingsQuery, User, List[ListOwnBookingsItem]]:"
      ),
      shared
    )
    assert(
      handlers.contains(
        """object CountOpenSlotsHandler extends PublicLiveQueryHandler(CountOpenSlotsQuery):
  def run(args: CountOpenSlotsQuery)(using @annotation.unused db: Db): Long = ???"""
      ),
      handlers
    )
    assert(
      handlers.contains(
        """object ListOwnBookingsHandler extends LiveQueryHandler(ListOwnBookingsQuery):
  def run(args: ListOwnBookingsQuery, @annotation.unused actor: User)(using
      @annotation.unused db: Db
  ): List[ListOwnBookingsItem] = ???"""
      ),
      handlers
    )
    val pages = scaffoldedPages(document)
    assert(
      pages.contains(
        """  ): Html[Msg] =
    // TODO: render CountOpenSlotsQuery.watch(args).
    // TODO: render ListOwnBookingsQuery.watch(args).
    div()(text("TODO: implement Agenda"))"""
      ),
      pages
    )
    val ownBookingsOnly = Rule(
      "own-bookings-only",
      "A reader lists only their own bookings",
      None,
      List("list-own-bookings"),
      RuleSeverity.Blocking,
      NonEmptyList.of(Enforcement.Validation("NOT_BOOKING_OWNER"))
    )
    val ruled = document.copy(domains = document.domains.map(_.copy(rules = List(ownBookingsOnly))))
    assertEquals(
      SourceScaffolder.checklistFor(ownBookings, ContractFixtures.loadedContract(ruled)),
      List(
        "happy path: List the reader's bookings",
        "access: callers outside 'authenticated' are rejected (scenario with .watchExpecting)",
        "rule own-bookings-only: A reader lists only their own bookings — prove the rejection " +
          "(unit test of ListOwnBookingsQuery.access)"
      )
    )
    assertEquals(
      SourceScaffolder.checklistFor(lookup, ContractFixtures.loadedContract(contract)),
      List(
        "happy path: Look an appointment up by code",
        "access: callers outside 'authenticated' are rejected"
      )
    )
  }

  test("an object result scaffolds as <Operation>Result, with nested objects under it") {
    val (shared, _) = scaffold()
    assert(
      shared.contains("""case class LookupAppointmentResult(
    priceCents: MoneyCents["BRL"],
    contact: LookupAppointmentResultContact
) derives MarcelCodec"""),
      shared
    )
    assert(
      shared.contains("""case class LookupAppointmentResultContact(
    customerName: String
) derives MarcelCodec"""),
      shared
    )
    assert(
      shared.contains(
        "object LookupAppointmentQuery extends AuthedQuery[LookupAppointmentQuery, " +
          "LookupAppointmentResult]:"
      ),
      shared
    )
  }

  test("the derived product is skipped when the app already declares that case class") {
    val source = SourceLocation("shared/Queries.scala", 1)
    val actual = AppContractSnapshot(
      products = List(
        ActualProduct(
          "LookupAppointmentResult",
          List(ActualField("priceCents", "MoneyCents", "MoneyCents")),
          source
        )
      ),
      declarations = List(
        ActualDeclaration(
          "LookupAppointmentResult",
          "app.LookupAppointmentResult",
          DeclarationKind.CaseClass,
          source,
          isTopLevel = true
        )
      )
    )
    val (shared, _) = scaffold(actual)
    assert(!shared.contains("case class LookupAppointmentResult("), shared)
    // The app declaration satisfies the query's derived type name.
    assert(shared.contains("LookupAppointmentQuery, LookupAppointmentResult]"), shared)
  }

  // Existing query signatures determine handler types.
  test("a handler for an existing query uses the query's own result type") {
    val source = SourceLocation("shared/Queries.scala", 1)
    val actual = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "LookupAppointmentQuery",
          OperationKind.ExternalQuery,
          Nil,
          resultType = Some(ActualResultType("AppointmentSummary", "AppointmentSummary")),
          access = SpecAccess.Declared(ActualAccess.Authenticated),
          handler = None,
          specSource = source,
          argumentSource = source
        )
      ),
      products = List(ActualProduct("AppointmentSummary", Nil, source)),
      declarations = List(
        ActualDeclaration(
          "LookupAppointmentQuery",
          "app.LookupAppointmentQuery",
          DeclarationKind.Object,
          source,
          isTopLevel = true
        )
      )
    )
    val (shared, handlers) = scaffold(actual)
    assert(handlers.contains("Either[OperationError, AppointmentSummary] = ???"), handlers)
    assert(!handlers.contains("LookupAppointmentResult"), handlers)
    // Declared operations and result DTOs are not scaffolded again.
    assert(!shared.contains("case class LookupAppointmentResult("), shared)
  }

  test("a handler for an existing query spells a framework result type as source does") {
    val source = SourceLocation("shared/Queries.scala", 1)
    val actual = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "LookupAppointmentQuery",
          OperationKind.ExternalQuery,
          Nil,
          resultType = Some(
            ActualResultType("List[marcel.HexColor]", "List[marcel.values.HexColor]")
          ),
          access = SpecAccess.Declared(ActualAccess.Authenticated),
          handler = None,
          specSource = source,
          argumentSource = source
        )
      ),
      declarations = List(
        ActualDeclaration(
          "LookupAppointmentQuery",
          "app.LookupAppointmentQuery",
          DeclarationKind.Object,
          source,
          isTopLevel = true
        )
      )
    )
    val (_, handlers) = scaffold(actual)
    assert(
      handlers.contains("Either[OperationError, List[marcel.values.HexColor]] = ???"),
      handlers
    )
    assert(!handlers.contains("marcel.HexColor"), handlers)
  }

  // An occupied derived name blocks only dependent operations.
  test("a derived name held by a non-product blocks that scaffold and is reported") {
    val source = SourceLocation("shared/Slots.scala", 1)
    val actual = AppContractSnapshot(
      declarations = List(
        ActualDeclaration(
          "GetAvailableSlotsItem",
          "app.GetAvailableSlotsItem",
          DeclarationKind.Object,
          source,
          isTopLevel = true
        )
      )
    )
    val (shared, _) = scaffold(actual)
    assert(!shared.contains("case class GetAvailableSlotsItem("), shared)
    assert(!shared.contains("object GetAvailableSlotsQuery extends"), shared)
    // Unrelated queries survive a name collision.
    assert(shared.contains("case class LookupAppointmentResult("), shared)
    val issues = ContractDiff.compare(ContractFixtures.loadedContract(contract), actual)
    assert(
      issues.exists(issue =>
        issue.code == ContractCode.DerivedDtoNameCollision &&
          issue.message.contains("GetAvailableSlotsItem")
      ),
      issues
    )
  }

  // Skip collisions for derived names an existing query does not use.
  test("a taken name is reported only where a pending declaration needs it") {
    val source = SourceLocation("shared/Queries.scala", 1)
    val declaredQuery = AppContractSnapshot(
      operations = List(
        ActualOperation(
          "LookupAppointmentQuery",
          OperationKind.ExternalQuery,
          Nil,
          resultType = Some(ActualResultType("AppointmentSummary", "AppointmentSummary")),
          access = SpecAccess.Declared(ActualAccess.Authenticated),
          handler = Some(source),
          specSource = source,
          argumentSource = source
        )
      ),
      products = List(ActualProduct("AppointmentSummary", Nil, source)),
      declarations = List(
        ActualDeclaration(
          "LookupAppointmentResult",
          "app.LookupAppointmentResult",
          DeclarationKind.Object,
          source,
          isTopLevel = true
        ),
        ActualDeclaration(
          "LookupAppointmentQuery",
          "app.LookupAppointmentQuery",
          DeclarationKind.Object,
          source,
          isTopLevel = true
        )
      )
    )
    assert(
      !ContractDiff
        .compare(ContractFixtures.loadedContract(contract), declaredQuery)
        .exists(_.code == ContractCode.DerivedDtoNameCollision)
    )

    val pendingQuery = declaredQuery.copy(
      operations = Nil,
      declarations = declaredQuery.declarations.filter(_.ref == "LookupAppointmentResult")
    )
    assert(
      ContractDiff
        .compare(ContractFixtures.loadedContract(contract), pendingQuery)
        .exists(_.code == ContractCode.DerivedDtoNameCollision)
    )
  }

  test("pending scaffolding is idempotent for derived products") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-object-shape-scaffold-twice"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    ): Unit
    val first = Files.readString(root.resolve("shared/MarcelContractPending.scala"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(
        root,
        ContractFixtures.loadedContract(contract),
        AppContractSnapshot()
      )
    ): Unit
    assertEquals(Files.readString(root.resolve("shared/MarcelContractPending.scala")), first)
  }
