package marcel.cli.contract.model

import cats.data.NonEmptyList
import io.circe.{CursorOp, Json}
import io.circe.syntax.*
import marcel.appaccess.ManagementReach
import marcel.cli.contract.*
import munit.FunSuite

/** Covers the header, the initialization gate and use-case variants. */
class ContractDocumentSpec extends FunSuite:
  private val happened = NonEmptyList.one(Effect.EmitEvent("Happened"))

  test("the canonical empty contract is not initialized") {
    assert(!ContractDocument.Empty.isInitialized)
  }

  test("a schemaVersion-only difference does not initialize a contract") {
    // Version changes do not initialize an otherwise empty contract.
    assert(!ContractDocument.Empty.copy(schemaVersion = 6).isInitialized)
  }

  private val bookingsHeader =
    ContractFixtures.appHeader("Bookings", "Manages bookings", IdentityMode.Mixed)

  test("a header initializes the contract") {
    assert(ContractDocument.Empty.copy(header = Some(bookingsHeader)).isInitialized)
  }

  test("a fresh contract encodes null app and description and no identity") {
    val json = ContractDocument.Empty.asJson
    assertEquals(json.hcursor.downField("app").focus, Some(Json.Null))
    assertEquals(json.hcursor.downField("description").focus, Some(Json.Null))
    assert(json.hcursor.downField("identity").failed, json)
    assertEquals(json.as[ContractDocument], Right(ContractDocument.Empty))
  }

  test("a header encodes as flat app, description and identity keys") {
    val headedDocument = ContractDocument.Empty.copy(header = Some(bookingsHeader))
    val json = headedDocument.asJson
    assertEquals(json.hcursor.get[String]("app"), Right("Bookings"))
    assertEquals(json.hcursor.get[String]("description"), Right("Manages bookings"))
    assertEquals(json.hcursor.get[String]("identity"), Right("mixed"))
    assertEquals(json.as[ContractDocument], Right(headedDocument))
  }

  test("a half-filled header fails to decode at the document root") {
    val fresh = ContractDocument.Empty.asJson
    val halfFilledHeaders = List(
      fresh.mapObject(_.add("app", "Bookings".asJson).add("description", "Books".asJson)),
      fresh.mapObject(_.add("identity", "logged-in".asJson)),
      fresh.mapObject(_.add("app", "Bookings".asJson).add("identity", "mixed".asJson))
    )
    halfFilledHeaders.foreach { json =>
      val decoded = json.as[ContractDocument]
      assert(decoded.left.exists(_.history.isEmpty), decoded)
    }
  }

  test("a blank app title or description fails to decode at its key") {
    val headedDocumentJson = ContractDocument.Empty.copy(header = Some(bookingsHeader)).asJson
    List("app", "description").foreach { key =>
      ContractFixtures.blankProse.foreach { blank =>
        val decoded = headedDocumentJson.mapObject(_.add(key, blank.asJson)).as[ContractDocument]
        assertEquals(
          decoded.left.map(_.history.collect { case CursorOp.DownField(name) => name }),
          Left(List(key)),
          decoded
        )
      }
    }
  }

  test("an explicit null identity fails to decode at the document root") {
    val nullIdentity = ContractDocument.Empty.asJson.mapObject(_.add("identity", Json.Null))
    val decoded = nullIdentity.as[ContractDocument]
    assert(decoded.left.exists(_.history.isEmpty), decoded)
  }

  test("a missing identity with null app and description decodes as no header") {
    val noIdentity = ContractDocument.Empty.asJson.mapObject(_.remove("identity"))
    assertEquals(noIdentity.as[ContractDocument].map(_.header), Right(None))
  }

  test("a full header still decodes with the null-identity check") {
    val headedDocumentJson = ContractDocument.Empty.copy(header = Some(bookingsHeader)).asJson
    assertEquals(headedDocumentJson.as[ContractDocument].map(_.header), Right(Some(bookingsHeader)))
  }

  test("an entity initializes the contract") {
    val model = ContractModel(entities =
      List(
        Entity("booking", "Booking", "Booking", "A booking", visibility = Visibility.Authenticated)
      )
    )
    assert(ContractDocument.Empty.copy(model = model).isInitialized)
  }

  test("an enum initializes the contract") {
    val model = ContractModel(enums =
      List(
        ContractEnum(
          "status",
          "Status",
          "Status",
          "State",
          NonEmptyList.of(EnumValue("open", "O", "O", ""))
        )
      )
    )
    assert(ContractDocument.Empty.copy(model = model).isInitialized)
  }

  test("a role initializes the contract") {
    val model = ContractModel(roles = List(Role("admin", "Admin", "admin", "Administrator")))
    assert(ContractDocument.Empty.copy(model = model).isInitialized)
  }

  test("a domain initializes the contract, even one with no cases") {
    val domain = Domain("bookings", Some("Bookings"), None, Nil, Nil, Nil)
    assert(ContractDocument.Empty.copy(domains = List(domain)).isInitialized)
  }

  private val bookingReminder = ContractTemporalRule(
    "booking-reminder",
    "Remind before the booking",
    "Reminds the customer one hour before the booking starts.",
    NonEmptyList.of("client-cancel"),
    "booking",
    "start-reminder",
    TemporalAnchor("startsAt"),
    AlreadyPast.FireNow,
    TemporalOffset
      .Shifted(TemporalDirection.Before, ContractFixtures.span(1, TemporalUnit.Hours)),
    Nil,
    TemporalAction.Emit(NonEmptyList.of(TemporalEmission("BookingStartingSoon")))
  )

  test("a temporal rule initializes the contract") {
    assert(ContractDocument.Empty.copy(temporalRules = List(bookingReminder)).isInitialized)
  }

  private val approvalPolicy = AccessPolicyDeclaration(
    EntryPolicyDeclaration.ApprovalRequired(List("member"), List("manager")),
    List(
      PeopleAuthorityDeclaration(
        "manager",
        canInvite = true,
        Nil,
        ManagementReach.WithinAssignableRoles
      )
    ),
    List("manager")
  )

  test("an access policy initializes the contract") {
    assert(ContractDocument.Empty.copy(accessPolicy = Some(approvalPolicy)).isInitialized)
  }

  test("an access policy spells the framework's modes and reaches in kebab-case") {
    val entries = List(
      EntryPolicyDeclaration.InviteOnly -> "invite-only",
      EntryPolicyDeclaration.OpenSignUp(List("member")) -> "open-sign-up",
      approvalPolicy.entry -> "approval-required"
    )
    entries.foreach { (entry, kind) =>
      assertEquals(AccessPolicyDeclaration.wireName(entry.mode), kind)
      val document = ContractDocument.Empty.copy(accessPolicy = Some(approvalPolicy.copy(entry)))
      val policy = document.asJson.hcursor.downField("accessPolicy")
      assertEquals(policy.downField("entry").get[String]("kind"), Right(kind))
      assertEquals(
        policy.downField("authorities").downN(0).get[String]("management"),
        Right("within-assignable-roles")
      )
      assertEquals(document.asJson.as[ContractDocument], Right(document))
    }
  }

  test("an absent access policy is left out, and an explicit null fails to decode") {
    assert(ContractDocument.Empty.asJson.hcursor.downField("accessPolicy").failed)
    val nullPolicy = ContractDocument.Empty.asJson.mapObject(_.add("accessPolicy", Json.Null))
    assert(nullPolicy.as[ContractDocument].left.exists(_.history.isEmpty))
  }

  test("a fully populated contract round-trips through its codec") {
    val slotResolution = ContractDecision.Resolution(
      "slot-release",
      Nil,
      NonBlankText.unsafe("When is a slot released?"),
      NonBlankText.unsafe("As soon as the booking is cancelled.")
    )
    val populated = ContractFixtures.valid.copy(
      temporalRules = List(bookingReminder),
      decisions = List(slotResolution)
    )
    assertEquals(populated.asJson.as[ContractDocument], Right(populated))
  }

  test("useCasePath answers each node's own path when cases share an id") {
    def command(id: String, title: String, subcases: List[UseCase] = Nil): UseCase.Command =
      UseCase.Command(id, title, "SomeCommand", happened, subcases = subcases)
    val first = command("repeated", "First")
    val nested = command("repeated", "Nested")
    val document = ContractDocument.Empty.copy(domains =
      List(
        Domain("first", None, None, List(command("other", "Other"), first), Nil, Nil),
        Domain("second", None, None, List(command("wrapper", "Wrapper", List(nested))), Nil, Nil)
      )
    )
    assertEquals(document.useCasePath(first), "domains[0].cases[1]")
    assertEquals(document.useCasePath(nested), "domains[1].cases[0].subcases[0]")
    val foreign = intercept[IllegalStateException](
      document.useCasePath(command("repeated", "Elsewhere"))
    )
    assert(foreign.getMessage.contains("use case 'repeated'"), foreign.getMessage)
    intercept[IllegalStateException](document.useCasePath(command("missing", "Missing"))): Unit
  }

  test("undeclared names its subject and likely cause as a programmer error") {
    val error = intercept[IllegalStateException](
      ContractDocument.undeclared("'ghost'", "it came from elsewhere")
    )
    assertEquals(
      error.getMessage,
      "'ghost' is not declared in this document: it came from elsewhere"
    )
  }

  test("positionedEntities pairs each entity with its path in declaration order") {
    def entity(id: String): Entity =
      Entity(id, id.capitalize, id, s"A $id", visibility = Visibility.Authenticated)
    val document = ContractDocument.Empty.copy(model =
      ContractModel(entities = List(entity("booking"), entity("room")))
    )
    assertEquals(
      document.positionedEntities.map((entity, path) => entity.id -> path),
      List("booking" -> "model.entities[0]", "room" -> "model.entities[1]")
    )
  }

  test("positionedEnums pairs each enum with its path in declaration order") {
    def enumeration(id: String): ContractEnum =
      ContractEnum(id, id.capitalize, id, id, NonEmptyList.of(EnumValue("open", "O", "O", "")))
    val document = ContractDocument.Empty.copy(model =
      ContractModel(enums = List(enumeration("status"), enumeration("priority")))
    )
    assertEquals(
      document.positionedEnums.map((enumeration, path) => enumeration.id -> path),
      List("status" -> "model.enums[0]", "priority" -> "model.enums[1]")
    )
  }

  test("positionedRules and positionedDiagrams pair each with its path across domains") {
    def rule(id: String): Rule =
      Rule(id, id, None, Nil, RuleSeverity.Warning, Enforcement.Advisory)
    def diagram(id: String): Diagram =
      Diagram(id, DiagramType.Flow, id, None, Nil, "graph TD")
    val document = ContractDocument.Empty.copy(domains =
      List(
        Domain("first", None, None, Nil, List(rule("a"), rule("b")), List(diagram("x"))),
        Domain("second", None, None, Nil, List(rule("c")), List(diagram("y"), diagram("z")))
      )
    )
    assertEquals(
      document.positionedRules.map((rule, path) => rule.id -> path),
      List(
        "a" -> "domains[0].rules[0]",
        "b" -> "domains[0].rules[1]",
        "c" -> "domains[1].rules[0]"
      )
    )
    assertEquals(
      document.positionedDiagrams.map((diagram, path) => diagram.id -> path),
      List(
        "x" -> "domains[0].diagrams[0]",
        "y" -> "domains[1].diagrams[0]",
        "z" -> "domains[1].diagrams[1]"
      )
    )
  }

  test("positionedTemporalRules pairs each temporal rule with its path in order") {
    val document = ContractDocument.Empty.copy(temporalRules =
      List(bookingReminder, bookingReminder.copy(id = "booking-follow-up"))
    )
    assertEquals(
      document.positionedTemporalRules.map((rule, path) => rule.id -> path),
      List("booking-reminder" -> "temporalRules[0]", "booking-follow-up" -> "temporalRules[1]")
    )
  }

  test("positionedCases walks every depth, subcases right after their parent") {
    def command(id: String, subcases: List[UseCase] = Nil): UseCase.Command =
      UseCase.Command(id, id, "SomeCommand", happened, subcases = subcases)
    val document = ContractDocument.Empty.copy(domains =
      List(
        Domain("first", None, None, List(command("alone")), Nil, Nil),
        Domain(
          "second",
          None,
          None,
          List(command("parent", List(command("child", List(command("grandchild")))))),
          Nil,
          Nil
        )
      )
    )
    assertEquals(
      document.positionedCases.map((useCase, path) => useCase.id -> path),
      List(
        "alone" -> "domains[0].cases[0]",
        "parent" -> "domains[1].cases[0]",
        "child" -> "domains[1].cases[0].subcases[0]",
        "grandchild" -> "domains[1].cases[0].subcases[0].subcases[0]"
      )
    )
  }

  private val peek = UseCase.ExternalQuery("peek", "Peek", "PeekQuery", ValueShape.Bool)
  private val book = UseCase.Command(
    "book",
    "Book",
    "BookCommand",
    happened,
    args = List(Field("day", "Day", ValueShape.Date)),
    subcases = List(peek)
  )
  private val slots = UseCase.ExternalQuery(
    "slots",
    "Slots",
    "SlotsQuery",
    ValueShape.TimeOfDay,
    args = List(Field("day", "Day", ValueShape.Date))
  )
  private val openSlots = UseCase.LiveQuery(
    "open-slots",
    "Open slots",
    "OpenSlotsQuery",
    ValueShape.Integer(),
    args = List(Field("day", "Day", ValueShape.Date))
  )
  private val home =
    UseCase.Navigation("home", "Home", "HomePage", "/", uses = List("slots", "open-slots"))
  private val homeJson = (home: UseCase).asJson
  private val withEveryVariant = ContractDocument.Empty.copy(domains =
    List(Domain("main", None, None, List(book, slots, openSlots, home), Nil, Nil))
  )

  test("use cases split by variant, subcases included, in declaration order") {
    assertEquals(withEveryVariant.commands, List(book))
    assertEquals(withEveryVariant.operations, List(book, peek, slots, openSlots))
    assertEquals(withEveryVariant.navigations, List(home))
  }

  test("each use case round-trips through JSON under its own type") {
    List[(UseCase, String)](
      book -> "command",
      slots -> "external-query",
      openSlots -> "live-query",
      home -> "navigation"
    )
      .foreach { (useCase, useCaseType) =>
        val json = useCase.asJson
        assertEquals(json.hcursor.get[String]("type"), Right(useCaseType))
        assertEquals(json.as[UseCase], Right(useCase))
      }
  }

  test("an unknown use-case type does not decode") {
    val json = homeJson.mapObject(_.add("type", "screen".asJson))
    assertEquals(
      json.as[UseCase].left.map(_.message),
      Left("expected one of command, external-query, live-query, navigation, got 'screen'")
    )
  }

  test("an operation's kind names its variant") {
    assertEquals(book.kind, OperationKind.Command)
    assertEquals(slots.kind, OperationKind.ExternalQuery)
    assertEquals(openSlots.kind, OperationKind.LiveQuery)
  }

  test("each use case answers the type it is written under") {
    assertEquals(book.useCaseType, UseCase.Type.Command)
    assertEquals(slots.useCaseType, UseCase.Type.ExternalQuery)
    assertEquals(openSlots.useCaseType, UseCase.Type.LiveQuery)
    assertEquals(home.useCaseType, UseCase.Type.Navigation)
  }

  test("a page keeps every access but owner through JSON") {
    List[PageAccess](
      Access.Public,
      Access.Authenticated,
      Access.Scoped(NonEmptyList.of("staff")),
      Access.Custom("staffOnly")
    ).foreach { pageAccess =>
      val page: UseCase = home.copy(access = pageAccess)
      assertEquals(page.asJson.as[UseCase], Right(page))
    }
  }

  test("a variant has no codec of its own, so none drops the type") {
    assert(compileErrors("book.asJson").contains("No given instance"))
    assert(compileErrors("homeJson.as[UseCase.Navigation]").contains("No given instance"))
  }

  test("a navigation with owner access does not decode") {
    val ownerAccess = (Access.Owner("id", "booking"): Access).asJson
    val decoded = homeJson.mapObject(_.add("access", ownerAccess)).as[UseCase]
    assert(decoded.left.exists(_.getMessage.contains("cannot have 'owner' access")), decoded)
  }

  test("a navigation with owner access cannot be built") {
    val errors = compileErrors(
      """UseCase.Navigation("home", "Home", "HomePage", "/", access = Access.Owner("id", "b"))"""
    )
    assert(errors.contains("PageAccess"), errors)
  }
