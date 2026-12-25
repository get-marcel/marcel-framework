package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.values.IntervalEnd
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

class ScaffoldContextSpec extends FunSuite:
  private val service =
    Entity("service", "Service", "Service", "A service", visibility = Visibility.Authenticated)
  private val reviewer =
    Entity("reviewer", "Reviewer", "Reviewer", "A reviewer", visibility = Visibility.Authenticated)
  private val professionalService =
    Entity(
      "professional-service",
      "Professional service",
      "ProfessionalService",
      "A service assignment",
      fields = List(
        Field("serviceId", "Service", ValueShape.Reference("service")),
        Field(
          "reviewerIds",
          "Reviewers",
          ValueShape.ListOf(ValueShape.Reference("reviewer"))
        ),
        Field("startsAt", "Starts at", ValueShape.DateTime),
        Field("metadata", "Metadata", ValueShape.JsonValue())
      ),
      visibility = Visibility.Authenticated
    )
  private val status =
    ContractEnum(
      "status",
      "Status",
      "Status",
      "Assignment status",
      NonEmptyList.of(EnumValue("open", "Open", "Open", "Open assignment"))
    )
  private val create =
    UseCase.Command(
      "create-professional-service",
      "Create professional service",
      "CreateProfessionalServiceCommand",
      args = List(
        Field("startsAt", "Starts at", ValueShape.DateTime),
        Field("payload", "Payload", ValueShape.JsonValue())
      ),
      effects = NonEmptyList.one(Effect.EmitEvent("ProfessionalServiceCreated"))
    )
  private val list =
    UseCase.ExternalQuery(
      "list-professional-services",
      "List professional services",
      "ListProfessionalServicesQuery",
      ValueShape.ListOf(ValueShape.Text())
    )
  private val contract =
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(
        entities = List(service, reviewer, professionalService),
        enums = List(status),
        roles = List(
          Role("admin", "Admin", "admin", "Administrator"),
          Role("admin-copy", "Admin copy", "admin", "Same scope"),
          Role("quality-review", "Quality review", "quality-review", "Reviewer")
        )
      ),
      domains = List(
        Domain("services", Some("Services"), None, List(create, list), Nil, Nil)
      )
    )

  private val serviceDeclaration =
    ActualDeclaration(
      "Service",
      "app.Service",
      DeclarationKind.CaseClass,
      SourceLocation("shared/Service.scala", 3),
      methods = List("name"),
      isTopLevel = true
    )
  private val appMainDeclaration =
    ActualDeclaration(
      "AppMain",
      "app.AppMain$",
      DeclarationKind.Object,
      SourceLocation("jvm/AppMain.scala", 5),
      methods = List("run"),
      isTopLevel = true
    )
  private val appScopeDeclaration =
    ActualDeclaration(
      "AppScope",
      "app.AppAccess$.AppScope",
      DeclarationKind.Enum,
      SourceLocation("shared/Access.scala", 6),
      enumCases = List("Admin")
    )
  private val createOperation =
    ActualOperation(
      create.ref,
      OperationKind.Command,
      Nil,
      None,
      SpecAccess.Uninspectable,
      handler = Some(SourceLocation("jvm/Handlers.scala", 10)),
      specSource = SourceLocation("shared/Commands.scala", 3),
      argumentSource = SourceLocation("shared/Commands.scala", 3)
    )
  private val snapshot =
    AppContractSnapshot(
      entities = List(ActualEntity("Service", Nil, serviceDeclaration.source)),
      operations = List(createOperation),
      declarations = List(serviceDeclaration, appMainDeclaration, appScopeDeclaration),
      handlers = List(
        ActualHandler(
          "CreateProfessionalServiceHandler",
          "app.CreateProfessionalServiceHandler$",
          List(create.ref),
          SourceLocation("jvm/Handlers.scala", 10),
          registered = true
        )
      )
    )
  private val diff = ScaffoldContext(ContractFixtures.loadedContract(contract), snapshot)

  test("apply builds the found and missing indexes") {
    assertEquals(diff.renderShape(ValueShape.Reference("user"), "Unused"), "RefTo[User]")
    assertEquals(diff.renderShape(ValueShape.Reference("service"), "Unused"), "RefTo[Service]")
    assertEquals(diff.renderShape(ValueShape.EnumRef("status"), "Unused"), "Status")
    assertEquals(
      diff.contract.scopes(Access.Scoped(NonEmptyList.of("quality-review"))),
      NonEmptyList.of("quality-review")
    )
    assertEquals(diff.existingEntityRefs, Set("Service"))
    assertEquals(diff.missingEntityRefs, Set("Reviewer", "ProfessionalService"))
    assertEquals(diff.missingEnumRefs, Set("Status"))
    assertEquals(diff.handlersByOperation(create.ref).registered, true)
  }

  test("a transition is declared when read, or when its entity has an unreadable lifecycle") {
    val source = SourceLocation("shared/Ticket.scala", 3)
    val finish = ActualTransition(
      "finish",
      List("Draft"),
      "Done",
      "TicketFinishCommand",
      ActualAccess.Authenticated
    )
    val scaffoldContext = ScaffoldContext(
      ContractFixtures.loadedContract(contract),
      AppContractSnapshot(
        lifecycles =
          List(ActualLifecycle("Ticket", "status", "Status", "Draft", List(finish), Nil, source)),
        unreadableLifecycleDeclarations = List(
          UnreadableLifecycleDeclaration(
            "Order",
            "Status",
            "approve",
            UnreadableLifecycleReason.ToNotCase,
            source
          )
        )
      )
    )
    assert(scaffoldContext.isTransitionPossiblyDeclared("Ticket", "finish"))
    assert(!scaffoldContext.isTransitionPossiblyDeclared("Ticket", "archive"))
    assert(scaffoldContext.isTransitionPossiblyDeclared("Order", "cancel"))
  }

  test("isDeclared consults only the compiled top-level inventory") {
    assert(diff.isDeclared("Service"))
    assert(!diff.isDeclared("AppScope"))
  }

  test("declaration returns the compiled top-level declaration") {
    assertEquals(diff.declaration("Service"), Some(serviceDeclaration))
    assertEquals(diff.declaration("Missing"), None)
  }

  test("a js/ declaration never wins a name over a shared/ or jvm/ one") {
    def summary(file: String): ActualDeclaration =
      ActualDeclaration(
        "Summary",
        "app.Summary",
        DeclarationKind.CaseClass,
        SourceLocation(file, 1),
        isTopLevel = true
      )
    val scaffoldContext = ScaffoldContext(
      ContractFixtures.loadedContract(contract),
      AppContractSnapshot(declarations =
        List(summary("js/Summary.scala"), summary("shared/Summary.scala"))
      )
    )
    assertEquals(scaffoldContext.declaration("Summary"), Some(summary("shared/Summary.scala")))
    val jvmOverJs = ScaffoldContext(
      ContractFixtures.loadedContract(contract),
      AppContractSnapshot(declarations = List(summary("js/A.scala"), summary("jvm/Z.scala")))
    )
    assertEquals(jvmOverJs.declaration("Summary"), Some(summary("jvm/Z.scala")))
  }

  test("a js/ AppScope enum never wins over the shared/ one") {
    def appScope(file: String): ActualDeclaration =
      ActualDeclaration(
        "AppScope",
        "app.AppAccess.AppScope",
        DeclarationKind.Enum,
        SourceLocation(file, 4)
      )
    val scaffoldContext = ScaffoldContext(
      ContractFixtures.loadedContract(contract),
      AppContractSnapshot(declarations =
        List(appScope("js/Scopes.scala"), appScope("shared/Access.scala"))
      )
    )
    assertEquals(scaffoldContext.appScopeDeclaration, Some(appScope("shared/Access.scala")))
  }

  test("renderField resolves contract entity references") {
    assertEquals(
      diff.renderField(Field("serviceId", "Service", ValueShape.Reference("service")), "Booking"),
      "RefTo[Service]"
    )
  }

  test("a reference to the system entity user renders as RefTo[User]") {
    assertEquals(
      diff.renderField(Field("ownerId", "Owner", ValueShape.Reference("user")), "Match"),
      "RefTo[User]"
    )
    assertEquals(
      diff.renderField(
        Field("judgeId", "Judge", ValueShape.Reference("user"), required = false),
        "Match"
      ),
      "Option[RefTo[User]]"
    )
  }

  test("user references get a forward resolver and never a back-reference on User") {
    val matchEntity = Entity(
      "match",
      "Match",
      "Match",
      "A game",
      fields = List(
        Field("creatorId", "Creator", ValueShape.Reference("user")),
        Field("opponentId", "Opponent", ValueShape.Reference("user"))
      ),
      ownership = Some(Ownership("creatorId")),
      visibility = Visibility.Authenticated
    )
    val withMatch =
      contract.copy(model = contract.model.copy(entities = matchEntity :: contract.model.entities))
    val scaffoldContext = ScaffoldContext(ContractFixtures.loadedContract(withMatch), snapshot)
    assertEquals(
      scaffoldContext.forwardAccessors(matchEntity).map(_.source),
      List(
        "def creator(using db: Db): Option[User] = creatorId.resolve",
        "def opponent(using db: Db): Option[User] = opponentId.resolve"
      )
    )
    assertEquals(scaffoldContext.backReferences("User"), Nil)
  }

  test("renderField wraps an optional field and names its object shape after its position") {
    assertEquals(
      diff.renderField(
        Field(
          "contact",
          "Contact",
          ValueShape.ObjectOf(List(Field("email", "Email", ValueShape.Text()))),
          required = false
        ),
        "Booking"
      ),
      "Option[BookingContact]"
    )
  }

  test("renderShape resolves contract enum references") {
    assertEquals(diff.renderShape(ValueShape.EnumRef("status"), "Unused"), "Status")
  }

  test("renderResult names a list result's element") {
    val slots = UseCase.ExternalQuery(
      "slots",
      "Slots",
      "SlotsQuery",
      result =
        ValueShape.ListOf(ValueShape.ObjectOf(List(Field("startAt", "Start", ValueShape.DateTime))))
    )
    assertEquals(diff.renderResult(slots), "List[SlotsItem]")
  }

  test("month shapes render YearMonth") {
    assertEquals(diff.renderShape(ValueShape.Month, "Unused"), "YearMonth")
  }

  test("an interval field renders its framework type in full") {
    assertEquals(
      List(
        Field("session", "Sessão", ValueShape.DateTimeInterval),
        Field("stay", "Estadia", ValueShape.DateInterval(IntervalEnd.Inclusive), required = false),
        Field("season", "Temporada", ValueShape.MonthInterval(IntervalEnd.Exclusive)),
        Field("hours", "Horário", ValueShape.TimeOfDayInterval)
      ).map(diff.renderFieldDeclaration(_, "Booking")),
      List(
        "session: marcel.values.DateTimeInterval",
        "stay: Option[marcel.values.DateInterval.Inclusive]",
        "season: marcel.values.MonthInterval.Exclusive",
        "hours: marcel.values.TimeOfDayInterval"
      )
    )
  }

  test("file shapes render the framework StoredFileRef type"):
    assertEquals(diff.renderShape(ValueShape.File, "Unused"), "marcel.entity.StoredFileRef")

  test("file-content shapes render the framework FileContent type"):
    assertEquals(diff.renderShape(ValueShape.FileContent, "Unused"), "marcel.forms.FileContent")

  test("week shapes render the framework YearWeek type"):
    assertEquals(diff.renderShape(ValueShape.Week, "Unused"), "marcel.values.YearWeek")

  test("date shapes render the imported LocalDate"):
    assertEquals(diff.renderShape(ValueShape.Date, "Unused"), "LocalDate")

  test("forwardAccessors renders resolvers as overloads when names also belong to fields") {
    assertEquals(
      diff.forwardAccessors(professionalService).map(_.name),
      List("service", "reviewers")
    )
    val collision = professionalService.copy(
      fields = List(
        Field("serviceId", "Service", ValueShape.Reference("service")),
        Field("service", "Service label", ValueShape.Text())
      )
    )
    assertEquals(diff.forwardAccessors(collision).map(_.name), List("service"))
  }

  test("an accessor whose contract name is a Scala keyword is emitted backticked") {
    val matchEntity =
      Entity("match", "Match", "Match", "A game", visibility = Visibility.Authenticated)
    val prediction = Entity(
      "prediction",
      "Prediction",
      "Prediction",
      "A predicted score",
      fields = List(Field("matchId", "Match", ValueShape.Reference("match"))),
      visibility = Visibility.Authenticated
    )
    val withMatch = contract.copy(
      model = contract.model.copy(entities = List(matchEntity, prediction))
    )
    val scaffoldContext = ScaffoldContext(ContractFixtures.loadedContract(withMatch), snapshot)
    assertEquals(
      scaffoldContext.forwardAccessors(prediction).map(_.source),
      List("def `match`(using db: Db): Option[Match] = matchId.resolve")
    )
    assertEquals(scaffoldContext.forwardAccessors(prediction).map(_.name), List("match"))
  }

  test("renderFieldDeclaration spells a keyword field name as a backticked identifier") {
    assertEquals(
      diff.renderFieldDeclaration(Field("type", "Type", ValueShape.Text()), "Match"),
      "`type`: String"
    )
    assertEquals(
      diff.renderFieldDeclaration(Field("kickoffAt", "Kickoff", ValueShape.DateTime), "Match"),
      "kickoffAt: Instant"
    )
  }

  test("backReferences returns the target-specific inverse accessors") {
    val serviceBackReference = diff.backReferences("Service").head
    assertEquals(serviceBackReference.name, "professionalServices")
    assert(serviceBackReference.source.contains("db.professionalServices.referencing"))
    assertEquals(diff.backReferences("Missing"), Nil)

    val targetWithCollidingField = service.copy(
      fields = List(Field("professionalServices", "Label", ValueShape.Text()))
    )
    val collisionContract = contract.copy(
      model = contract.model.copy(
        entities = targetWithCollidingField :: contract.model.entities.tail
      )
    )
    val collisionDiff =
      ScaffoldContext(ContractFixtures.loadedContract(collisionContract), snapshot)
    assertEquals(
      collisionDiff.backReferences("Service").map(_.name),
      List("professionalServices")
    )
  }

  test("scopeCases normalizes and deduplicates valid role scopes") {
    assertEquals(diff.scopeCases, List("Admin", "QualityReview"))
  }

  test("appScopeDeclaration finds the nested compiled enum") {
    assertEquals(diff.appScopeDeclaration, Some(appScopeDeclaration))
  }

  test("appMainDeclaration finds the top-level application object") {
    assertEquals(diff.appMainDeclaration, Some(appMainDeclaration))
  }
