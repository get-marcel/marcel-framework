package marcel.cli.scaffold

import marcel.cli.commands.{AppScaffoldCommand, ContractValidateCommand}
import marcel.cli.compile.*
import marcel.cli.contract.*
import marcel.cli.contract.load.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import cats.data.NonEmptyList
import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import scala.concurrent.duration.*

final class PendingScaffoldCompileSpec extends FunSuite:
  override val munitTimeout: Duration = 10.minutes

  private final case class Fixture(
      name: String,
      assertions: Path => Unit,
      expectsPending: Boolean = true,
      scenarioSuite: Option[String] = None,
      frozenEntities: Option[String] = None
  )

  private val fixtures = List(
    Fixture(
      "datetime",
      root =>
        val shared = Files.readString(root.resolve("shared/MarcelContractPending.scala"))
        val handlers = Files.readString(root.resolve("jvm/MarcelContractPendingHandlers.scala"))
        assert(
          shared.contains("import java.time.{Instant, LocalDate, LocalTime, YearMonth}"),
          shared
        )
        assert(shared.contains("import io.circe.Json"), shared)
        assert(handlers.contains("import io.circe.Json"), handlers)
        assert(shared.contains("case class ListWindowSlotsItem("), shared)
        assert(shared.contains("case class ListWindowSlotsQueryFilter("), shared)
        assert(shared.contains("case class WindowSummaryResult("), shared)
        assert(shared.contains("case class WindowSummaryResultOwner("), shared)
        assert(
          shared.contains(
            "case class WindowTimes(\n    startAt: Instant,\n    opensAt: LocalTime\n) " +
              "extends PatchShape[AvailabilityWindow] derives PatchSchema"
          ),
          shared
        )
        assert(shared.contains("window: marcel.entity.Patch[WindowTimes]"), shared)
        assert(shared.contains("case class SlotNoteAuthor("), shared)
        assert(shared.contains("case class SlotNoteAuthorContact("), shared)
        assert(shared.contains("reviewer: Option[SlotNoteReviewer]"), shared)
        assert(shared.contains("revisions: List[SlotNoteRevisions]"), shared)
        assert(
          handlers.contains("Either[OperationError, List[ListWindowSlotsItem]] = ???"),
          handlers
        )
    ),
    Fixture(
      "scoped",
      root =>
        val access = Files.readString(root.resolve("shared/Access.scala"))
        val appMain = Files.readString(root.resolve("jvm/AppMain.scala"))
        val entities = Files.readString(root.resolve("shared/Entities.scala"))
        assert(
          entities.contains(
            "access = AccessRule.requireScope[Any, Ticket](AppAccess.AppScope.Admin)"
          ),
          entities
        )
        val copy = Files.readString(root.resolve("shared/Copy.scala"))
        assert(access.contains("enum AppScope extends MarcelScope derives ScopeRegistry"), access)
        assert(access.contains("import app.Copy.given"), access)
        assert(access.contains("case Admin"), access)
        assert(
          copy.contains(
            "given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]"
          ),
          copy
        )
        assert(
          appMain.contains(
            "override def scopeRegistry: ScopeRegistry[?] = summon[ScopeRegistry[AppAccess.AppScope]]"
          ),
          appMain
        )
    ),
    Fixture("reference", assertReferenceAccessors, expectsPending = false),
    Fixture("user-reference", assertUserReferenceScaffold),
    Fixture("owned", assertOwnedScaffold, scenarioSuite = Some("OwnedNoteScenarioSpec")),
    Fixture("keyword-reference", assertKeywordAndSchemaBoundedAccessors),
    Fixture("framework-namesakes", assertFrameworkNamesakes),
    Fixture(
      "combined",
      root =>
        val pending = Files.readString(root.resolve("shared/MarcelContractPending.scala"))
        val access = Files.readString(root.resolve("shared/Access.scala"))
        val entities = Files.readString(root.resolve("shared/Entities.scala"))
        val pages = Files.readString(root.resolve("js/pages/MarcelContractPendingPages.scala"))
        assert(pages.startsWith("//> using target.platform scala-js\n"), pages)
        assert(pages.contains("object ServicesPage:"), pages)
        assert(
          pages.contains(
            "    // TODO: edit through RescheduleProfessionalServiceCommand.form.editing.\n"
          ),
          pages
        )
        val commands = Files.readString(root.resolve("shared/Commands.scala"))
        assert(
          (commands + pending).contains(
            "case class ServiceStart(\n    startAt: Instant\n) " +
              "extends PatchShape[ProfessionalService] derives PatchSchema"
          ),
          commands + pending
        )
        assert(
          pending.contains("import java.time.{Instant, LocalDate, LocalTime, YearMonth}"),
          pending
        )
        assert(pending.contains("import io.circe.Json"), pending)
        assert(access.contains("case Admin"), access)
        assert(entities.contains("def professionalServices(using db: Db)"), entities)
        assert(!entities.contains("LiveQuery"), entities)
        assert(
          pending.contains(
            "object CountOpenServicesQuery extends LiveQuerySpec[Schema, AuthContext, " +
              "CountOpenServicesQuery, Unit, Long]:"
          ),
          pending
        )
        assert(
          pending.contains(
            "object ListOwnServicesQuery extends LiveQuerySpec[Schema, AuthContext, " +
              "ListOwnServicesQuery, User, List[ListOwnServicesItem]]:"
          ),
          pending
        )
      ,
      frozenEntities = Some("entities-before-live-query.fixture")
    )
  )

  private def assertUserReferenceScaffold(root: Path): Unit =
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    val commands = Files.readString(root.resolve("shared/Commands.scala"))
    assert(entities.contains("@ownedBy(\"creatorId\")"), entities)
    assert(entities.contains("    creatorId: RefTo[User],\n    opponentId: RefTo[User]"), entities)
    assert(
      entities.contains("def creator(using db: Db): Option[User] = creatorId.resolve"),
      entities
    )
    assert(
      entities.contains("def opponent(using db: Db): Option[User] = opponentId.resolve"),
      entities
    )
    assert(
      entities.contains("case class NewMatch(\n    opponentId: RefTo[User],\n    title: String"),
      entities
    )
    assert(commands.contains("case class OpenMatchCommand(\n    opponentId: RefTo[User]"), commands)

  private def assertOwnedScaffold(root: Path): Unit =
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    val access = Files.readString(root.resolve("shared/Access.scala"))
    val commands = Files.readString(root.resolve("shared/Commands.scala"))
    assert(entities.contains("case class Schema(notes: Note)"), entities)
    assert(entities.contains("@ownedBy(\"authorId\")"), entities)
    assert(access.contains("ReadRule.sameUser[Schema, AuthContext, Note](_.authorId)"), access)
    assert(access.contains("WriteRule.ownedBy[Note]"), access)
    assert(!access.contains("import marcel.entity.ownedBy"), access)
    List("CreateNoteCommand", "DeleteNoteCommand").foreach { ref =>
      assert(commands.contains(s"object $ref extends Authed[$ref]:"), commands)
    }
    val pending = Files.readString(root.resolve("shared/MarcelContractPending.scala"))
    assert(pending.contains("override def onConflict: OnConflict = ???"), pending)
    assert(!commands.contains("authorId"), commands)
    val policies = Files.readString(root.resolve("shared/ContractPolicies.scala"))
    assert(!policies.contains("withPending"), policies)

  private def assertFrameworkNamesakes(root: Path): Unit =
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    val pending = Files.readString(root.resolve("shared/MarcelContractPending.scala"))
    assert(
      entities.contains("enum ContactChannel derives EnumCodec:\n  case Email, Phone"),
      entities
    )
    assert(entities.contains("    resolve: String"), entities)
    assert(pending.contains("List(Ticket.finish.draft(args.id))"), pending)
    assert(pending.contains("import marcel.rules.*"), pending)
    assert(pending.contains("front: marcel.forms.FileContent"), pending)
    assert(pending.contains("back: Option[marcel.forms.FileContent]"), pending)
    List(entities, pending).foreach { source =>
      assert(!source.contains("marcel.values.Email"), source)
      assert(!source.contains("marcel.entity.resolve"), source)
    }

  private def assertKeywordAndSchemaBoundedAccessors(root: Path): Unit =
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(entities.contains("`type`: String"), entities)
    assert(entities.contains("case class Schema(matchs: Match, predictions: Prediction)"), entities)
    assert(
      entities.contains("def `match`(using db: Db): Option[Match] = matchId.resolve"),
      entities
    )
    assert(entities.contains("db.predictions.referencing(_.matchId, this.id)"), entities)
    val commands = Files.readString(root.resolve("shared/Commands.scala"))
    assert(commands.contains("`type` = args.`type`"), commands)

  private def assertReferenceAccessors(root: Path): Unit =
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(
      entities.contains("def service(using db: Db): Option[Service] = serviceId.resolve"),
      entities
    )
    assert(
      entities.contains("def professionalServices(using db: Db): List[ProfessionalService] ="),
      entities
    )
    assert(
      entities.contains("professionalServices: String"),
      entities
    )
    assert(
      entities.contains("db.professionalServices.referencing(_.serviceId, this.id)"),
      entities
    )
    assert(
      entities.contains(
        "def professional(using db: Db): Option[Professional] = professionalId.resolve"
      ),
      entities
    )
    assert(
      entities.contains("db.professionalServices.referencing(_.professionalId, this.id)"),
      entities
    )

  private def scaffoldReferenceFixture(snapshot: AppContractSnapshot)(
      assertions: String => Unit
  ): Unit =
    val repository = Path.of(".").toAbsolutePath.normalize
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-pending-reference-render"))
    try
      val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
      Files.createDirectories(studio)
      Files.copy(
        repository.resolve(
          "marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json"
        ),
        workspace.appContract
      )
      Files.copy(
        repository.resolve("framework/contract/app-contract.schema.json"),
        studio.resolve("app-contract.schema.json")
      )
      val loaded = ContractLoader.load(workspace) match
        case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
        case Right(value) => value

      ScaffoldFixtures.cleanScaffold(
        SourceScaffolder.addMissing(workspace, loaded.contract, snapshot)
      )
      assertions(
        Files.readString(workspace.resolve(SourceRoot.Shared.path("MarcelContractPending.scala")))
      )
    finally deleteTree(workspace.root)

  test("a pending entity gets its forward resolvers whatever the Schema carries") {
    scaffoldReferenceFixture(AppContractSnapshot()) { pending =>
      assert(pending.contains("def service(using db: Db): Option[Service] = serviceId.resolve"))
      assert(
        pending.contains(
          "def professional(using db: Db): Option[Professional] = professionalId.resolve"
        )
      )
    }
  }

  test("a pending entity carries no inverse accessor: it is in no Schema to read one from") {
    scaffoldReferenceFixture(AppContractSnapshot()) { pending =>
      assert(!pending.contains("db.professionalServices"), pending)
    }
    scaffoldReferenceFixture(
      AppContractSnapshot(schemaLabels =
        List(ActualSchemaLabel("ProfessionalService", "professionalServices"))
      )
    ) { pending =>
      assert(!pending.contains("db.professionalServices"), pending)
    }
  }

  test(
    "legacy-named AppContract fixtures generate pending scaffolds that compile on both platforms"
  ) {
    val repository = Path.of(".").toAbsolutePath.normalize
    val framework = repository.resolve("framework")
    FixtureRuns.runInParallel(fixtures) { fixture =>
      val root = Files.createTempDirectory(s"marcel-${fixture.name}-scaffold")
      val workspace = WorkspaceLayout(root)
      try
        ScaffoldFixtures.copyTree(framework.resolve(".skeleton"), root)
        fixture.frozenEntities.foreach { name =>
          Files.copy(
            repository.resolve(s"marcel-cli/test/fixtures/pending-scaffold/$name"),
            root.resolve("shared/Entities.scala"),
            StandardCopyOption.REPLACE_EXISTING
          )
        }
        FrameworkJars.renderDevProject(root)
        if fixture.name == "scoped" then Files.delete(root.resolve("shared/ContractAccess.scala"))
        Files.copy(
          repository.resolve(
            s"marcel-cli/test/fixtures/pending-scaffold/${fixture.name}.use-cases.json"
          ),
          workspace.appContract,
          StandardCopyOption.REPLACE_EXISTING
        )
        Files.copy(
          framework.resolve("contract/app-contract.schema.json"),
          workspace.resolve(s"${WorkspaceLayout.StudioDirectory}/app-contract.schema.json"),
          StandardCopyOption.REPLACE_EXISTING
        )

        val validation = ContractValidateCommand.run(workspace)
        assertEquals(
          validation.status,
          ReportStatus.Clean,
          clues(fixture.name, validation.asJson.spaces2)
        )

        val synced = AppScaffoldCommand.run(workspace)
        assertEquals(
          synced.status,
          ReportStatus.Changed,
          clues(fixture.name, synced.asJson.spaces2)
        )
        if fixture.expectsPending then
          assert(synced.pending.nonEmpty, clues(fixture.name, synced.asJson.spaces2))
        else assertEquals(synced.pending, Nil, clues(fixture.name, synced.asJson.spaces2))
        fixture.assertions(root)
        compile(root, Platform.Jvm, fixture.name)
        compile(root, Platform.ScalaJs, fixture.name)
        if fixture.name == "combined" then assertJvmSeesEverySharedFact(root)
        fixture.scenarioSuite.foreach(suite => addScenario(root, repository, fixture.name, suite))
        runSchemaSelfCheck(root)
        compileTestSources(root, "scala-js")
        fixture.scenarioSuite.foreach(suite => runJvmSuite(root, s"app.$suite"))

        if fixture.name == "scoped" then
          val contractWithoutReviewer =
            Files.readString(workspace.appContract, StandardCharsets.UTF_8)
          addReviewerRole(workspace.appContract)
          val evolvedValidation = ContractValidateCommand.run(workspace)
          assertEquals(
            evolvedValidation.status,
            ReportStatus.Clean,
            clues("scoped role evolution", evolvedValidation.asJson.spaces2)
          )
          val evolved = AppScaffoldCommand.run(workspace)
          assertEquals(
            evolved.status,
            ReportStatus.Changed,
            clues("scoped role evolution", evolved.asJson.spaces2)
          )
          val access = Files.readString(root.resolve("shared/Access.scala"))
          assert(access.contains("case Reviewer"), access)
          val declared = Files.readString(root.resolve("shared/ContractAccess.scala"))
          assert(declared.contains("AppAccess.AppScope.Reviewer.permission"), declared)
          compile(root, Platform.Jvm, "scoped role evolution")
          compile(root, Platform.ScalaJs, "scoped role evolution")
          compileTestSources(root, "jvm")
          compileTestSources(root, "scala-js")
          assertReadAccess(workspace)

          Files.writeString(workspace.appContract, contractWithoutReviewer): Unit
          Files.writeString(
            root.resolve("shared/Access.scala"),
            access.replace("    case Reviewer\n", "")
          ): Unit
          val removed = AppScaffoldCommand.run(workspace)
          assertEquals(
            removed.status,
            ReportStatus.Changed,
            clues("scoped role removal", removed.asJson.spaces2)
          )
          val withoutReviewer = Files.readString(root.resolve("shared/ContractAccess.scala"))
          assert(!withoutReviewer.contains("Reviewer"), withoutReviewer)
          compile(root, Platform.Jvm, "scoped role removal")

        val repeated = AppScaffoldCommand.run(workspace)
        assertEquals(repeated.changes, Nil, clues(fixture.name, repeated.asJson.spaces2))
        val expectedRepeated =
          if fixture.expectsPending then ReportStatus.Conflict else ReportStatus.Clean
        assertEquals(
          repeated.status,
          expectedRepeated,
          clues(fixture.name, repeated.asJson.spaces2)
        )

        if fixture.name == "keyword-reference" then
          val entitiesPath = root.resolve("shared/Entities.scala")
          val relabelled = Files
            .readString(entitiesPath, StandardCharsets.UTF_8)
            .replace("predictions", "forecasts")
          assert(relabelled.contains("Schema(matchs: Match, forecasts: Prediction)"), relabelled)
          Files.writeString(entitiesPath, relabelled): Unit
          val afterRelabelling = AppScaffoldCommand.run(workspace)
          assertEquals(
            afterRelabelling.changes,
            Nil,
            clues("relabelled Schema", afterRelabelling.asJson.spaces2)
          )
          assertEquals(
            afterRelabelling.status,
            expectedRepeated,
            clues("relabelled Schema", afterRelabelling.asJson.spaces2)
          )

        if fixture.name == "datetime" then
          registerSlotNote(root)
          runSchemaSelfCheck(root)
          assertEquals(stalePolicyFiles(root), Nil)
      finally deleteTree(root)
    }
  }

  test(
    "a scaffold into a file without a needed import keeps its imports and fails naming the type"
  ) {
    val repository = Path.of(".").toAbsolutePath.normalize
    val framework = repository.resolve("framework")
    val root = Files.createTempDirectory("marcel-missing-import-scaffold")
    val workspace = WorkspaceLayout(root)
    val entitiesPath = root.resolve("shared/Entities.scala")
    def importLines: List[String] =
      Files
        .readString(entitiesPath, StandardCharsets.UTF_8)
        .linesIterator
        .filter(_.startsWith("import "))
        .toList
    try
      ScaffoldFixtures.copyTree(framework.resolve(".skeleton"), root)
      FrameworkJars.renderDevProject(root)
      val skeletonEntities = Files.readString(entitiesPath, StandardCharsets.UTF_8)
      assert(skeletonEntities.contains("import marcel.values.*\n"), skeletonEntities)
      Files.writeString(
        entitiesPath,
        skeletonEntities.replace("import marcel.values.*\n", "")
      ): Unit
      Files.copy(
        repository.resolve("marcel-cli/test/fixtures/pending-scaffold/owned.use-cases.json"),
        workspace.appContract,
        StandardCopyOption.REPLACE_EXISTING
      )
      Files.copy(
        framework.resolve("contract/app-contract.schema.json"),
        workspace.resolve(s"${WorkspaceLayout.StudioDirectory}/app-contract.schema.json"),
        StandardCopyOption.REPLACE_EXISTING
      )
      val importsBefore = importLines

      val report = AppScaffoldCommand.run(workspace)
      assertEquals(report.status, ReportStatus.CompileError, clues(report.asJson.spaces2))
      assert(
        report.compilerOutput.exists(_.contains("Not found: type NonEmptyString")),
        clues(report.compilerOutput)
      )
      assert(report.changes.exists(_.path == "shared/Entities.scala"), clues(report.changes))
      assertEquals(importLines, importsBefore)
      val entities = Files.readString(entitiesPath, StandardCharsets.UTF_8)
      assert(entities.contains("    title: NonEmptyString,"), entities)
    finally deleteTree(root)
  }

  test(
    "a Copy catalog that refuses the role copy stops the scaffold, and a rerun after its fix succeeds"
  ) {
    val repository = Path.of(".").toAbsolutePath.normalize
    val framework = repository.resolve("framework")
    val root = Files.createTempDirectory("marcel-refused-roles-scaffold")
    val workspace = WorkspaceLayout(root)
    val copyPath = root.resolve("shared/Copy.scala")
    def read(relativePath: String): String =
      Files.readString(root.resolve(relativePath), StandardCharsets.UTF_8)
    try
      ScaffoldFixtures.copyTree(framework.resolve(".skeleton"), root)
      FrameworkJars.renderDevProject(root)
      Files.copy(
        repository.resolve("marcel-cli/test/fixtures/pending-scaffold/scoped.use-cases.json"),
        workspace.appContract,
        StandardCopyOption.REPLACE_EXISTING
      )
      Files.copy(
        framework.resolve("contract/app-contract.schema.json"),
        workspace.resolve(s"${WorkspaceLayout.StudioDirectory}/app-contract.schema.json"),
        StandardCopyOption.REPLACE_EXISTING
      )
      val skeletonCopy = read("shared/Copy.scala")
      Files.writeString(copyPath, ScaffoldFixtures.crowdedCopy(skeletonCopy)): Unit
      val skeletonSources =
        List("shared/Access.scala", "shared/Entities.scala", "jvm/AppMain.scala").map(read)

      val refused = AppScaffoldCommand.run(workspace)
      assertEquals(
        refused.issues
          .filter(_.code == DriftCode.ScaffoldEditUnsupported)
          .map(_.path),
        List("shared/Copy.scala"),
        clues(refused.asJson.spaces2)
      )
      assertEquals(
        List("shared/Access.scala", "shared/Entities.scala", "jvm/AppMain.scala").map(read),
        skeletonSources
      )
      assert(!read("shared/ContractAccess.scala").contains("AppAccess.AppScope.Admin"))
      compile(root, Platform.Jvm, "refused-roles")

      Files.writeString(copyPath, skeletonCopy): Unit
      val retried = AppScaffoldCommand.run(workspace)
      assertEquals(retried.status, ReportStatus.Changed, clues(retried.asJson.spaces2))
      assert(read("shared/Access.scala").contains("case Admin"))
      assert(read("shared/Copy.scala").contains("given appScope: EnumCopy[AppAccess.AppScope]"))
      assert(read("shared/ContractAccess.scala").contains("AppAccess.AppScope.Admin"))
      compile(root, Platform.Jvm, "refused-roles")
    finally deleteTree(root)
  }

  test("a role enum added beside a moved entity and a shadowing Copy still compiles") {
    val repository = Path.of(".").toAbsolutePath.normalize
    val framework = repository.resolve("framework")
    val root = Files.createTempDirectory("marcel-shifted-roles-scaffold")
    val workspace = WorkspaceLayout(root)
    def read(relativePath: String): String =
      Files.readString(root.resolve(relativePath), StandardCharsets.UTF_8)
    def write(relativePath: String, source: String): Unit =
      Files.writeString(root.resolve(relativePath), source): Unit
    def scaffold(contract: Json): ContractReport =
      write(WorkspaceLayout.AppContractFile, contract.spaces2)
      val report = AppScaffoldCommand.run(workspace)
      assertEquals(report.status, ReportStatus.Changed, clues(report.asJson.spaces2))
      assertEquals(
        report.issues.filter(_.code == DriftCode.ScaffoldEditUnsupported),
        Nil,
        clues(report.asJson.spaces2)
      )
      report
    try
      ScaffoldFixtures.copyTree(framework.resolve(".skeleton"), root)
      FrameworkJars.renderDevProject(root)
      Files.copy(
        framework.resolve("contract/app-contract.schema.json"),
        workspace.resolve(s"${WorkspaceLayout.StudioDirectory}/app-contract.schema.json"),
        StandardCopyOption.REPLACE_EXISTING
      )
      write(
        "shared/Access.scala",
        read("shared/Access.scala").replace(
          "object AppAccess:\n",
          "object AppAccess:\n  object Copy:\n    given localAnswer: Int = 42\n" +
            "  import Copy.given\n  def answer: Int = summon[Int]\n\n"
        )
      )
      val reference = io.circe.parser
        .parse(
          Files.readString(
            repository.resolve("marcel-cli/test/fixtures/pending-scaffold/reference.use-cases.json")
          )
        )
        .fold(failure => fail(failure.toString), identity)
      val model = reference.hcursor.downField("model")
      val withoutChild = model
        .downField("entities")
        .withFocus(
          _.mapArray(_.filterNot(_.hcursor.get[String]("ref").contains("ProfessionalService")))
        )
        .top
        .getOrElse(fail("reference fixture has no model.entities"))
      scaffold(withoutChild): Unit

      val entities = read("shared/Entities.scala")
      val professional = declarationSources(entities, "Professional")
      assertEquals(professional.size, 2, entities)
      write("shared/Entities.scala", professional.foldLeft(entities)(_.replace(_, "")))
      write(
        "shared/Access.scala",
        professional.foldLeft(read("shared/Access.scala"))((source, declaration) =>
          source + "\n" + declaration.replace("Instant", "java.time.Instant")
        )
      )

      val withRole = model
        .withFocus(
          _.mapObject(
            _.add(
              "roles",
              Json.arr(
                Json.obj(
                  "id" -> Json.fromString("admin"),
                  "title" -> Json.fromString("Administrator"),
                  "scope" -> Json.fromString("admin"),
                  "description" -> Json.fromString("Administers the catalog.")
                )
              )
            )
          )
        )
        .top
        .getOrElse(fail("reference fixture has no model"))
      scaffold(withRole): Unit
      val access = read("shared/Access.scala")
      assert(
        access.contains("\n  import app.Copy.given\n\n  enum AppScope extends MarcelScope"),
        access
      )
      val movedTarget = access.substring(access.indexOf("case class Professional("))
      assert(
        movedTarget.contains("def professionalServices(using db: Db): List[ProfessionalService]"),
        access
      )
      compile(root, Platform.Jvm, "shifted-roles")
    finally deleteTree(root)
  }

  test("every pending file is created, then appended to under its first imports, and compiles") {
    def enumeration(id: String, ref: String, values: String*): ContractEnum =
      val cases = values.toList.map(value => EnumValue(value.toLowerCase, value, value, s"$value."))
      ContractEnum(id, ref, ref, s"The $ref kinds.", NonEmptyList.fromListUnsafe(cases))
    def lifecycleEntity(id: String, ref: String, statusEnum: String, transition: Transition) =
      Entity(
        id,
        ref,
        ref,
        s"A $id with a lifecycle.",
        List(
          Field("status", "Status", ValueShape.EnumRef(statusEnum)),
          Field("dueAt", "Due", ValueShape.DateTime)
        ),
        visibility = Visibility.Authenticated,
        lifecycle = Some(Lifecycle("status", statusEnum, "open", List(transition))),
        recordKind = RecordKind.LifecycleRecord
      )
    def emission(ref: String) = NonEmptyList.of(TemporalEmission(ref))
    def temporalRule(id: String, key: String, action: TemporalAction) =
      ContractTemporalRule(
        id,
        "Remind",
        "Reminds before the deadline.",
        NonEmptyList.of("remind-ticket"),
        "ticket",
        key,
        TemporalAnchor("dueAt"),
        AlreadyPast.Skip,
        action = action
      )
    val staffOnly =
      Rule("staff-only", "Staff only", None, Nil, RuleSeverity.Warning, Enforcement.Advisory)
    def ruledOrphanTransition(id: String, ref: String) =
      Transition(id, NonEmptyList.of("open"), "done", ref, rules = List(staffOnly.id))
    val slotKind = enumeration("slot-kind", "SlotKind", "Morning", "Evening")
    val slot = Entity(
      "slot",
      "Slot",
      "Slot",
      "A slot with a structured author, so it stays pending.",
      List(
        Field("day", "Day", ValueShape.Date),
        Field("kind", "Kind", ValueShape.EnumRef(slotKind.id)),
        Field(
          "author",
          "Author",
          ValueShape.ObjectOf(List(Field("name", "Name", ValueShape.Text())))
        )
      ),
      visibility = Visibility.Authenticated
    )
    val first = ContractFixtures.initializedDocument.copy(
      model = ContractModel(
        entities = List(
          slot,
          lifecycleEntity(
            "ticket",
            "Ticket",
            "ticket-status",
            ruledOrphanTransition("finish", "TicketFinishCommand")
          )
        ),
        enums = List(slotKind, enumeration("ticket-status", "TicketStatus", "Open", "Done"))
      ),
      domains = List(
        Domain(
          "slots",
          None,
          None,
          List(
            UseCase.Command(
              "open-slot",
              "Open slot",
              "OpenSlotCommand",
              NonEmptyList.of(Effect.Create(slot.id)),
              args = List(Field("day", "Day", ValueShape.Date))
            ),
            UseCase.Command(
              "remind-ticket",
              "Remind ticket",
              "RemindTicketCommand",
              NonEmptyList.of(Effect.EmitEvent("TicketReminded")),
              schedule = Some(ScheduleMechanism.TemporalRule)
            ),
            UseCase
              .ExternalQuery("count-slots", "Count slots", "CountSlotsQuery", ValueShape.Integer()),
            UseCase.LiveQuery(
              "slot-kind",
              "Slot kind",
              "SlotKindQuery",
              ValueShape.EnumRef(slotKind.id)
            ),
            UseCase.Navigation("slots-page", "Slots", "SlotsPage", "/", uses = List("slot-kind"))
          ),
          List(staffOnly),
          Nil
        )
      ),
      temporalRules =
        List(temporalRule("at-due", "due", TemporalAction.Emit(emission("TicketReminded"))))
    )
    val memo = Entity(
      "memo",
      "Memo",
      "Memo",
      "A memo with a structured body, so it stays pending.",
      List(
        Field("payload", "Payload", ValueShape.JsonValue()),
        Field("body", "Body", ValueShape.ObjectOf(List(Field("text", "Text", ValueShape.Text()))))
      ),
      visibility = Visibility.Authenticated
    )
    val second = first.copy(
      model = first.model.copy(
        entities = first.model.entities ++ List(
          memo,
          lifecycleEntity(
            "invoice",
            "Invoice",
            "invoice-status",
            ruledOrphanTransition("send", "InvoiceSendCommand")
          )
        ),
        enums = first.model.enums :+ enumeration("invoice-status", "InvoiceStatus", "Open", "Done")
      ),
      domains = first.domains.map(domain =>
        domain.copy(cases =
          domain.cases ++ List(
            UseCase.Command(
              "annotate-slot",
              "Annotate slot",
              "AnnotateSlotCommand",
              NonEmptyList.of(Effect.EmitEvent("SlotAnnotated")),
              args = List(Field("title", "Title", ValueShape.Text(minLength = Some(1))))
            ),
            UseCase.ExternalQuery(
              "find-slot",
              "Find slot",
              "FindSlotQuery",
              ValueShape.ObjectOf(List(Field("startAt", "Start", ValueShape.DateTime))),
              access = Access.Public
            ),
            UseCase.LiveQuery(
              "count-memos",
              "Count memos",
              "CountMemosQuery",
              ValueShape.Integer(),
              access = Access.Public
            ),
            UseCase.Navigation(
              "public-page",
              "Public",
              "PublicPage",
              "/public",
              access = Access.Public
            )
          )
        )
      ),
      temporalRules = first.temporalRules :+ temporalRule(
        "before-due",
        "early",
        TemporalAction.Escalate(
          NonEmptyList.of(
            ContractTemporalStep(
              "warn",
              "Warn",
              offset = TemporalOffset.Shifted(
                TemporalDirection.Before,
                ContractFixtures.span(30, TemporalUnit.Minutes)
              ),
              emits = emission("TicketReminded")
            ),
            ContractTemporalStep(
              "due",
              "Due",
              offset = TemporalOffset.At,
              emits = emission("TicketReminded")
            )
          )
        )
      )
    )
    val pendingFiles = List(
      "shared/MarcelContractPending.scala",
      "jvm/MarcelContractPendingHandlers.scala",
      "js/pages/MarcelContractPendingPages.scala",
      "shared/MarcelContractPendingLifecycle.scala",
      "test/MarcelContractPendingSpec.scala",
      "shared/MarcelContractPendingTemporalRules.scala"
    )
    val repository = Path.of(".").toAbsolutePath.normalize
    val root = Files.createTempDirectory("marcel-two-run-scaffold")
    val workspace = WorkspaceLayout(root)
    def read(relativePath: String): String = Files.readString(root.resolve(relativePath))
    // Bypass contract validation to exercise the orphan lifecycle renderer.
    def scaffold(document: ContractDocument): Set[String] =
      val contract = ContractFixtures.resolvedOnlyContract(document)
      ScaffolderOwnedFiles.prepareForCompile(workspace, contract): Unit
      val snapshot = AppWorkspace.inspectedJvmAt(workspace).contract
      val outcome = SourceScaffolder.addMissing(workspace, contract, snapshot)
      ScaffolderOwnedFiles.refreshAfterScaffold(workspace, contract): Unit
      assertEquals(outcome.issues, Nil)
      outcome.changes.map(_.path).toSet
    def importsOf(relativePath: String): List[String] =
      read(relativePath).linesIterator.filter(_.startsWith("import ")).toList
    try
      ScaffoldFixtures.copyTree(repository.resolve("framework/.skeleton"), root)
      FrameworkJars.renderDevProject(root)
      val created = scaffold(first)
      assertEquals(pendingFiles.filterNot(created), Nil)
      val firstImports = pendingFiles.map(path => path -> importsOf(path)).toMap
      val appended = scaffold(second)
      assertEquals(pendingFiles.filterNot(appended), Nil)
      assertEquals(pendingFiles.map(path => path -> importsOf(path)).toMap, firstImports)
      val declarations = read("shared/MarcelContractPending.scala")
      List(
        "    day: LocalDate,\n    kind: SlotKind,",
        "clock: Clock): List[OperationError]",
        "    payload: Json,",
        "    title: NonEmptyString",
        "object InvoiceSendCommand extends Authed[InvoiceSendCommand]:"
      ).foreach(expected => assert(declarations.contains(expected), declarations))
      assert(read("js/pages/MarcelContractPendingPages.scala").contains("object PublicPage:"))
      assert(
        read("shared/MarcelContractPendingLifecycle.scala").contains(
          "InvoiceLifecycleContractPending"
        )
      )
      assert(
        read("test/MarcelContractPendingSpec.scala").contains(
          "final class InvoiceSendLifecycleContractTest"
        )
      )
      assert(read("shared/MarcelContractPendingTemporalRules.scala").contains("(30.minutes)"))
      compileTestSources(root, "jvm")
      compile(root, Platform.ScalaJs, "two-run")
    finally deleteTree(root)
  }

  test("RuntimeUsers scaffolded into an app without the AuthContext alias compiles") {
    val repository = Path.of(".").toAbsolutePath.normalize
    val root = Files.createTempDirectory("marcel-no-auth-alias-scaffold")
    try
      ScaffoldFixtures.copyTree(repository.resolve("framework/.skeleton"), root)
      FrameworkJars.renderDevProject(root)
      Files.delete(root.resolve("test/RuntimeUsers.scala"))
      val aliasUse = """(?<![.\w])AuthContext(?!\w)""".r
      List("shared/Entities.scala", "jvm/Handlers.scala", "jvm/AppMain.scala").foreach {
        relativePath =>
          val path = root.resolve(relativePath)
          val source = Files.readString(path, StandardCharsets.UTF_8)
          Files.writeString(path, aliasUse.replaceAllIn(source, "AppAuthContext")): Unit
      }
      val scaffolded = ScaffoldSourceSupport.materializeSkeletonTestFiles(
        WorkspaceLayout(root),
        ScaffoldContext(ContractFixtures.emptyContract, AppContractSnapshot())
      )
      assertEquals(scaffolded.map(_.path), List("test/RuntimeUsers.scala"))
      compileTestSources(root, "jvm")
    finally deleteTree(root)
  }

  /** The framework's own access types read back as the contract resolves them. */
  private def assertReadAccess(workspace: WorkspaceLayout): Unit =
    val contract = ContractLoader.load(workspace) match
      case Right(loaded) => loaded.contract
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
    val policy = contract.document.accessPolicy.getOrElse(fail("scoped declares no policy"))
    AppWorkspace.inspectedJvmAt(workspace).contract.access match
      case List(ActualAccessDeclaration.Read(access, source)) =>
        assertEquals(access, contract.declaredAccess(policy))
        assertEquals(source.file, "shared/ContractAccess.scala")
      case other => fail(s"expected the generated access to read, got $other")

  /** Source-root ownership reads `shared/` from the jvm build alone. */
  private def assertJvmSeesEverySharedFact(root: Path): Unit =
    def sharedFacts(snapshot: AppContractSnapshot): Set[String] =
      val underShared = snapshot.declaredUnder(SourceRoot.Shared)
      (underShared.declarations.map(value => s"declaration ${value.symbol}") ++
        underShared.products.map(value => s"product ${value.ref}") ++
        underShared.entities.map(value => s"entity ${value.ref}") ++
        underShared.enums.map(value => s"enum ${value.ref}") ++
        underShared.operations.map(value => s"operation ${value.ref}") ++
        underShared.lifecycles.map(value => s"lifecycle ${value.entityRef}") ++
        snapshot.schemaEntities.map(ref => s"schema $ref")).toSet
    val jvm = AppWorkspace.inspectedJvmAt(WorkspaceLayout(root)).contract
    val scalaJs = AppInspection
      .inspectScalaJsPlatform(WorkspaceLayout(root))
      .fold(failure => fail(s"combined scala-js inspection failed: $failure"), _.contract)
    assert(sharedFacts(jvm).nonEmpty)
    assertEquals(sharedFacts(scalaJs) -- sharedFacts(jvm), Set.empty[String])

  /** The class and companion object `name` declares in `text`, as written. */
  private def declarationSources(text: String, name: String): List[String] =
    import scala.meta.*
    dialects
      .Scala3(text)
      .parse[Source]
      .toOption
      .toList
      .flatMap(_.collect {
        case declaration: Defn.Class if declaration.name.value == name => declaration.pos
        case declaration: Defn.Object if declaration.name.value == name => declaration.pos
      })
      .map(position => text.substring(position.start, position.end) + "\n")

  private def compile(root: Path, platform: Platform, fixture: String): Unit =
    ScalaCliCompiler.withCompiled(WorkspaceLayout(root), platform)(_ => ()) match
      case Left(failure) =>
        fail(s"$fixture ${platform.cliName} scaffold did not compile:\n$failure")
      case Right(()) => ()

  /** Compile from root so scala-cli includes project.scala dependencies. */
  private def compileTestSources(root: Path, platform: String): Unit =
    // JVM compiles all sources; Scala.js excludes jvm/ but uses project.scala.
    val command =
      if platform == "jvm" then List("compile", ".", "--test")
      else List("compile", "project.scala", "test-js", "shared", "js")
    run(
      List("scala-cli", "--power") ++ command ++
        List(AppWorkspace.bloopHeapOpt, "--platform", platform),
      root
    )

  private def addScenario(root: Path, repository: Path, fixtureName: String, suite: String): Unit =
    Files.copy(
      repository.resolve(s"marcel-cli/test/fixtures/pending-scaffold/$fixtureName.scenario"),
      root.resolve(s"test/$suite.scala")
    ): Unit

  private def runJvmSuite(root: Path, suite: String): Unit =
    run(
      List("scala-cli", "--power", "test", ".", AppWorkspace.bloopHeapOpt) ++
        List("--platform", "jvm", "--test-only", suite),
      root
    )

  /** Applies the record policies to the Schema, as app boot does. */
  private def runSchemaSelfCheck(root: Path): Unit = runJvmSuite(root, "app.SchemaSelfCheckSpec")

  private def stalePolicyFiles(root: Path): List[Diagnostic] =
    ContractLoader.load(WorkspaceLayout(root)) match
      case Right(loaded) =>
        ManagedContractPolicies.file.staleDiagnostics(WorkspaceLayout(root), loaded.contract)
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))

  /** Registers the pending `SlotNote` the way the coder does, with no re-sync. */
  private def registerSlotNote(root: Path): Unit =
    def edit(relativePath: String, before: String, after: String): Unit =
      val path = root.resolve(relativePath)
      val source = Files.readString(path, StandardCharsets.UTF_8)
      assert(source.contains(before), source)
      Files.writeString(path, source.replace(before, after)): Unit
    edit(
      "shared/Entities.scala",
      "case class Schema(availabilityWindows: AvailabilityWindow",
      "case class Schema(availabilityWindows: AvailabilityWindow, slotNotes: SlotNote"
    )
    edit(
      "shared/Access.scala",
      "ReadRuleEntry.of[Schema, AuthContext, AvailabilityWindow](ReadRule.authenticated)",
      "ReadRuleEntry.of[Schema, AuthContext, AvailabilityWindow](ReadRule.authenticated),\n" +
        "      ReadRuleEntry.of[Schema, AuthContext, SlotNote](ReadRule.authenticated)"
    )
    edit(
      "shared/Access.scala",
      "WriteRule.authenticated[AvailabilityWindow]",
      "WriteRule.authenticated[AvailabilityWindow],\n    WriteRule.authenticated[SlotNote]"
    )
    edit(
      "shared/Invariants.scala",
      "Invariant.none[AvailabilityWindow]",
      "Invariant.none[AvailabilityWindow],\n    Invariant.none[SlotNote]"
    )

  private def addReviewerRole(contractPath: Path): Unit =
    val before = Files.readString(contractPath, StandardCharsets.UTF_8)
    val admin =
      "{ \"id\": \"admin\", \"title\": \"Administrator\", \"scope\": \"admin\", \"description\": \"Administers notes.\" }"
    val reviewer =
      "{ \"id\": \"reviewer\", \"title\": \"Reviewer\", \"scope\": \"reviewer\", \"description\": \"Reviews notes.\" }"
    val builderRoles = "\"builderRoles\": [\"admin\"]"
    assert(before.contains(admin) && before.contains(builderRoles), before)
    val evolved = before
      .replace(admin, s"$admin,\n      $reviewer")
      .replace(builderRoles, "\"builderRoles\": [\"admin\", \"reviewer\"]")
    Files.writeString(contractPath, evolved): Unit

  private def run(command: List[String], cwd: Path): Unit =
    val process =
      new ProcessBuilder(command*).directory(cwd.toFile).redirectErrorStream(true).start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val exit = process.waitFor()
    if exit != 0 then fail(s"command failed (${command.mkString(" ")}):\n$output")

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try
        stream.toArray
          .map(_.asInstanceOf[Path])
          .toList
          .sortBy(_.getNameCount)
          .reverse
          .foreach(path => Files.deleteIfExists(path): Unit)
      finally stream.close()
