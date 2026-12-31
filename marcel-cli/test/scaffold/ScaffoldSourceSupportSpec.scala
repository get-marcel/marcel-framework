package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Test role edits against the emitted app source files. */
class ScaffoldSourceSupportSpec extends FunSuite:

  private val roles = List(
    Role("admin", "Admin", "admin", "Administrator"),
    Role("quality-review", "Quality review", "quality-review", "Reviewer")
  )

  private def contractWith(declaredRoles: List[Role]): Contract =
    ContractFixtures.loadedContract(
      ContractFixtures.initializedDocument.copy(model = ContractModel(roles = declaredRoles))
    )

  private val accessFile = "shared/Access.scala"
  private val appMainFile = "jvm/AppMain.scala"
  private val copyFile = "shared/Copy.scala"

  private val copySource =
    """package app
      |
      |import marcel.i18n.*
      |
      |object Copy:
      |  val welcome = copy("Welcome!")
      |
      |  val definitions = CopyCatalog.complete[Schema](
      |    welcome
      |  )
      |""".stripMargin

  private val appAccessDeclaration = ActualDeclaration(
    "AppAccess",
    "app.AppAccess$",
    DeclarationKind.Object,
    SourceLocation(accessFile, 8),
    isTopLevel = true
  )

  private def appScopeDeclaration(enumCases: List[String]) = ActualDeclaration(
    "AppScope",
    "app.AppAccess$.AppScope",
    DeclarationKind.Enum,
    SourceLocation(accessFile, 9),
    enumCases = enumCases
  )

  private def appMainDeclaration(methods: List[String]) = ActualDeclaration(
    "AppMain",
    "app.AppMain$",
    DeclarationKind.Object,
    SourceLocation(appMainFile, 7),
    methods = methods,
    isTopLevel = true
  )

  private val accessWithScopeEnum =
    """package app
      |
      |import marcel.codec.*
      |import marcel.core.*
      |import marcel.entity.*
      |import marcel.policy.*
      |
      |object AppAccess:
      |  enum AppScope extends MarcelScope derives ScopeRegistry:
      |    case Admin
      |""".stripMargin

  private val accessWithoutScopeEnum =
    """package app
      |
      |import marcel.codec.*
      |import marcel.core.*
      |import marcel.entity.*
      |import marcel.policy.*
      |
      |object AppAccess:
      |  val label = "access"
      |""".stripMargin

  private val appMainSource =
    """package app
      |
      |import marcel.boot.*
      |import marcel.policy.*
      |import marcel.rules.*
      |
      |object AppMain extends MarcelApp[Schema, AuthContext, CPorts, Ports, EmptyTuple]:
      |  def name = "bookings"
      |""".stripMargin

  private def workspace(files: (String, String)*): WorkspaceLayout =
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-materialize-roles"))
    files.foreach((relative, value) => AppWorkspace.write(root, relative, value))
    root

  private def read(root: WorkspaceLayout, relative: String): String =
    Files.readString(root.resolve(relative), StandardCharsets.UTF_8)

  private def scaffoldContext(
      declaredRoles: List[Role],
      declarations: List[ActualDeclaration]
  ): ScaffoldContext =
    ScaffoldContext(
      contractWith(declaredRoles),
      AppContractSnapshot(declarations = declarations)
    )

  private def materializeRoles(
      root: WorkspaceLayout,
      context: ScaffoldContext
  ): List[FileChange] =
    ScaffoldSourceSupport.materializeRoles(root, context) match
      case Right(changes) => changes
      case Left(refusal) => fail(s"roles refused: $refusal")

  test("no declared roles leaves every source file untouched") {
    val root = workspace(accessFile -> accessWithScopeEnum, appMainFile -> appMainSource)
    val changes = materializeRoles(
      root,
      scaffoldContext(
        Nil,
        List(appAccessDeclaration, appScopeDeclaration(Nil), appMainDeclaration(Nil))
      )
    )
    assertEquals(changes, Nil)
    assertEquals(read(root, accessFile), accessWithScopeEnum)
    assertEquals(read(root, appMainFile), appMainSource)
  }

  test("missing scope cases are appended to the existing enum and the registry is overridden") {
    val root = workspace(accessFile -> accessWithScopeEnum, appMainFile -> appMainSource)
    val changes = materializeRoles(
      root,
      scaffoldContext(
        roles,
        List(
          appAccessDeclaration,
          appScopeDeclaration(List("Admin")),
          appMainDeclaration(List("name"))
        )
      )
    )
    assertEquals(
      changes,
      List(
        FileChange(accessFile, FileChangeKind.Scaffold, List("AppAccess.AppScope")),
        FileChange(appMainFile, FileChangeKind.Scaffold, List("scopeRegistry"))
      )
    )
    assertEquals(
      read(root, accessFile),
      """package app
        |
        |import marcel.codec.*
        |import marcel.core.*
        |import marcel.entity.*
        |import marcel.policy.*
        |
        |object AppAccess:
        |  enum AppScope extends MarcelScope derives ScopeRegistry:
        |    case Admin
        |    case QualityReview
        |""".stripMargin
    )
    assertEquals(
      read(root, appMainFile),
      """package app
        |
        |import marcel.boot.*
        |import marcel.policy.*
        |import marcel.rules.*
        |
        |object AppMain extends MarcelApp[Schema, AuthContext, CPorts, Ports, EmptyTuple]:
        |  def name = "bookings"
        |
        |  override def scopeRegistry: ScopeRegistry[?] = summon[ScopeRegistry[AppAccess.AppScope]]
        |""".stripMargin
    )
  }

  test(
    "an enum that already declares every case yields no enum change but still wires the registry"
  ) {
    val root = workspace(accessFile -> accessWithScopeEnum, appMainFile -> appMainSource)
    val changes = materializeRoles(
      root,
      scaffoldContext(
        roles,
        List(
          appAccessDeclaration,
          appScopeDeclaration(List("Admin", "QualityReview")),
          appMainDeclaration(List("name"))
        )
      )
    )
    assertEquals(
      changes,
      List(FileChange(appMainFile, FileChangeKind.Scaffold, List("scopeRegistry")))
    )
    assertEquals(read(root, accessFile), accessWithScopeEnum)
    assert(read(root, appMainFile).contains("override def scopeRegistry"), read(root, appMainFile))
  }

  test("an AppMain that already overrides scopeRegistry is left alone") {
    val root = workspace(accessFile -> accessWithScopeEnum, appMainFile -> appMainSource)
    val changes = materializeRoles(
      root,
      scaffoldContext(
        roles,
        List(
          appAccessDeclaration,
          appScopeDeclaration(List("Admin", "QualityReview")),
          appMainDeclaration(List("name", "scopeRegistry"))
        )
      )
    )
    assertEquals(changes, Nil)
    assertEquals(read(root, appMainFile), appMainSource)
  }

  test("with no compiled AppScope the enum, its import of Copy and its EnumCopy are written") {
    val root = workspace(
      accessFile -> accessWithoutScopeEnum,
      appMainFile -> appMainSource,
      copyFile -> copySource
    )
    val changes = materializeRoles(
      root,
      scaffoldContext(roles, List(appAccessDeclaration, appMainDeclaration(List("name"))))
    )
    assertEquals(
      changes,
      List(
        FileChange(accessFile, FileChangeKind.Scaffold, List("AppAccess.AppScope")),
        FileChange(copyFile, FileChangeKind.Scaffold, List("EnumCopy[AppAccess.AppScope]")),
        FileChange(appMainFile, FileChangeKind.Scaffold, List("scopeRegistry"))
      )
    )
    assertEquals(
      read(root, copyFile),
      """package app
        |
        |import marcel.i18n.*
        |
        |object Copy:
        |  val welcome = copy("Welcome!")
        |
        |  given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]
        |
        |  val definitions = CopyCatalog.complete[Schema](
        |    welcome,
        |    appScope
        |  )
        |""".stripMargin
    )
    assertEquals(
      read(root, accessFile),
      """package app
        |
        |import marcel.codec.*
        |import marcel.core.*
        |import marcel.entity.*
        |import marcel.policy.*
        |
        |object AppAccess:
        |  val label = "access"
        |
        |  import app.Copy.given
        |
        |  enum AppScope extends MarcelScope derives ScopeRegistry:
        |    case Admin, QualityReview
        |""".stripMargin
    )
  }

  test("a Copy catalog that cannot take the role copy stops the enum and reports why, every run") {
    val crowdedCopy = ScaffoldFixtures.crowdedCopy(copySource)
    val root = workspace(
      accessFile -> accessWithoutScopeEnum,
      appMainFile -> appMainSource,
      copyFile -> crowdedCopy
    )
    val context =
      scaffoldContext(roles, List(appAccessDeclaration, appMainDeclaration(List("name"))))
    val runs = List.fill(2)(ScaffoldSourceSupport.materializeRoles(root, context))
    runs.foreach {
      case Left(refusal) =>
        assertEquals((refusal.code, refusal.path), (DriftCode.ScaffoldEditUnsupported, copyFile))
        assert(refusal.message.contains("`appScopeCopy` is already declared"), refusal.message)
      case Right(changes) => fail(s"expected a refusal, got $changes")
    }
    assertEquals(read(root, accessFile), accessWithoutScopeEnum)
    assertEquals(read(root, copyFile), crowdedCopy)
    assertEquals(read(root, appMainFile), appMainSource)
  }

  test("a workspace without a Copy catalog gets no enum and a report naming the catalog") {
    val root = workspace(accessFile -> accessWithoutScopeEnum, appMainFile -> appMainSource)
    val outcome = ScaffoldSourceSupport.materializeRoles(
      root,
      scaffoldContext(roles, List(appAccessDeclaration, appMainDeclaration(List("name"))))
    )
    assertEquals(
      outcome.left.map(refusal => (refusal.path, refusal.message)),
      Left(
        copyFile -> ("marcel app scaffold could not edit shared/Copy.scala: it does not exist. " +
          "It added no AppAccess.AppScope enum for the contract's roles, so it scaffolded " +
          "nothing else")
      )
    )
    assertEquals(read(root, accessFile), accessWithoutScopeEnum)
  }

  test("an AppAccess that imports another Copy's givens still imports the catalog's") {
    val shadowing = accessWithoutScopeEnum.replace(
      "  val label = \"access\"\n",
      "  object Copy:\n    given Int = 1\n  import Copy.given\n  val label = \"access\"\n"
    )
    val root = workspace(
      accessFile -> shadowing,
      appMainFile -> appMainSource,
      copyFile -> copySource
    )
    materializeRoles(root, scaffoldContext(roles, List(appAccessDeclaration)))
    assertEquals(
      read(root, accessFile),
      shadowing + "\n  import app.Copy.given\n\n" +
        "  enum AppScope extends MarcelScope derives ScopeRegistry:\n" +
        "    case Admin, QualityReview\n"
    )
  }

  test("a stored enum named AppScope refuses the roles and leaves every file untouched") {
    val namesake = ContractEnum(
      "app-scope",
      "App scope",
      "AppScope",
      "A stored enum sharing the roles enum's name.",
      NonEmptyList.one(EnumValue("open", "Open", "Open", "Open."))
    )
    val root = workspace(
      accessFile -> accessWithoutScopeEnum,
      appMainFile -> appMainSource,
      copyFile -> copySource
    )
    val outcome = ScaffoldSourceSupport.materializeRoles(
      root,
      ScaffoldContext(
        ContractFixtures.loadedContract(
          ContractFixtures.initializedDocument
            .copy(model = ContractModel(enums = List(namesake), roles = roles))
        ),
        AppContractSnapshot(declarations =
          List(appAccessDeclaration, appMainDeclaration(List("name")))
        )
      )
    )
    assertEquals(
      outcome.left.map(refusal => (refusal.code, refusal.path)),
      Left((DriftCode.ScaffoldEditUnsupported, "model.enums[0].ref"))
    )
    assertEquals(read(root, accessFile), accessWithoutScopeEnum)
    assertEquals(read(root, copyFile), copySource)
    assertEquals(read(root, appMainFile), appMainSource)
  }

  test("an AppAccess declared in the Copy catalog's file gets the enum and its copy in one write") {
    val shared = copySource + "\nobject AppAccess:\n  val label = \"access\"\n"
    val root = workspace(copyFile -> shared, appMainFile -> appMainSource)
    val changes = materializeRoles(
      root,
      scaffoldContext(
        roles,
        List(
          appAccessDeclaration.copy(source = SourceLocation(copyFile, 12)),
          appMainDeclaration(List("name"))
        )
      )
    )
    assertEquals(
      changes,
      List(
        FileChange(
          copyFile,
          FileChangeKind.Scaffold,
          List("AppAccess.AppScope", "EnumCopy[AppAccess.AppScope]")
        ),
        FileChange(appMainFile, FileChangeKind.Scaffold, List("scopeRegistry"))
      )
    )
    assertEquals(
      read(root, copyFile),
      """package app
        |
        |import marcel.i18n.*
        |
        |object Copy:
        |  val welcome = copy("Welcome!")
        |
        |  given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]
        |
        |  val definitions = CopyCatalog.complete[Schema](
        |    welcome,
        |    appScope
        |  )
        |
        |object AppAccess:
        |  val label = "access"
        |
        |  import app.Copy.given
        |
        |  enum AppScope extends MarcelScope derives ScopeRegistry:
        |    case Admin, QualityReview
        |""".stripMargin
    )
  }

  test("with neither AppScope nor AppAccess compiled nothing is written, registry included") {
    val root = workspace(accessFile -> accessWithoutScopeEnum, appMainFile -> appMainSource)
    val changes = materializeRoles(root, scaffoldContext(roles, List(appMainDeclaration(Nil))))
    assertEquals(changes, Nil)
    assertEquals(read(root, accessFile), accessWithoutScopeEnum)
    assertEquals(read(root, appMainFile), appMainSource)
  }

  test("an AppAccess the editor cannot place changes nothing and wires no registry") {
    val root = workspace(
      accessFile -> accessWithoutScopeEnum,
      appMainFile -> appMainSource,
      copyFile -> copySource
    )
    val beyondTheFile = appAccessDeclaration.copy(
      symbol = "app.Elsewhere$",
      source = SourceLocation(accessFile, 40)
    )
    val changes = materializeRoles(
      root,
      scaffoldContext(roles, List(beyondTheFile, appMainDeclaration(List("name"))))
    )
    assertEquals(changes, Nil)
    assertEquals(read(root, accessFile), accessWithoutScopeEnum)
    assertEquals(read(root, appMainFile), appMainSource)
  }

  test("a declaration whose file is absent from the workspace is skipped") {
    val root = workspace(appMainFile -> appMainSource)
    val changes = materializeRoles(
      root,
      scaffoldContext(
        roles,
        List(
          appAccessDeclaration,
          appScopeDeclaration(List("Admin")),
          appMainDeclaration(List("name"))
        )
      )
    )
    assertEquals(
      changes,
      List(FileChange(appMainFile, FileChangeKind.Scaffold, List("scopeRegistry")))
    )
    assert(!Files.exists(root.resolve(accessFile)))
  }

  test("invalid role scopes contribute no enum case") {
    val invalid = List(Role("admin", "Admin", "Admin", "Pascal-cased scope, not kebab"))
    val root = workspace(accessFile -> accessWithScopeEnum, appMainFile -> appMainSource)
    val changes = materializeRoles(
      root,
      ScaffoldContext(
        // The schema rejects this scope; nothing loaded reaches this.
        ContractFixtures.resolvedOnlyContract(
          ContractDocument.Empty.copy(model = ContractModel(roles = invalid))
        ),
        AppContractSnapshot(declarations =
          List(appAccessDeclaration, appScopeDeclaration(Nil), appMainDeclaration(Nil))
        )
      )
    )
    assertEquals(changes, Nil)
    assertEquals(read(root, accessFile), accessWithScopeEnum)
  }

  private def registryDeclaration(name: String, file: String) =
    ActualDeclaration(
      name,
      s"app.$name",
      DeclarationKind.Class,
      SourceLocation(file, 1),
      isTopLevel = true
    )

  private def analysisDeclaring(names: List[String]): ScaffoldContext =
    ScaffoldContext(
      ContractFixtures.emptyContract,
      AppContractSnapshot(declarations =
        names.map(name => registryDeclaration(name, s"jvm/$name.scala"))
      )
    )

  private val everyScenarioRegistry = List("Schema", "AppMain", "CommandPorts", "Ports")

  test(
    "an app that declares the registries but not the test files gets every skeleton test file, once"
  ) {
    val root = workspace(appMainFile -> appMainSource)

    val changes =
      ScaffoldSourceSupport.materializeSkeletonTestFiles(
        root,
        analysisDeclaring(everyScenarioRegistry)
      )

    assertEquals(
      changes,
      List(
        FileChange("test/AppPorts.scala", FileChangeKind.Scaffold, List("AppPorts")),
        FileChange("test/AppScenario.scala", FileChangeKind.Scaffold, List("AppScenario")),
        FileChange("test/RuntimeUsers.scala", FileChangeKind.Scaffold, List("RuntimeUsers"))
      )
    )
    val ports = read(root, "test/AppPorts.scala")
    assert(ports.contains("val fakes = PortFakes.forApp(AppMain.ports)"), ports)
    assert(ports.contains("NEVER annotate this value"), ports)
    val runtimeUsers = read(root, "test/RuntimeUsers.scala")
    assert(runtimeUsers.contains("def register[Auth, CPorts, EPorts]("), runtimeUsers)
    val alias = read(root, "test/AppScenario.scala")
    assert(
      alias.contains(
        "type AppScenario[Values] = " +
          "Scenario[Schema, CommandPorts, Ports, AppPorts.fakes.Fakes, Values]"
      ),
      alias
    )

    assertEquals(
      ScaffoldSourceSupport
        .materializeSkeletonTestFiles(root, analysisDeclaring(everyScenarioRegistry)),
      Nil
    )
  }

  test(
    "the app's own fakes are never rewritten: an existing AppPorts keeps its withPort bindings"
  ) {
    val existing =
      """package app
        |
        |object AppPorts:
        |  val fakes = PortFakes.forApp(AppMain.ports).withPort[ChatLlm](FakeChatLlm)
        |""".stripMargin
    val root = workspace("test/AppPorts.scala" -> existing)

    val changes =
      ScaffoldSourceSupport.materializeSkeletonTestFiles(
        root,
        analysisDeclaring(everyScenarioRegistry)
      )

    assertEquals(
      changes,
      List(
        FileChange("test/AppScenario.scala", FileChangeKind.Scaffold, List("AppScenario")),
        FileChange("test/RuntimeUsers.scala", FileChangeKind.Scaffold, List("RuntimeUsers"))
      )
    )
    assertEquals(read(root, "test/AppPorts.scala"), existing)
  }

  test("an app missing a scenario registry still gets RuntimeUsers and no scenario file") {
    everyScenarioRegistry.foreach { missing =>
      val root = workspace(appMainFile -> appMainSource)
      val declared = everyScenarioRegistry.filterNot(_ == missing)
      assertEquals(
        ScaffoldSourceSupport
          .materializeSkeletonTestFiles(root, analysisDeclaring(declared))
          .map(_.path),
        List("test/RuntimeUsers.scala"),
        missing
      )
      assert(!Files.exists(root.resolve("test/AppPorts.scala")), missing)
      assert(!Files.exists(root.resolve("test/AppScenario.scala")), missing)
    }
  }

  test("an app that declares nothing the files name still gets RuntimeUsers") {
    val root = workspace(appMainFile -> appMainSource)
    assertEquals(
      ScaffoldSourceSupport
        .materializeSkeletonTestFiles(root, analysisDeclaring(Nil))
        .map(_.path),
      List("test/RuntimeUsers.scala")
    )
  }

  private val entitiesFile = "shared/Entities.scala"

  private val matchEntity =
    Entity("match", "Match", "Match", "A fixture.", visibility = Visibility.Authenticated)

  private val prediction = Entity(
    "prediction",
    "Prediction",
    "Prediction",
    "A predicted score.",
    fields = List(
      Field("matchId", "Match", ValueShape.Reference("match")),
      Field("ownerId", "Owner", ValueShape.Reference("user"))
    ),
    ownership = Some(Ownership("ownerId")),
    visibility = Visibility.Authenticated
  )

  private val matchDeclaration = ActualDeclaration(
    "Match",
    "app.Match",
    DeclarationKind.CaseClass,
    SourceLocation(entitiesFile, 11),
    isTopLevel = true
  )

  private def relationshipAnalysis(schemaEntities: List[String]): ScaffoldContext =
    ScaffoldContext(
      ContractFixtures.loadedContract(
        ContractFixtures.initializedDocument
          .copy(model = ContractModel(entities = List(matchEntity, prediction)))
      ),
      AppContractSnapshot(
        entities = List(ActualEntity("Match", Nil, matchDeclaration.source)),
        declarations = List(matchDeclaration),
        schemaLabels = schemaEntities.map(ref =>
          ActualSchemaLabel(ref, s"${ScalaIdentifier.lowercaseFirst(ref)}s")
        )
      )
    )

  test("entityMethods emits an inverse accessor only when both ends are in the Schema") {
    val scaffoldContext = relationshipAnalysis(List("Match"))
    assertEquals(
      ScaffoldSourceSupport.entityMethods(scaffoldContext, matchEntity, Set("Match")).map(_.name),
      Nil
    )
    assertEquals(
      ScaffoldSourceSupport
        .entityMethods(scaffoldContext, matchEntity, Set("Prediction"))
        .map(_.name),
      Nil
    )
    assertEquals(
      ScaffoldSourceSupport
        .entityMethods(scaffoldContext, matchEntity, Set("Match", "Prediction"))
        .map(_.name),
      List("predictions")
    )
  }

  test("entityMethods keeps a forward accessor, which resolves without a Schema member") {
    val scaffoldContext = relationshipAnalysis(List("Match"))
    assertEquals(
      ScaffoldSourceSupport.entityMethods(scaffoldContext, prediction, Set("Match")).map(_.source),
      List(
        "def `match`(using db: Db): Option[Match] = matchId.resolve",
        "def owner(using db: Db): Option[User] = ownerId.resolve"
      )
    )
  }

  test("an existing entity gets the accessor for a child the Schema already carries") {
    val entitiesSource =
      """package app
        |
        |import marcel.codec.*
        |import marcel.core.*
        |import marcel.entity.*
        |import marcel.policy.*
        |import marcel.read.*
        |import marcel.rules.*
        |import marcel.values.*
        |
        |case class Match(id: RefTo[Match]) extends Entity[Match] derives MarcelCodec, MarcelEntity
        |""".stripMargin
    val root = workspace(entitiesFile -> entitiesSource)

    assertEquals(
      ScaffoldSourceSupport.addBackReferencesToExistingTargets(
        root,
        relationshipAnalysis(List("Match")),
        Set("Match"),
        Set.empty
      ),
      Nil
    )
    assertEquals(read(root, entitiesFile), entitiesSource)

    assertEquals(
      ScaffoldSourceSupport.addBackReferencesToExistingTargets(
        root,
        relationshipAnalysis(List("Prediction")),
        Set("Prediction"),
        Set.empty
      ),
      Nil
    )
    assertEquals(read(root, entitiesFile), entitiesSource)

    val inserted = ScaffoldSourceSupport.addBackReferencesToExistingTargets(
      root,
      relationshipAnalysis(List("Match", "Prediction")),
      Set("Match", "Prediction"),
      Set.empty
    )
    assertEquals(
      inserted,
      List(FileChange(entitiesFile, FileChangeKind.Scaffold, List("Match.predictions")))
    )
    assert(
      read(root, entitiesFile).contains("db.predictions.referencing"),
      read(root, entitiesFile)
    )
  }

  test("a target whose compiled declaration already has the accessor is left alone") {
    val root = workspace(entitiesFile -> "package app\n\ncase class Match(id: RefTo[Match])\n")
    val alreadyAccessible = ScaffoldContext(
      ContractFixtures.loadedContract(
        ContractFixtures.initializedDocument
          .copy(model = ContractModel(entities = List(matchEntity, prediction)))
      ),
      AppContractSnapshot(
        entities = List(ActualEntity("Match", Nil, matchDeclaration.source)),
        declarations = List(matchDeclaration.copy(methods = List("predictions"))),
        schemaLabels =
          List(ActualSchemaLabel("Match", "matchs"), ActualSchemaLabel("Prediction", "predictions"))
      )
    )
    assertEquals(
      ScaffoldSourceSupport.addBackReferencesToExistingTargets(
        root,
        alreadyAccessible,
        Set("Match", "Prediction"),
        Set.empty
      ),
      Nil
    )
  }

  test("an accessor reads the label the Schema gives the child, and is not added twice") {
    val category =
      Entity("category", "Category", "Category", "A group.", visibility = Visibility.Authenticated)
    val ledgerEntry = Entity(
      "ledger-entry",
      "Ledger entry",
      "LedgerEntry",
      "One amount.",
      fields = List(Field("categoryId", "Category", ValueShape.Reference("category"))),
      visibility = Visibility.Authenticated
    )
    val categorySource = "package app\n\ncase class Category(id: RefTo[Category])\n"
    val categoryDeclaration = ActualDeclaration(
      "Category",
      "app.Category",
      DeclarationKind.CaseClass,
      SourceLocation(entitiesFile, 3),
      isTopLevel = true
    )
    def scaffold(root: WorkspaceLayout, declaredMethods: List[String]): List[FileChange] =
      ScaffoldSourceSupport.addBackReferencesToExistingTargets(
        root,
        ScaffoldContext(
          ContractFixtures.loadedContract(
            ContractFixtures.initializedDocument
              .copy(model = ContractModel(entities = List(category, ledgerEntry)))
          ),
          AppContractSnapshot(
            entities = List(ActualEntity("Category", Nil, categoryDeclaration.source)),
            declarations = List(categoryDeclaration.copy(methods = declaredMethods)),
            schemaLabels = List(
              ActualSchemaLabel("Category", "categories"),
              ActualSchemaLabel("LedgerEntry", "ledgerEntries")
            )
          )
        ),
        Set("Category", "LedgerEntry"),
        Set.empty
      )

    val root = workspace(entitiesFile -> categorySource)
    assertEquals(scaffold(root, List("ledgerEntries")), Nil)
    assertEquals(read(root, entitiesFile), categorySource)

    assertEquals(
      scaffold(root, Nil).flatMap(_.declarations),
      List("Category.ledgerEntries")
    )
    val scaffolded = read(root, entitiesFile)
    assert(
      scaffolded.contains("def ledgerEntries(using db: Db): List[LedgerEntry] ="),
      scaffolded
    )
    assert(scaffolded.contains("db.ledgerEntries.referencing(_.categoryId, this.id)"), scaffolded)
  }

  test("what the scaffolder writes is byte-for-byte what the skeleton seeds") {
    val skeleton = Path.of("framework/.skeleton")
    SkeletonTestSources.files.foreach { file =>
      assertEquals(
        file.source,
        Files.readString(skeleton.resolve(file.path), StandardCharsets.UTF_8),
        s"${file.path} drifted from the skeleton"
      )
    }
  }
