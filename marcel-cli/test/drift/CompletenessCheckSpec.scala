package marcel.cli.drift

import cats.data.NonEmptyList
import java.nio.file.Files
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

/** Covers pure completeness checks over extracted surfaces. */
class CompletenessCheckSpec extends FunSuite:

  private val source = SourceLocation("js/pages/Pages.scala", 10)

  private def navigation(
      id: String,
      ref: String,
      route: String,
      shows: List[String] = Nil,
      triggers: List[String] = Nil,
      uses: List[String] = Nil
  ): UseCase.Navigation =
    UseCase.Navigation(
      id = id,
      title = id,
      ref = ref,
      route = route,
      shows = shows,
      triggers = triggers,
      uses = uses
    )

  private def command(
      id: String,
      ref: String,
      effects: NonEmptyList[Effect] = NonEmptyList.one(Effect.EmitEvent("Happened")),
      schedule: Option[ScheduleMechanism] = None
  ): UseCase.Command =
    UseCase.Command(
      id = id,
      title = id,
      ref = ref,
      effects = effects,
      schedule = schedule
    )

  private def query(id: String, ref: String): UseCase.ExternalQuery =
    UseCase.ExternalQuery(
      id = id,
      title = id,
      ref = ref,
      result = ValueShape.Text()
    )

  private def entity(id: String, ref: String): Entity =
    Entity(id = id, title = id, ref = ref, description = id, visibility = Visibility.Authenticated)

  private def contract(cases: List[UseCase], entities: List[Entity] = Nil): Contract =
    ContractFixtures.loadedContract(
      ContractFixtures.initializedDocument.copy(
        model = ContractModel(entities = entities),
        domains = List(Domain("core", None, None, cases, Nil, Nil))
      )
    )

  private def wiring(
      ref: String,
      commandHandleRefs: List[String] = Nil,
      queryHandleRefs: List[String] = Nil,
      watchedLiveQueryRefs: List[String] = Nil,
      referencedAppTypeRefs: List[String] = Nil,
      msgCases: List[String] = List("NoOp")
  ): ActualPageWiring =
    ActualPageWiring(
      ref,
      commandHandleRefs,
      queryHandleRefs,
      watchedLiveQueryRefs,
      referencedAppTypeRefs,
      msgCases,
      source
    )

  private def registeredHandler(ref: String, operationRef: String, isPure: Boolean): ActualHandler =
    ActualHandler(
      ref = ref,
      symbol = s"app.$ref",
      operationRefs = List(operationRef),
      source = SourceLocation("jvm/Handlers.scala", 5),
      registered = true,
      isPure = isPure
    )

  private def operation(ref: String, isOptimisticHintEmpty: Boolean): ActualOperation =
    ActualOperation(
      ref = ref,
      kind = OperationKind.Command,
      arguments = Nil,
      resultType = None,
      access = SpecAccess.Uninspectable,
      handler = None,
      specSource = SourceLocation("shared/Commands.scala", 3),
      argumentSource = SourceLocation("shared/Commands.scala", 3),
      isOptimisticHintEmpty = isOptimisticHintEmpty
    )

  private def workspace(testSources: (String, String)*): WorkspaceSourceSnapshot =
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-completeness"))
    testSources.foreach((name, content) => AppWorkspace.write(root, s"test-js/$name", content))
    WorkspaceSourceSnapshot.read(root)

  private def codes(diagnostics: List[Diagnostic]): List[DiagnosticCode] = diagnostics.map(_.code)

  test("triggerWiring: a page with a handle for every trigger passes") {
    val issues = CompletenessCheck.triggerWiring(
      contract(
        List(
          navigation("home", "HomePage", "/", triggers = List("create-item")),
          command("create-item", "CreateItemCommand")
        )
      ),
      AppContractSnapshot(pageWirings =
        List(
          wiring(
            "HomePage",
            commandHandleRefs = List("CreateItemCommand"),
            msgCases = List("SetName", "Submit")
          )
        )
      )
    )
    assertEquals(issues, Nil)
  }

  test("triggerWiring: a missing handle fails edge by edge, naming case, route and command") {
    val issues = CompletenessCheck.triggerWiring(
      contract(
        List(
          navigation("home", "HomePage", "/", triggers = List("create-item", "delete-item")),
          command("create-item", "CreateItemCommand"),
          command("delete-item", "DeleteItemCommand")
        )
      ),
      AppContractSnapshot(pageWirings =
        List(
          wiring(
            "HomePage",
            commandHandleRefs = List("CreateItemCommand"),
            msgCases = List("Submit")
          )
        )
      )
    )
    assertEquals(codes(issues), List(CompletenessCode.TriggerNotWired))
    val issue = issues.head
    assert(issue.message.contains("HomePage"), issue.message)
    assert(issue.message.contains("route /"), issue.message)
    assert(issue.message.contains("delete-item"), issue.message)
    assert(issue.message.contains("DeleteItemCommand"), issue.message)
    assertEquals(issue.source, Some(source))
    assertEquals(issue.severity, Severity.Error)
  }

  test("triggerWiring: a handle instantiated outside the page downgrades to a warning") {
    // Component handles count globally, not in per-page wiring.
    val issues = CompletenessCheck.triggerWiring(
      contract(
        List(
          navigation("home", "HomePage", "/", triggers = List("create-item")),
          command("create-item", "CreateItemCommand")
        )
      ),
      AppContractSnapshot(
        pageWirings = List(wiring("HomePage", msgCases = List("Open", "Close"))),
        builtCommandHandleRefs = List("CreateItemCommand")
      )
    )
    assertEquals(codes(issues), List(CompletenessCode.TriggerWiredOutsidePage))
    assertEquals(issues.head.severity, Severity.Warning)
    assert(issues.head.message.contains("cannot be attributed"), issues.head.message)
  }

  test(
    "triggerWiring: a NoOp-only page with triggers is one scaffold diagnostic, not one per edge"
  ) {
    val issues = CompletenessCheck.triggerWiring(
      contract(
        List(
          navigation("home", "HomePage", "/", triggers = List("create-item", "delete-item")),
          command("create-item", "CreateItemCommand"),
          command("delete-item", "DeleteItemCommand")
        )
      ),
      AppContractSnapshot(pageWirings = List(wiring("HomePage")))
    )
    assertEquals(codes(issues), List(CompletenessCode.PageStillScaffold))
    assert(issues.head.message.contains("create-item"), issues.head.message)
  }

  test("triggerWiring: a static page with no triggers passes even as a NoOp scaffold") {
    val issues = CompletenessCheck.triggerWiring(
      contract(List(navigation("about", "AboutPage", "/about"))),
      AppContractSnapshot(pageWirings = List(wiring("AboutPage")))
    )
    assertEquals(issues, Nil)
  }

  test("triggerWiring: a page whose object does not exist is not double-reported here") {
    val issues = CompletenessCheck.triggerWiring(
      contract(
        List(
          navigation("home", "HomePage", "/", triggers = List("create-item")),
          command("create-item", "CreateItemCommand")
        )
      ),
      AppContractSnapshot()
    )
    assertEquals(issues, Nil)
  }

  test("showsRendering: rendering none of the declared entities fails; a partial subset warns") {
    val cases = List(navigation("board", "BoardPage", "/board", shows = List("task", "member")))
    val entities = List(entity("task", "Task"), entity("member", "Member"))
    val none = CompletenessCheck.showsRendering(
      contract(cases, entities),
      AppContractSnapshot(pageWirings = List(wiring("BoardPage")))
    )
    assertEquals(codes(none), List(CompletenessCode.PageShowsNoDeclaredEntity))
    assert(none.head.hint.exists(_.contains("`db.tasks.all`")), none.head.hint)
    val partial = CompletenessCheck.showsRendering(
      contract(cases, entities),
      AppContractSnapshot(pageWirings =
        List(wiring("BoardPage", referencedAppTypeRefs = List("Task")))
      )
    )
    assertEquals(codes(partial), List(CompletenessCode.PageShowsMissingEntity))
    assertEquals(partial.head.severity, Severity.Warning)
    assert(partial.head.message.contains("Member"), partial.head.message)
  }

  test("showsRendering: the hint reads the label the Schema gives the entity, backticked") {
    val issues = CompletenessCheck.showsRendering(
      contract(
        List(navigation("board", "BoardPage", "/board", shows = List("match"))),
        List(entity("match", "Match"))
      ),
      AppContractSnapshot(
        schemaLabels = List(ActualSchemaLabel("Match", "match")),
        pageWirings = List(wiring("BoardPage"))
      )
    )
    assert(issues.head.hint.exists(_.contains("(e.g. `db.`match`.all` — ")), issues.head.hint)
  }

  test("showsRendering: a page with empty shows owes nothing") {
    val issues = CompletenessCheck.showsRendering(
      contract(List(navigation("about", "AboutPage", "/about"))),
      AppContractSnapshot(pageWirings = List(wiring("AboutPage")))
    )
    assertEquals(issues, Nil)
  }

  test("usesConsumption: a declared edge without a QueryHandle fails; spec or args name consumes") {
    val cases = List(
      navigation("book", "BookingPage", "/", uses = List("available-slots")),
      query("available-slots", "AvailableSlotsQuery")
    )
    // Query args can differ from the spec object's name.
    val slotsOperation =
      operation("AvailableSlotsQuery", isOptimisticHintEmpty = false)
        .copy(kind = OperationKind.ExternalQuery, argumentRef = Some("AvailableSlotsArgs"))
    def consumption(queryHandleRefs: List[String]): List[Diagnostic] =
      CompletenessCheck.usesConsumption(
        contract(cases),
        AppContractSnapshot(
          operations = List(slotsOperation),
          pageWirings = List(
            wiring("BookingPage", queryHandleRefs = queryHandleRefs, msgCases = List("Load"))
          )
        )
      )
    assertEquals(codes(consumption(Nil)), List(CompletenessCode.QueryNotConsumed))
    assertEquals(consumption(List("AvailableSlotsQuery")), Nil)
    // Helper-built handles expose args types; `argumentRef` maps them back.
    assertEquals(consumption(List("AvailableSlotsArgs")), Nil)
  }

  test("usesConsumption: a live query on a page's uses needs a watch on the page's view path") {
    val openSlots = UseCase.LiveQuery(
      id = "open-slots",
      title = "open-slots",
      ref = "OpenSlotsQuery",
      result = ValueShape.Integer()
    )
    def consumption(
        queryHandleRefs: List[String] = Nil,
        watchedLiveQueryRefs: List[String] = Nil
    ): List[Diagnostic] =
      CompletenessCheck.usesConsumption(
        contract(
          List(navigation("book", "BookingPage", "/", uses = List("open-slots")), openSlots)
        ),
        AppContractSnapshot(
          operations = List(
            operation("OpenSlotsQuery", isOptimisticHintEmpty = false)
              .copy(kind = OperationKind.LiveQuery)
          ),
          pageWirings = List(
            wiring(
              "BookingPage",
              queryHandleRefs = queryHandleRefs,
              watchedLiveQueryRefs = watchedLiveQueryRefs
            )
          )
        )
      )
    val notWatched = Diagnostic(
      CompletenessCode.QueryNotConsumed,
      "domains[0].cases[0].uses",
      "completeness: BookingPage (route /) declares it uses live-query 'open-slots' but its " +
        "view never calls OpenSlotsQuery.watch — the page cannot show what this query answers.",
      hint = Some(
        "Call `OpenSlotsQuery.watch(args)` while view() runs, in view() or a method it calls " +
          "(not through an abstract member or a function value), and render its Pending and " +
          "Ready cases: a read in init, update() or an event handler keeps nothing current."
      ),
      source = Some(source)
    )
    assertEquals(consumption(), List(notWatched))
    assertEquals(consumption(queryHandleRefs = List("OpenSlotsQuery")), List(notWatched))
    assertEquals(consumption(watchedLiveQueryRefs = List("OpenSlotsQuery")), Nil)
  }

  test("handlerDurability: a PureHandler with a literally empty hint persists nothing") {
    val cases =
      List(
        command(
          "create-item",
          "CreateItemCommand",
          effects = NonEmptyList.of(Effect.Create("item"))
        )
      )
    val items = List(entity("item", "Item"))
    val emptyHint = CompletenessCheck.handlerDurability(
      contract(cases, items),
      AppContractSnapshot(
        operations = List(operation("CreateItemCommand", isOptimisticHintEmpty = true)),
        handlers = List(registeredHandler("CreateItemHandler", "CreateItemCommand", isPure = true))
      )
    )
    assertEquals(codes(emptyHint), List(CompletenessCode.PureHandlerPersistsNothing))
    val realHint = CompletenessCheck.handlerDurability(
      contract(cases, items),
      AppContractSnapshot(
        operations = List(operation("CreateItemCommand", isOptimisticHintEmpty = false)),
        handlers = List(registeredHandler("CreateItemHandler", "CreateItemCommand", isPure = true))
      )
    )
    assertEquals(realHint, Nil)
  }

  test("handlerDurability: a real hint is lawful for ANY effect kind — even fx-looking ones") {
    // Any effect can draft; only a literally empty hint is provably broken.
    val issues = CompletenessCheck.handlerDurability(
      contract(
        List(
          command(
            "send-mail",
            "SendMailCommand",
            effects = NonEmptyList
              .of(Effect.RequestEffect("MailRequested"), Effect.EmitEvent("MailQueued")),
            schedule = Some(ScheduleMechanism.Delayed)
          )
        )
      ),
      AppContractSnapshot(
        operations = List(operation("SendMailCommand", isOptimisticHintEmpty = false)),
        handlers = List(registeredHandler("SendMailHandler", "SendMailCommand", isPure = true))
      )
    )
    assertEquals(issues, Nil)
  }

  test("handlerDurability: a real Handler is never flagged, whatever the hint looks like") {
    val issues = CompletenessCheck.handlerDurability(
      contract(
        List(
          command(
            "send-mail",
            "SendMailCommand",
            effects = NonEmptyList.of(Effect.RequestEffect("MailRequested")),
            schedule = Some(ScheduleMechanism.Delayed)
          )
        )
      ),
      AppContractSnapshot(
        operations = List(operation("SendMailCommand", isOptimisticHintEmpty = true)),
        handlers = List(registeredHandler("SendMailHandler", "SendMailCommand", isPure = false))
      )
    )
    assertEquals(issues, Nil)
  }

  private val placeholderSpec =
    """package app
import munit.FunSuite
class HomePageSpec extends FunSuite:
  test("starter placeholder"):
    assert(true)
"""

  test("testCoverage: no test for any contract page blocks, naming the untested pages") {
    val issues = CompletenessCheck.testCoverage(
      contract(
        List(
          navigation("board", "BoardPage", "/board", shows = List("task")),
          navigation("about", "AboutPage", "/about")
        ),
        List(entity("task", "Task"))
      ),
      workspace("HomePageSpec.scala" -> placeholderSpec)
    )
    assertEquals(codes(issues), List(CompletenessCode.TestjsPlaceholderOnly))
    assert(issues.head.message.contains("BoardPage"), issues.head.message)
    assert(!issues.head.message.contains("AboutPage"), issues.head.message)
  }

  test("testCoverage: the untouched starter spec is evidence of nothing, even for HomePage") {
    // The skeleton page cannot satisfy a contract test obligation.
    val starterHomePageSpec =
      """package app
import munit.FunSuite
class HomePageSpec extends FunSuite:
  test("starter placeholder - replace with real page update tests"):
    val (_, effect) = HomePage.update(HomePage.init, empty, viewer, ctx, HomePage.Msg.NoOp)
    assert(effect != null)
"""
    val issues = CompletenessCheck.testCoverage(
      contract(
        List(navigation("home", "HomePage", "/", shows = List("task"))),
        List(entity("task", "Task"))
      ),
      workspace("HomePageSpec.scala" -> starterHomePageSpec)
    )
    assertEquals(codes(issues), List(CompletenessCode.TestjsPlaceholderOnly))
  }

  test("testCoverage: a page mentioned only in a file with no test() does not count as tested") {
    val issues = CompletenessCheck.testCoverage(
      contract(
        List(navigation("board", "BoardPage", "/board", shows = List("task"))),
        List(entity("task", "Task"))
      ),
      workspace("Helpers.scala" -> "package app\nobject Helpers:\n  val page = BoardPage\n")
    )
    assertEquals(codes(issues), List(CompletenessCode.TestjsPlaceholderOnly))
  }

  test("testCoverage: partially tested pages only warn, naming each untested page") {
    val issues = CompletenessCheck.testCoverage(
      contract(
        List(
          navigation("board", "BoardPage", "/board", shows = List("task")),
          navigation("admin", "AdminPage", "/admin", shows = List("task"))
        ),
        List(entity("task", "Task"))
      ),
      workspace(
        "BoardPageSpec.scala" ->
          "package app\nimport munit.FunSuite\nclass BoardPageSpec extends FunSuite:\n  test(\"board renders\"):\n    val model = BoardPage\n    assert(true)\n"
      )
    )
    assertEquals(codes(issues), List(CompletenessCode.PageUntested))
    assertEquals(issues.head.severity, Severity.Warning)
    assert(issues.head.message.contains("AdminPage"), issues.head.message)
  }

  test("testCoverage: an app with only static pages owes no tests") {
    val issues = CompletenessCheck.testCoverage(
      contract(List(navigation("about", "AboutPage", "/about"))),
      workspace()
    )
    assertEquals(issues, Nil)
  }

  test("inspect concatenates every check's diagnostics") {
    val issues = CompletenessCheck.inspect(
      contract(
        List(
          navigation(
            "board",
            "BoardPage",
            "/board",
            shows = List("task"),
            triggers = List("create-item"),
            uses = List("list-tasks")
          ),
          command(
            "create-item",
            "CreateItemCommand",
            effects = NonEmptyList.of(Effect.Create("task"))
          ),
          query("list-tasks", "ListTasksQuery")
        ),
        List(entity("task", "Task"))
      ),
      AppContractSnapshot(
        operations = List(operation("CreateItemCommand", isOptimisticHintEmpty = true)),
        handlers = List(registeredHandler("CreateItemHandler", "CreateItemCommand", isPure = true)),
        pageWirings = List(wiring("BoardPage", msgCases = List("Open")))
      ),
      workspace()
    )
    assertEquals(
      codes(issues).sortBy(_.wireName),
      List(
        CompletenessCode.PageShowsNoDeclaredEntity,
        CompletenessCode.PureHandlerPersistsNothing,
        CompletenessCode.QueryNotConsumed,
        CompletenessCode.TestjsPlaceholderOnly,
        CompletenessCode.TriggerNotWired
      )
    )
  }
