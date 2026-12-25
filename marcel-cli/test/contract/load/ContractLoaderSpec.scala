package marcel.cli.contract.load

import cats.data.NonEmptyList
import io.circe.{CursorOp, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.forms.IntervalEndpoint
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.contract.rules.*
import marcel.cli.env.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** The loader's outcomes and the lookups a loaded contract answers. */
final class ContractLoaderSpec extends FunSuite:
  import ContractFixtures.*

  private lazy val contract: Contract =
    ContractLoader.load(workspaceWith(Some(json(valid)))) match
      case Right(value) => value.contract
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))

  private def unreadable(raw: Option[String]): List[Diagnostic] =
    ContractLoader.load(workspaceWith(raw)) match
      case Left(rejected @ ContractRejected.Unreadable(issues)) =>
        assertEquals(rejected.report.status, ReportStatus.InvalidContract)
        assertEquals(rejected.report.contractHash, None)
        issues.toList
      case other => fail(s"expected an unreadable contract, got $other")

  private def atVersion(version: Int): String =
    valid.asJson.mapObject(_.add("schemaVersion", version.asJson)).spaces2

  test("a workspace without a contract file is unreadable and reports no hash") {
    val issues = unreadable(None)
    assertEquals(issues.map(_.code), List(ContractCode.ContractFileMissing))
    assert(issues.head.path.endsWith(WorkspaceLayout.AppContractFile), issues)
  }

  test("a legacy-only workspace loads through its legacy schema fallback") {
    val workspace = workspaceWith(None, hasSchema = false)
    workspace.write(WorkspaceLayout.LegacyAppContractFile, json(valid))
    Files.copy(
      canonicalSchemaPath,
      workspace.resolve(WorkspaceLayout.StudioDirectory).resolve("use-cases.schema.json")
    ): Unit

    assertEquals(ContractLoader.load(workspace).map(_.hash), Right(ContractHash.of(json(valid))))
  }

  test("legacy schema versions are unreadable and leave the canonical file unchanged") {
    List(7, 8, 9).foreach { version =>
      val raw = atVersion(version)
      val workspace = workspaceWith(Some(raw))

      ContractLoader.load(workspace) match
        case Left(ContractRejected.Unreadable(issues)) =>
          assert(issues.forall(_.code == ContractCode.ContractSchemaError), issues)
        case other => fail(s"expected schemaVersion $version to be unreadable, got $other")

      assertEquals(Files.readString(workspace.appContract, StandardCharsets.UTF_8), raw)
    }
  }

  test("a legacy-named contract at an old version is not promoted or rewritten") {
    val workspace = workspaceWith(None)
    val raw = atVersion(9)
    val legacyPath = workspace.resolve(WorkspaceLayout.LegacyAppContractFile)
    workspace.write(WorkspaceLayout.LegacyAppContractFile, raw)

    ContractLoader.load(workspace) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assert(issues.forall(_.code == ContractCode.ContractSchemaError), issues)
      case other => fail(s"expected the legacy-named contract to be unreadable, got $other")

    assert(!Files.exists(workspace.appContract))
    assertEquals(Files.readString(legacyPath, StandardCharsets.UTF_8), raw)
  }

  test("the canonical AppContract wins when both files exist") {
    val canonical = json(valid)
    val workspace = workspaceWith(Some(canonical))
    workspace.write(WorkspaceLayout.LegacyAppContractFile, json(dangling))

    assertEquals(ContractLoader.load(workspace).map(_.hash), Right(ContractHash.of(canonical)))
  }

  private def fixture(name: String): String =
    Files.readString(Path.of(s"marcel-cli/test/fixtures/$name.json"), StandardCharsets.UTF_8)

  private def loaded(raw: String): LoadedContract =
    ContractLoader.load(workspaceWith(Some(raw))) match
      case Right(value) => value
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))

  test("a frozen v10 contract loads as the current version, hashed by its saved text") {
    val raw = fixture("app-contract-v10")
    val document = loaded(raw).contract.document
    val appointment = document.model.entities.head

    assertEquals(loaded(raw).hash, ContractHash.of(raw))
    assertEquals(document.schemaVersion, ContractDocument.CurrentSchemaVersion)
    assertEquals(
      appointment.fields.map(_.`type`),
      List(
        ValueShape.DateTime,
        ValueShape.TimeOfDay,
        ValueShape.ListOf(ValueShape.TimeOfDay),
        ValueShape.JsonValue(Some("Integration payload."))
      )
    )
    assertEquals(document.temporalRules.map(_.anchor), List(TemporalAnchor("startsAt")))
  }

  private def parsed(raw: String): Json = parse(raw).fold(throw _, identity)

  private def queryKinds(document: ContractDocument): List[(String, OperationKind)] =
    document.operations.collect { case query: UseCase.Query => query.id -> query.kind }

  test("a v10 contract reads exactly as Studio reads it, a field default left as written") {
    assertEquals(
      parsed(ContractUpgrade.current(fixture("app-contract-v10"))),
      parsed(fixture("app-contract-v10-read-as-v13"))
    )
  }

  test("a frozen v11 contract loads its queries as external queries, hashed by its saved text") {
    val raw = fixture("app-contract-v11")
    val contract = loaded(raw)

    assertEquals(contract.hash, ContractHash.of(raw))
    assertEquals(contract.contract.document.schemaVersion, ContractDocument.CurrentSchemaVersion)
    assertEquals(
      queryKinds(contract.contract.document),
      List(
        "catalog-availability" -> OperationKind.ExternalQuery,
        "product-availability" -> OperationKind.ExternalQuery
      )
    )
  }

  test("a v11 contract reads exactly as Studio reads it") {
    assertEquals(
      parsed(ContractUpgrade.current(fixture("app-contract-v11"))),
      parsed(fixture("app-contract-v11-read-as-v13"))
    )
  }

  test("a current contract without live queries loads unchanged") {
    val raw = fixture("app-contract-v11-read-as-v13")
    val document = loaded(raw).contract.document

    assertEquals(parsed(ContractUpgrade.current(raw)), parsed(raw))
    assertEquals(loaded(raw).hash, ContractHash.of(raw))
    assertEquals(
      queryKinds(document),
      List(
        "catalog-availability" -> OperationKind.ExternalQuery,
        "product-availability" -> OperationKind.ExternalQuery
      )
    )
  }

  test("a v11 read renames only a use case's query type, as Studio reads it") {
    val previous =
      """{"schemaVersion": 11, "type": "query", "domains": [{"cases": [{"type": "query",
        |"subcases": [{"type": "query"}], "args": [{"default": {"type": "query"}}]}]}]}""".stripMargin
    assertEquals(
      parsed(ContractUpgrade.current(previous)),
      parsed(
        """{"schemaVersion": 13, "type": "query", "domains": [{"cases": [{"type": "external-query",
          |"subcases": [{"type": "external-query"}], "args": [{"default": {"type": "query"}}]}]}]}""".stripMargin
      )
    )
  }

  test("a v10 contract's queries read as external queries, as Studio reads it") {
    val previous =
      """{"schemaVersion": 10, "domains": [{"cases": [{"type": "query",
        |"subcases": [{"type": "query"}], "args": [{"type": {"kind": "time"}}]}]}]}""".stripMargin
    assertEquals(
      parsed(ContractUpgrade.current(previous)),
      parsed(
        """{"schemaVersion": 13, "domains": [{"cases": [{"type": "external-query",
          |"subcases": [{"type": "external-query"}], "args": [{"type": {"kind": "timeofday"}}]}]}]}""".stripMargin
      )
    )
  }

  test("a v10 object with both anchor and anchorField keeps both for the schema to reject") {
    val rule = Json.obj(
      "anchor" -> Json.obj("field" -> "startsAt".asJson),
      "anchorField" -> "endsAt".asJson
    )
    val previous = Json.obj("schemaVersion" -> 10.asJson, "temporalRules" -> Json.arr(rule))
    assertEquals(
      parsed(ContractUpgrade.current(previous.noSpaces)),
      Json.obj("schemaVersion" -> 13.asJson, "temporalRules" -> Json.arr(rule))
    )
  }

  test("a frozen v12 contract reads as v13 with nothing but its version changed") {
    val frozen = fixture("app-contract-v12-intervals")
    assertEquals(
      parsed(ContractUpgrade.current(frozen)),
      parsed(frozen).mapObject(_.add("schemaVersion", 13.asJson))
    )
    assertEquals(loaded(frozen).contract.document.schemaVersion, 13)
  }

  test("a frozen v12 edit with copied fields reads as v13 and stays valid") {
    val frozen = fixture("app-contract-v12-edit")
    assertEquals(
      parsed(ContractUpgrade.current(frozen)),
      parsed(frozen).mapObject(_.add("schemaVersion", 13.asJson))
    )
    val contract = loaded(frozen)
    assertEquals(contract.hash, ContractHash.of(frozen))
    assertEquals(contract.contract.document.schemaVersion, 13)
  }

  test("a patch argument loads with its entity, shape and fields") {
    val command = loaded(fixture("app-contract-v13-patch")).contract.document.commands
      .find(_.id == "replan-stay")
      .getOrElse(fail("replan-stay is missing"))
    assertEquals(
      command.args,
      List(
        PatchArgument(
          "stay",
          "Stay",
          PatchOf("stay", "StayPlans", NonEmptyList.of("nights", "massage"))
        ),
        Field("notifyGuest", "Notify guest", ValueShape.Bool)
      )
    )
  }

  test("only a contract older than v13 is rewritten on read") {
    val current = fixture("app-contract-v13-patch")
    List(current, atVersion(9), "{not json").foreach(raw =>
      assertEquals(ContractUpgrade.current(raw), raw)
    )
  }

  test("a quoted schema version is no v10 contract, as Studio reads it") {
    val quoted = fixture("app-contract-v10-quoted-version")
    assertEquals(ContractUpgrade.current(quoted), quoted)
  }

  test("an interval anchor loads with the endpoint it names") {
    assertEquals(
      loaded(fixture("app-contract-v12-intervals")).contract.document.temporalRules.map(_.anchor),
      List(
        TemporalAnchor("session", Some(IntervalEndpoint.Start)),
        TemporalAnchor("massage", Some(IntervalEndpoint.End))
      )
    )
  }

  test("an invalid canonical AppContract never falls through to the legacy file") {
    val workspace = workspaceWith(Some("""{"schemaVersion": 13}"""))
    workspace.write(WorkspaceLayout.LegacyAppContractFile, json(valid))

    ContractLoader.load(workspace) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assert(issues.exists(_.code == ContractCode.ContractSchemaError), issues)
      case other => fail(s"expected the canonical document to be rejected, got $other")
  }

  test("an unreadable canonical path never falls through to the legacy file") {
    val workspace = workspaceWith(None)
    workspace.write(WorkspaceLayout.LegacyAppContractFile, json(valid))
    Files.createDirectories(workspace.appContract)

    ContractLoader.load(workspace) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assertEquals(issues.map(_.code).toList, List(ContractCode.ContractFileMissing))
        assertEquals(issues.head.path, workspace.appContract.toString)
      case other => fail(s"expected the canonical path to be unreadable, got $other")
  }

  private def isSiblingSchema(workspace: WorkspaceLayout): Boolean =
    val contractPath = workspace.appContract
    CliEnv.contractSchemaPath(contractPath) ==
      contractPath.resolveSibling("app-contract.schema.json").toAbsolutePath.normalize

  test("a missing schema file is unreadable") {
    val workspace = workspaceWith(Some(json(valid)), hasSchema = false)
    assume(isSiblingSchema(workspace), "the environment points the schema elsewhere")
    ContractLoader.load(workspace) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assertEquals(issues.map(_.code).toList, List(ContractCode.ContractSchemaMissing))
      case other => fail(s"expected an unreadable contract, got $other")
  }

  test("JSON the schema rejects never reaches the decoder") {
    val offSchema = valid.asJson.deepDropNullValues.deepMerge(Json.obj("extra" -> true.asJson))
    val issues = unreadable(Some(offSchema.spaces2))
    assert(issues.nonEmpty && issues.forall(_.code == ContractCode.ContractSchemaError), issues)
  }

  test("JSON the decoder refuses is a decode error at its path, with a hint") {
    val workspace = workspaceWith(Some("""{"schemaVersion": "nine"}"""), hasSchema = false)
    assume(isSiblingSchema(workspace), "the environment points the schema elsewhere")
    Files.writeString(
      workspace.resolve(WorkspaceLayout.StudioDirectory).resolve("app-contract.schema.json"),
      "{}"
    )
    ContractLoader.load(workspace) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assertEquals(issues.map(_.code).toList, List(ContractCode.ContractDecodeError))
        assertEquals(issues.head.path, "schemaVersion")
        assert(issues.head.hint.exists(_.contains("schemaVersion 13")), issues)
      case other => fail(s"expected an unreadable contract, got $other")
  }

  test("cursorPath renders a decoder history as the path users see") {
    assertEquals(
      ContractLoader.cursorPath(
        List(CursorOp.DownField("id"), CursorOp.DownArray, CursorOp.DownField("requirements"))
      ),
      "requirements[].id"
    )
    assertEquals(
      ContractLoader.cursorPath(
        List(
          CursorOp.DownField("title"),
          CursorOp.MoveRight,
          CursorOp.DownArray,
          CursorOp.DownField("useCases")
        )
      ),
      "useCases[][].title"
    )
    assertEquals(ContractLoader.cursorPath(Nil), "")
  }

  test("a fresh header that names an identity never reaches the decoder") {
    val raw = ContractDocument.Empty.asJson.mapObject(_.add("identity", "logged-in".asJson)).spaces2
    ContractLoader.fromJson(raw, canonicalSchemaPath) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assert(issues.forall(_.code == ContractCode.ContractSchemaError), issues)
      case other => fail(s"expected an off-schema contract, got $other")
  }

  test("a blank app title is a schema error at app, so the contract is unreadable") {
    val blankTitled = valid.asJson.mapObject(
      _.mapValues(_.deepDropNullValues).add("app", " ".asJson)
    )
    val issues = unreadable(Some(blankTitled.spaces2))
    assertEquals(
      issues.map(issue => issue.code -> issue.path),
      List(ContractCode.ContractSchemaError -> "app")
    )
    assert(issues.forall(_.hint.nonEmpty), issues)
  }

  test("a semantic error rejects the contract with its hash and every issue") {
    val raw = json(dangling)
    ContractLoader.load(workspaceWith(Some(raw))) match
      case Left(rejected @ ContractRejected.Invalid(hash, issues)) =>
        assertEquals(hash, ContractHash.of(raw))
        assert(issues.exists(_.code == ContractCode.UnknownEntityRef), issues)
        assertEquals(rejected.report.status, ReportStatus.InvalidContract)
        assertEquals(rejected.report.contractHash, Some(hash))
      case other => fail(s"expected an invalid contract, got $other")
  }

  test("a valid contract loads with the hash of its file and only warnings") {
    val raw = json(valid)
    ContractLoader.load(workspaceWith(Some(raw))) match
      case Right(value) =>
        assertEquals(value.hash, ContractHash.of(raw))
        assert(value.warnings.forall(_.severity == Severity.Warning), value.warnings)
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
  }

  test("fromJson runs every phase after reading, as load does") {
    val raw = json(valid)
    assertEquals(
      ContractLoader.fromJson(raw, canonicalSchemaPath).map(_.hash),
      Right(ContractHash.of(raw))
    )
    ContractLoader.fromJson("""{"schemaVersion": 13}""", canonicalSchemaPath) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assert(issues.forall(_.code == ContractCode.ContractSchemaError), issues)
      case other => fail(s"expected an off-schema contract, got $other")
    ContractLoader.fromJson(json(dangling), canonicalSchemaPath) match
      case Left(ContractRejected.Invalid(_, issues)) =>
        assert(issues.exists(_.code == ContractCode.UnknownEntityRef), issues)
      case other => fail(s"expected an invalid contract, got $other")
  }

  test("the test builder refuses a document the schema rejects") {
    val offSchema = valid.copy(schemaVersion = 6)
    assert(unreadableIssuesOf(offSchema).exists(_.code == ContractCode.ContractSchemaError))
    intercept[AssertionError](issuesOf(offSchema)): Unit
    intercept[AssertionError](unreadableIssuesOf(valid)): Unit
    intercept[AssertionError](loadedContract(offSchema)): Unit
    assertEquals(loadedContract(valid).document.model, valid.model)
  }

  test("checked answers the dangling references before any semantic rule") {
    ContractLoader.checkedContract(blankEntityTitled(dangling)) match
      case Left(issues) =>
        assertEquals(issues.map(_.code).toList, List(ContractCode.UnknownEntityRef))
      case Right(_) => fail("expected the dangling effect to reject the document")
  }

  test("checked answers every semantic issue once the references resolve") {
    val document = blankEntityTitled(valid)
    ContractLoader.checkedContract(document) match
      case Left(issues) =>
        val references =
          ContractReferences.resolve(document).getOrElse(fail("expected the document to resolve"))
        assertEquals(issues.toList, ContractValidator.validate(references))
        assertEquals(
          issues.toList.filter(_.severity == Severity.Error).map(issue => issue.code -> issue.path),
          List(ContractCode.TitleRequired -> "model.entities[0].title")
        )
      case Right(_) => fail("expected the blank entity title to reject the document")
  }

  test("checked answers a clean document's contract with its warnings") {
    ContractLoader.checkedContract(valid) match
      case Right((checkedContract, warnings)) =>
        assertEquals(checkedContract.document.model, valid.model)
        assert(warnings.forall(_.severity == Severity.Warning), warnings)
      case Left(issues) => fail(issues.toList.mkString("\n"))
  }

  test("drivers lists every use case driving an edge, subcases and domains in order") {
    assertEquals(
      contract.document.drivers("appointment", "cancel").map(_.id),
      List("cancel-flow", "client-cancel", "staff-cancel", "batch-cancel")
    )
    assert(contract.document.isDriven("appointment", "cancel"))
  }

  test("drivers keys an edge by its entity as well as its transition") {
    assertEquals(contract.document.drivers("invoice", "cancel"), Nil)
    assert(!contract.document.isDriven("invoice", "cancel"))
    assertEquals(contract.document.drivers("invoice", "void"), Nil)
    assert(!contract.document.isDriven("invoice", "void"))
  }

  test("drivers indexes every transition effect of a single use case") {
    assertEquals(
      contract.document.drivers("appointment", "mark-no-show").map(_.id),
      List("close-out")
    )
    assertEquals(contract.document.drivers("invoice", "settle").map(_.id), List("close-out"))
  }

  test("a use case whose effects drive no transition drives nothing") {
    val drivingIds = contract.document.transitions.flatMap((entity, transition) =>
      contract.document.drivers(entity.id, transition.id).map(_.id)
    )
    assert(!drivingIds.contains("open-invoice"), drivingIds)
  }

  test("the skeleton's empty contract has no transitions and no drivers") {
    val skeleton = Files.readString(Path.of("framework/.skeleton/.studio/app-contract.json"))
    val empty = ContractLoader.load(workspaceWith(Some(skeleton))) match
      case Right(value) => value.contract
      case Left(rejected) => fail(rejected.report.issues.mkString("\n"))
    assertEquals(empty.document.transitions, Nil)
    assertEquals(empty.document.drivers("appointment", "cancel"), Nil)
  }

  test("transitions pairs every lifecycle edge with its entity") {
    assertEquals(
      contract.document.transitions.map((entity, transition) => entity.id -> transition.id),
      List(
        "appointment" -> "cancel",
        "appointment" -> "mark-no-show",
        "invoice" -> "void",
        "invoice" -> "settle"
      )
    )
  }

  private lazy val appointmentLifecycle: Lifecycle =
    contract.document.model.entities.head.lifecycle.getOrElse(fail("appointment has a lifecycle"))

  test("lookups answer the declaration a node of the document names") {
    val cancelEffect = clientCancel.effects.collectFirst { case effect: Effect.Transition =>
      effect
    }
    assertEquals(cancelEffect.map(contract.entity(_).ref), Some("Appointment"))
    assertEquals(cancelEffect.map(contract.transition(_).ref), Some("AppointmentCancelCommand"))
    val cancelWindow = contract.document.allRules.head
    assertEquals(contract.governedUseCases(cancelWindow).map(_.ref), List("ClientCancelCommand"))
    assertEquals(contract.enumeration(appointmentLifecycle).ref, "AppointmentStatus")
  }

  test("a reference field targets an app entity or a framework system entity") {
    val appointmentReference = ValueShape.Reference("appointment")
    assertEquals(
      Some(contract.target(appointmentReference)).collect { case ReferenceTarget.App(entity) =>
        entity.ref
      },
      Some("Appointment")
    )
    assertEquals(contract.targetRef(appointmentReference), "Appointment")
    assertEquals(
      contract.target(ValueShape.Reference("user")),
      ReferenceTarget.System(SystemEntity.User)
    )
    assertEquals(contract.targetRef(ValueShape.Reference("user")), "User")
  }

  test("a lifecycle resolves its initial state and each edge's states to enum values") {
    assertEquals(contract.initialState(appointmentLifecycle).ref, "Confirmed")
    assertEquals(
      contract
        .edges(appointmentLifecycle)
        .map(edge => (edge.transition.id, edge.from.toList.map(_.ref), edge.to.ref)),
      List(
        ("cancel", List("Confirmed"), "Cancelled"),
        ("mark-no-show", List("Confirmed"), "NoShow")
      )
    )
  }

  test("an enum shape resolves to the enumeration it names") {
    assertEquals(
      contract.enumeration(ValueShape.EnumRef("appointment-status")).ref,
      "AppointmentStatus"
    )
    assertEquals(contract.enumeration(ValueShape.EnumRef("invoice-status")).ref, "InvoiceStatus")
  }

  test("enforcementPath indexes an enforcement only when the rule has several") {
    val single = Rule("r", "R", None, Nil, RuleSeverity.Blocking, Enforcement.Advisory)
    val several =
      single.copy(enforcement = NonEmptyList.of(Enforcement.Advisory, Enforcement.Advisory))
    assertEquals(ContractDocument.enforcementPath("rules[0]", single, 0), "rules[0].enforcement")
    assertEquals(
      ContractDocument.enforcementPath("rules[0]", several, 1),
      "rules[0].enforcement[1]"
    )
  }

  test("useCasePath locates cases and subcases by position") {
    def pathOf(id: String): String =
      contract.document.useCasePath(
        contract.document.allCases.find(_.id == id).getOrElse(fail(s"no use case '$id'"))
      )
    assertEquals(pathOf("cancel-flow"), "domains[0].cases[0]")
    assertEquals(pathOf("client-cancel"), "domains[0].cases[0].subcases[0]")
    assertEquals(pathOf("batch-cancel"), "domains[1].cases[1]")
    intercept[IllegalStateException](
      contract.document.useCasePath(clientCancel.copy(id = "missing"))
    ): Unit
  }
