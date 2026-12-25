package marcel.cli.contract.load

import marcel.cli.commands.ContractValidateCommand
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import cats.data.NonEmptyList
import io.circe.parser.decode
import io.circe.syntax.*
import munit.FunSuite

import java.nio.file.{Files, Path, StandardCopyOption}

/** Covers the structured-requirements model, encoding, and input validation. */
class StructuredRequirementsSpec extends FunSuite:

  private def requirementId(raw: String): RequirementId = RequirementId.unsafe(raw)
  private def allowedValues(first: Long, second: Long, rest: Long*): AllowedValueSet =
    AllowedValueSet.unsafe(first, second, rest*)
  private def allowedLabels(first: String, second: String, rest: String*): AllowedLabelSet =
    AllowedLabelSet.unsafe(first, second, rest*)
  private def nonNegativeCount(value: Long): NonNegativeCount = NonNegativeCount.unsafe(value)
  private def nonBlankText(raw: String): NonBlankText = NonBlankText.unsafe(raw)
  private def positiveTimeAmount(value: Long): PositiveTimeAmount = PositiveTimeAmount.unsafe(value)
  private def delivers(value: RequirementValue): DecisionOutcome =
    DecisionOutcome.Delivers(DeliverableValue.unsafe(value))

  private def assertDecodeErrorWithoutSchema(name: String, requirement: String): Unit =
    val workspace = WorkspaceLayout(Files.createTempDirectory(s"marcel-requirements-$name"))
    val requirementsPath = workspace.resolve("structured-requirements.json")
    Files.writeString(
      requirementsPath,
      s"""{"schemaVersion":1,"requirements":[$requirement]}"""
    ): Unit
    StructuredRequirementsSource.load(requirementsPath, None) match
      case StructuredRequirementsSource.RequirementsLoad.Invalid(issues) =>
        assertEquals(issues.map(_.code), List(RequirementsCode.RequirementsDecodeError))
      case other => fail(s"expected an invalid file for $name, got $other")

  test("a requirement id is parsed, not assumed") {
    assertEquals(RequirementId.parse("R-1").map(_.value), Right("R-1"))
    assertEquals(RequirementId.parse("R-42").map(_.value), Right("R-42"))
    assert(RequirementId.parse("R-0").isLeft)
    assert(RequirementId.parse("R1").isLeft)
    assert(RequirementId.parse("r-1").isLeft)
    assert(RequirementId.parse("").isLeft)
  }

  test("requirement ids sort by number, so R-9 comes before R-10") {
    val sorted = List("R-10", "R-2", "R-9").map(requirementId).sorted.map(_.value)
    assertEquals(sorted, List("R-2", "R-9", "R-10"))
  }

  test("quantity units encode and decode their wire values, and refuse unknown input") {
    assertEquals(QuantityUnit.Characters.asJson.noSpaces, "\"characters\"")
    assertEquals(decode[QuantityUnit]("\"none\""), Right(QuantityUnit.None))
    assert(decode[QuantityUnit]("\"pixels\"").isLeft)
  }

  test("time units encode and decode their wire values, and refuse unknown input") {
    assertEquals(TimeUnit.Hours.asJson.noSpaces, "\"hours\"")
    assertEquals(decode[TimeUnit]("\"hours\""), Right(TimeUnit.Hours))
    assert(decode[TimeUnit]("\"weeks\"").isLeft)
  }

  test("text formats encode and decode their wire values, and refuse unknown input") {
    assertEquals(TextFormatKind.Phone.asJson.noSpaces, "\"phone\"")
    assertEquals(TextFormatKind.HexColor.asJson.noSpaces, "\"hex-color\"")
    assertEquals(decode[TextFormatKind]("\"hex-color\""), Right(TextFormatKind.HexColor))
    assertEquals(decode[TextFormatKind]("\"phone\""), Right(TextFormatKind.Phone))
    assert(decode[TextFormatKind]("\"markdown\"").isLeft)
  }

  test("audiences encode and decode their wire values, and refuse unknown input") {
    assertEquals(AudienceKind.SignedIn.asJson.noSpaces, "\"signed-in\"")
    assertEquals(decode[AudienceKind]("\"signed-in\""), Right(AudienceKind.SignedIn))
    assert(decode[AudienceKind]("\"administrator\"").isLeft)
  }

  test("qualitative topics encode and decode their wire values, and refuse unknown input") {
    assertEquals(QualitativeTopic.LifecycleGuard.asJson.noSpaces, "\"lifecycle-guard\"")
    assertEquals(
      decode[QualitativeTopic]("\"lifecycle-guard\""),
      Right(QualitativeTopic.LifecycleGuard)
    )
    assert(decode[QualitativeTopic]("\"performance\"").isLeft)
  }

  test("bound directions encode and decode their wire values, and refuse unknown input") {
    assertEquals(BoundDirection.Maximum.asJson.noSpaces, "\"maximum\"")
    assertEquals(decode[BoundDirection]("\"minimum\""), Right(BoundDirection.Minimum))
    assert(decode[BoundDirection]("\"at-most\"").isLeft)
  }

  test("every value kind round-trips through its wire form") {
    val values = List(
      RequirementValue.AllowedValues(allowedValues(15, 30), QuantityUnit.Minutes),
      RequirementValue.AllowedLabels(allowedLabels("a", "b")),
      RequirementValue.NumericBound(BoundDirection.Minimum, 1, QuantityUnit.Hours, true),
      RequirementValue.ExactCount(nonNegativeCount(6), QuantityUnit.Characters),
      RequirementValue.MinTimeBefore(positiveTimeAmount(3), TimeUnit.Hours, true),
      RequirementValue.MinTimeAfter(positiveTimeAmount(1), TimeUnit.Days, false),
      RequirementValue.TextFormat(TextFormatKind.Phone),
      RequirementValue.Audience(AudienceKind.Public),
      RequirementValue.Qualitative(QualitativeTopic.TemporalPolicy)
    )
    values.foreach(value =>
      assertEquals(decode[RequirementValue](value.asJson.noSpaces), Right(value), value.kind)
    )
  }

  test("the kinds are the contract facets' own names, so a reader knows which facet answers") {
    assertEquals(
      RequirementValue.AllowedValues(allowedValues(15, 30), QuantityUnit.Minutes).kind.wireName,
      "allowed-values"
    )
    assertEquals(
      RequirementValue.MinTimeBefore(positiveTimeAmount(3), TimeUnit.Hours, true).kind.wireName,
      "min-time-before"
    )
    assertEquals(
      RequirementValue.MinTimeAfter(positiveTimeAmount(3), TimeUnit.Hours, true).kind.wireName,
      "min-time-after"
    )
    assertEquals(RequirementValue.Audience(AudienceKind.Owner).kind.wireName, "audience")
    assertEquals(
      RequirementValue.Qualitative(QualitativeTopic.Selection).kind.wireName,
      "qualitative"
    )
  }

  test("before and after are two kinds, not one kind with a direction") {
    // Direction belongs to a specific requirement kind.
    assertEquals(
      decode[RequirementValue](
        """{"kind":"min-time-after","amount":2,"unit":"days","inclusive":true}"""
      ),
      Right(RequirementValue.MinTimeAfter(positiveTimeAmount(2), TimeUnit.Days, true))
    )
    assert(
      decode[RequirementValue](
        """{"kind":"min-time-before","amount":2,"unit":"cents","inclusive":true}"""
      ).isLeft
    )
  }

  test("an unknown value kind is refused, not silently dropped") {
    assert(decode[RequirementValue]("""{"kind":"vibes"}""").isLeft)
  }

  test("a requirement carries its quote and its optional plan sentence") {
    val entry = Requirement(
      requirementId("R-1"),
      nonBlankText("duração em minutos (15/30/45/60/90)"),
      nonBlankText("a duração de um serviço"),
      RequirementValue.AllowedValues(allowedValues(15, 30, 45, 60, 90), QuantityUnit.Minutes),
      plan = Some("Serviço: nome, descrição, duração, preço, ativo/inativo"),
      ambiguity = None
    )
    assertEquals(decode[Requirement](entry.asJson.noSpaces), Right(entry))
    val bare = decode[Requirement](
      """{"id":"R-2","quote":"q","subject":"s","value":{"kind":"qualitative","topic":"invariant"}}"""
    )
    assertEquals(bare.map(_.plan), Right(None))
    assertEquals(bare.map(_.ambiguity), Right(None))
  }

  test("a decision outcome is a delivered value or nothing at all") {
    List(
      DecisionOutcome.Dropped,
      delivers(RequirementValue.Audience(AudienceKind.Owner))
    ).foreach(outcome =>
      assertEquals(
        decode[DecisionOutcome](outcome.asJson.noSpaces),
        Right(outcome),
        outcome.toString
      )
    )
    assertEquals(decode[DecisionOutcome]("""{"kind":"dropped"}"""), Right(DecisionOutcome.Dropped))
    assertEquals(
      decode[DecisionOutcome]("""{"kind":"exact-count","amount":10,"unit":"characters"}"""),
      Right(delivers(RequirementValue.ExactCount(nonNegativeCount(10), QuantityUnit.Characters)))
    )
  }

  test("a qualitative clause cannot be a decision's outcome — it would say nothing") {
    assertEquals(
      decode[DecisionOutcome]("""{"kind":"qualitative","topic":"presentation"}""").left
        .map(_.getMessage),
      Left(
        "DecodingFailure at .kind: expected one of allowed-values, allowed-labels, " +
          "numeric-bound, exact-count, min-time-before, min-time-after, text-format, audience, " +
          "dropped, got 'qualitative'"
      )
    )
  }

  test("a decision outcome's kind is a deliverable kind, or dropped") {
    assertEquals(
      DecisionOutcome.Kind.values.map(_.wireName),
      List(
        "allowed-values",
        "allowed-labels",
        "numeric-bound",
        "exact-count",
        "min-time-before",
        "min-time-after",
        "text-format",
        "audience",
        "dropped"
      )
    )
  }

  test("every requirement value kind but qualitative is deliverable") {
    assertEquals[Option[RequirementValue.Kind], Option[RequirementValue.Kind]](
      DeliverableKind.from(RequirementValue.Kind.Audience),
      Some(RequirementValue.Kind.Audience)
    )
    assertEquals(DeliverableKind.from(RequirementValue.Kind.Qualitative), None)
  }

  test("a deliverable value's fields decode under its deliverable kind") {
    val audienceKind = DeliverableKind.from(RequirementValue.Kind.Audience).get
    assertEquals(
      decode("""{"audience":"owner"}""")(using DeliverableValue.fieldsDecoder(audienceKind)),
      Right(DeliverableValue.unsafe(RequirementValue.Audience(AudienceKind.Owner)))
    )
  }

  test("a qualitative clause is not a deliverable value") {
    intercept[IllegalArgumentException](
      DeliverableValue.unsafe(RequirementValue.Qualitative(QualitativeTopic.Presentation))
    )
  }

  test("a value's fields decode under the kind read before them") {
    assertEquals(
      decode("""{"audience":"owner"}""")(using
        RequirementValue.fieldsDecoder(RequirementValue.Kind.Audience)
      ),
      Right(RequirementValue.Audience(AudienceKind.Owner))
    )
    assert(
      decode("""{"audience":"owner"}""")(using
        RequirementValue.fieldsDecoder(RequirementValue.Kind.TextFormat)
      ).isLeft
    )
  }

  test("a deviation round-trips whole, satisfies and reason included") {
    val deviation = ContractDecision.Deviation(
      "secure-invite-code",
      NonEmptyList.of(requirementId("R-2")),
      delivers(RequirementValue.ExactCount(nonNegativeCount(8), QuantityUnit.Characters)),
      nonBlankText("A six-character Base32 code is 30 bits; the framework's floor is 40.")
    )
    assertEquals(decode[ContractDecision](deviation.asJson.noSpaces), Right(deviation))
  }

  test("a resolution round-trips whole, question and answer included") {
    val resolution = ContractDecision.Resolution(
      "cancel-window-inclusive",
      List(requirementId("R-12")),
      nonBlankText("Is cancelling allowed at exactly 3 hours before the start?"),
      nonBlankText("Yes: the deadline instant is inside the window.")
    )
    assertEquals(decode[ContractDecision](resolution.asJson.noSpaces), Right(resolution))
  }

  test("a decision without a kind does not decode — there is no default kind to fall back on") {
    val withoutKind =
      """{"id":"secure-invite-code","satisfies":["R-2"],"chosen":{"kind":"dropped"},"reason":"x"}"""
    assert(decode[ContractDecision](withoutKind).isLeft)
    assert(decode[ContractDecision]("""{"kind":"guess","id":"a"}""").isLeft)
  }

  test("a deviation deviates from something, so its satisfies cannot be empty") {
    val deviation =
      """{"kind":"deviation","id":"a","satisfies":[],"chosen":{"kind":"dropped"},"reason":"x"}"""
    assert(decode[ContractDecision](deviation).isLeft)
  }

  test("a resolution may satisfy nothing — the request was silent on the point") {
    assertEquals(
      decode[ContractDecision](
        """{"kind":"resolution","id":"slot-release","question":"q?","answer":"a."}"""
      ),
      Right(
        ContractDecision.Resolution("slot-release", Nil, nonBlankText("q?"), nonBlankText("a."))
      )
    )
  }

  test("a resolution's question and answer are prose, so neither may be blank") {
    assert(
      decode[ContractDecision](
        """{"kind":"resolution","id":"a","question":"","answer":"a."}"""
      ).isLeft
    )
    assert(
      decode[ContractDecision](
        """{"kind":"resolution","id":"a","question":"q?","answer":""}"""
      ).isLeft
    )
    assert(
      decode[ContractDecision](
        """{"kind":"resolution","id":"a","question":"  ","answer":"a."}"""
      ).isLeft
    )
  }

  test("a resolution the request was silent about writes no satisfies at all") {
    val silent = ContractDecision.Resolution(
      "slot-release",
      Nil,
      nonBlankText("Is cancelling allowed at exactly 3 hours before the start?"),
      nonBlankText("Yes: the deadline instant is inside the window.")
    )
    assertEquals(
      silent.asJson.asObject.map(_.keys.toList),
      Some(List("kind", "id", "question", "answer"))
    )
    assertEquals(decode[ContractDecision](silent.asJson.noSpaces), Right(silent))
  }

  test("decision ids are stable, unique identities across both kinds") {
    val deviation = ContractDecision.Deviation(
      "secure-invite-code",
      NonEmptyList.of(requirementId("R-2")),
      DecisionOutcome.Dropped,
      nonBlankText("The requested code is below the framework's security floor.")
    )
    val resolution = ContractDecision.Resolution(
      "secure-invite-code",
      Nil,
      nonBlankText("How long is the invite code?"),
      nonBlankText("Ten characters.")
    )
    val issues = ContractFixtures.issuesOf(
      ContractDocument.Empty.copy(decisions = List(deviation, resolution))
    )
    assertEquals(
      issues.filter(_.code == ContractCode.DuplicateDecisionId).map(_.path),
      List("decisions[1].id")
    )
  }

  test("a workspace with no structured requirements produces no diagnostics at all") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-requirements-absent"))
    assertEquals(
      StructuredRequirementsSource.load(workspace.structuredRequirements, None),
      StructuredRequirementsSource.RequirementsLoad.Absent
    )
    assertEquals(StructuredRequirementsSource.diagnostics(workspace), Nil)
  }

  test("a file that is not JSON, or of another version, is refused rather than ignored") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-requirements-invalid"))
    val requirementsPath = workspace.resolve("structured-requirements.json")

    Files.writeString(requirementsPath, "{ not json"): Unit
    assert(
      StructuredRequirementsSource
        .load(requirementsPath, None)
        .isInstanceOf[StructuredRequirementsSource.RequirementsLoad.Invalid]
    )

    Files.writeString(requirementsPath, """{"schemaVersion": 2, "requirements": []}"""): Unit
    StructuredRequirementsSource.load(requirementsPath, None) match
      case StructuredRequirementsSource.RequirementsLoad.Invalid(issues) =>
        assertEquals(issues.map(_.code), List(RequirementsCode.UnsupportedRequirementsVersion))
      case other => fail(s"expected an invalid file, got $other")
  }

  test("decoding without a schema still refuses an empty allowed-values set") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-requirements-empty-values"))
    val requirementsPath = workspace.resolve("structured-requirements.json")
    Files.writeString(
      requirementsPath,
      """{"schemaVersion":1,"requirements":[{"id":"R-1","quote":"q","subject":"s","value":{"kind":"allowed-values","values":[],"unit":"minutes"}}]}"""
    ): Unit

    StructuredRequirementsSource.load(requirementsPath, None) match
      case StructuredRequirementsSource.RequirementsLoad.Invalid(issues) =>
        assertEquals(issues.map(_.code), List(RequirementsCode.RequirementsDecodeError))
      case other => fail(s"expected an invalid file, got $other")
  }

  test("decoding without a schema still refuses a zero minimum time") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-requirements-zero-time"))
    val requirementsPath = workspace.resolve("structured-requirements.json")
    Files.writeString(
      requirementsPath,
      """{"schemaVersion":1,"requirements":[{"id":"R-1","quote":"q","subject":"s","value":{"kind":"min-time-before","amount":0,"unit":"hours","inclusive":true}}]}"""
    ): Unit

    StructuredRequirementsSource.load(requirementsPath, None) match
      case StructuredRequirementsSource.RequirementsLoad.Invalid(issues) =>
        assertEquals(issues.map(_.code), List(RequirementsCode.RequirementsDecodeError))
      case other => fail(s"expected an invalid file, got $other")
  }

  test("decoding without a schema enforces every allowed-value set invariant") {
    val malformedValues = List(
      "singleton-values" ->
        """{"kind":"allowed-values","values":[15],"unit":"minutes"}""",
      "duplicate-values" ->
        """{"kind":"allowed-values","values":[15,15],"unit":"minutes"}""",
      "singleton-labels" -> """{"kind":"allowed-labels","labels":["pending"]}""",
      "duplicate-labels" ->
        """{"kind":"allowed-labels","labels":["pending","pending"]}""",
      "empty-label" -> """{"kind":"allowed-labels","labels":["pending",""]}"""
    )
    malformedValues.foreach: (name, value) =>
      assertDecodeErrorWithoutSchema(
        name,
        s"""{"id":"R-1","quote":"q","subject":"s","value":$value}"""
      )
  }

  test("an allowed-value set's minimum is its smallest value, wherever it is listed") {
    assertEquals(allowedValues(30, -5, 15).minimum, -5L)
  }

  test("decoding without a schema enforces non-negative counts and non-empty requirement text") {
    assertDecodeErrorWithoutSchema(
      "negative-count",
      """{"id":"R-1","quote":"q","subject":"s","value":{"kind":"exact-count","amount":-1,"unit":"items"}}"""
    )
    assertDecodeErrorWithoutSchema(
      "empty-quote",
      """{"id":"R-1","quote":"","subject":"s","value":{"kind":"qualitative","topic":"invariant"}}"""
    )
    assertDecodeErrorWithoutSchema(
      "empty-subject",
      """{"id":"R-1","quote":"q","subject":"","value":{"kind":"qualitative","topic":"invariant"}}"""
    )
  }

  test("two entries with the same id are refused: every satisfies pointing at it is ambiguous") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-requirements-duplicate"))
    val requirementsPath = workspace.resolve("structured-requirements.json")
    val entry = Requirement(
      requirementId("R-1"),
      nonBlankText("quoted clause"),
      nonBlankText("the thing"),
      RequirementValue.Qualitative(QualitativeTopic.Invariant)
    )
    Files.writeString(
      requirementsPath,
      StructuredRequirements(requirements = List(entry, entry)).asJson.noSpaces
    ): Unit
    StructuredRequirementsSource.load(requirementsPath, None) match
      case StructuredRequirementsSource.RequirementsLoad.Invalid(issues) =>
        assertEquals(issues.map(_.code), List(RequirementsCode.DuplicateRequirementId))
      case other => fail(s"expected an invalid file, got $other")
  }

  test("a well-formed file loads, and contract validate says nothing about it") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-requirements-ok"))
    val studio = workspace.resolve(".studio")
    Files.createDirectories(studio): Unit
    val entry = Requirement(
      requirementId("R-1"),
      nonBlankText("Cliente pode cancelar pelo código até 3 horas antes do horário."),
      nonBlankText("o prazo do cliente para cancelar sozinho"),
      RequirementValue.MinTimeBefore(positiveTimeAmount(3), TimeUnit.Hours, isInclusive = true)
    )
    Files.writeString(
      workspace.structuredRequirements,
      StructuredRequirements(requirements = List(entry)).asJson.spaces2
    ): Unit
    StructuredRequirementsSource.load(workspace.structuredRequirements, None) match
      case StructuredRequirementsSource.RequirementsLoad.Loaded(loaded) =>
        assertEquals(loaded.requirements.map(_.id), List(requirementId("R-1")))
      case other => fail(s"expected a loaded file, got $other")
    // Requirements are input to spec, not a contract gate.
    assertEquals(StructuredRequirementsSource.diagnostics(workspace), Nil)
  }

  test("contract validate refuses a malformed requirements file, and says only that") {
    // Unreadable requirements cannot be fed to the spec phase.
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-requirements-gate"))
    val studio = workspace.resolve(".studio")
    Files.createDirectories(studio): Unit
    Files.copy(
      Path.of("framework/contract/app-contract.schema.json"),
      studio.resolve("app-contract.schema.json"),
      StandardCopyOption.REPLACE_EXISTING
    ): Unit
    Files.copy(
      Path.of("framework/contract/structured-requirements.schema.json"),
      studio.resolve("structured-requirements.schema.json"),
      StandardCopyOption.REPLACE_EXISTING
    ): Unit
    val contract = ContractFixtures.initializedWithIdentity(IdentityMode.Mixed)
    Files.writeString(
      studio.resolve("use-cases.json"),
      contract.asJson.deepDropNullValues.spaces2
    ): Unit

    val requirementsPath = workspace.structuredRequirements
    Files.writeString(
      requirementsPath,
      """{"schemaVersion": 1, "requirements": [{"id": "nope"}]}"""
    ): Unit
    val refused = ContractValidateCommand.run(workspace)
    assertEquals(refused.status, ReportStatus.InvalidContract)
    assertEquals(refused.exitCode, 2)
    assert(
      refused.issues.exists(_.code == RequirementsCode.RequirementsSchemaError),
      refused.issues.map(_.code)
    )

    // Valid or absent requirements input is silent.
    val entry = Requirement(
      requirementId("R-1"),
      nonBlankText("Cliente pode cancelar pelo código até 3 horas antes do horário."),
      nonBlankText("o prazo do cliente para cancelar sozinho"),
      RequirementValue.MinTimeBefore(positiveTimeAmount(3), TimeUnit.Hours, isInclusive = true)
    )
    Files.writeString(
      requirementsPath,
      StructuredRequirements(requirements = List(entry)).asJson.deepDropNullValues.spaces2
    ): Unit
    assertEquals(ContractValidateCommand.run(workspace).status, ReportStatus.Clean)
    Files.delete(requirementsPath)
    assertEquals(ContractValidateCommand.run(workspace).status, ReportStatus.Clean)
  }

  test("the canonical contract schema keeps numeric domains exclusive and decisions concrete") {
    val schema = Path.of("framework/contract/app-contract.schema.json")
    def contract(fieldType: String, decisions: String = ""): String =
      s"""{"schemaVersion":13,"app":null,"description":null,"model":{"entities":[{"id":"item","title":"Item","ref":"Item","description":"An item.","recordKind":"current-state","durability":"durable","visibility":{"kind":"authenticated"},"fields":[{"name":"amount","label":"Amount","type":$fieldType}]}],"enums":[],"roles":[]},"domains":[],"temporalRules":[]$decisions}"""

    def violations(raw: String): List[JsonSchemaCheck.Violation] =
      JsonSchemaCheck.run(schema, raw) match
        case JsonSchemaCheck.Outcome.Checked(found) => found
        case other => fail(s"the schema itself failed to run: $other")

    assertEquals(violations(contract("""{"kind":"integer","min":1}""")), Nil)
    assertEquals(
      violations(contract("""{"kind":"duration","allowedValues":[15,30]}""")),
      Nil
    )
    assert(
      violations(contract("""{"kind":"integer","min":1,"allowedValues":[1,2]}""")).nonEmpty
    )
    assert(
      violations(
        contract("""{"kind":"duration","max":30,"allowedValues":[15,30]}""")
      ).nonEmpty
    )
    def withDecision(decision: String): List[JsonSchemaCheck.Violation] =
      violations(contract("""{"kind":"integer"}""", s""","decisions":[$decision]"""))

    assertEquals(
      withDecision(
        """{"kind":"deviation","id":"long-code","satisfies":["R-1"],"chosen":{"kind":"exact-count","amount":10,"unit":"characters"},"reason":"A reason."}"""
      ),
      Nil
    )
    assertEquals(
      withDecision(
        """{"kind":"resolution","id":"cancel-window-inclusive","question":"A question?","answer":"An answer."}"""
      ),
      Nil
    )
    assert(
      withDecision(
        """{"kind":"deviation","id":"long-code","satisfies":["R-1"],"chosen":{"kind":"qualitative","topic":"presentation"},"reason":"A reason."}"""
      ).nonEmpty
    )
    assert(
      withDecision(
        """{"kind":"deviation","id":"long-code","satisfies":[],"chosen":{"kind":"dropped"},"reason":"A reason."}"""
      ).nonEmpty
    )
    assert(
      withDecision(
        """{"id":"long-code","satisfies":["R-1"],"chosen":{"kind":"dropped"},"reason":"A reason."}"""
      ).nonEmpty
    )
    assert(
      withDecision(
        """{"kind":"resolution","id":"cancel-window-inclusive","question":"","answer":"An answer."}"""
      ).nonEmpty
    )
  }

  test("what the decision model writes is what the canonical contract schema accepts") {
    val schema = Path.of("framework/contract/app-contract.schema.json")
    val decisions = List(
      ContractDecision.Deviation(
        "long-invite-code",
        NonEmptyList.of(requirementId("R-1")),
        delivers(RequirementValue.ExactCount(nonNegativeCount(10), QuantityUnit.Characters)),
        nonBlankText("A six-character Base32 code is 30 bits; the framework's floor is 40.")
      ),
      ContractDecision.Deviation(
        "no-waiting-list",
        NonEmptyList.of(requirementId("R-2")),
        DecisionOutcome.Dropped,
        nonBlankText("The app has no waiting list.")
      ),
      ContractDecision.Resolution(
        "cancel-window-inclusive",
        Nil,
        nonBlankText("Is cancelling allowed at exactly 3 hours before the start?"),
        nonBlankText("Yes: the deadline instant is inside the window.")
      )
    )
    val document =
      ContractDocument.Empty.copy(decisions = decisions).asJson.mapObject(_.remove("identity"))
    JsonSchemaCheck.run(schema, document.noSpaces) match
      case JsonSchemaCheck.Outcome.Checked(violations) =>
        assertEquals(violations.map(_.instanceLocation), Nil, violations)
      case other => fail(s"the schema itself failed to run: $other")
  }

  test("the canonical schema rejects an entry with no quote, and an unknown value kind") {
    val schema = Path.of("framework/contract/structured-requirements.schema.json")
    def violations(raw: String): List[JsonSchemaCheck.Violation] =
      JsonSchemaCheck.run(schema, raw) match
        case JsonSchemaCheck.Outcome.Checked(found) => found
        case other => fail(s"the schema itself failed to run: $other")

    assert(
      violations(
        """{"schemaVersion":1,"requirements":[{"id":"R-1","subject":"x","value":{"kind":"qualitative","topic":"invariant"}}]}"""
      ).nonEmpty
    )
    assert(
      violations(
        """{"schemaVersion":1,"requirements":[{"id":"R-1","quote":"q","subject":"x","value":{"kind":"reach","reach":"public"}}]}"""
      ).nonEmpty
    )
    assertEquals(
      violations(
        """{"schemaVersion":1,"requirements":[{"id":"R-1","quote":"q","subject":"x","value":{"kind":"min-time-before","amount":3,"unit":"hours","inclusive":true}}]}"""
      ),
      Nil
    )
  }

  test("what the Scala model writes is what the canonical schema accepts") {
    val schema = Path.of("framework/contract/structured-requirements.schema.json")
    val everyKind = List(
      RequirementValue.AllowedValues(allowedValues(15, 30), QuantityUnit.Minutes),
      RequirementValue.AllowedLabels(allowedLabels("a", "b")),
      RequirementValue.NumericBound(BoundDirection.Maximum, 300, QuantityUnit.Characters, true),
      RequirementValue.ExactCount(nonNegativeCount(6), QuantityUnit.Characters),
      RequirementValue.MinTimeBefore(positiveTimeAmount(3), TimeUnit.Hours, true),
      RequirementValue.MinTimeAfter(positiveTimeAmount(1), TimeUnit.Days, false),
      RequirementValue.TextFormat(TextFormatKind.Phone),
      RequirementValue.Audience(AudienceKind.SignedIn),
      RequirementValue.Qualitative(QualitativeTopic.MessageContent)
    )
    val document = StructuredRequirements(requirements =
      everyKind.zipWithIndex.map((value, index) =>
        Requirement(
          requirementId(s"R-${index + 1}"),
          nonBlankText("quoted"),
          nonBlankText("subject"),
          value
        )
      )
    )
    JsonSchemaCheck.run(schema, document.asJson.deepDropNullValues.noSpaces) match
      case JsonSchemaCheck.Outcome.Checked(violations) =>
        assertEquals(violations.map(_.instanceLocation), Nil, violations)
      case other => fail(s"the schema itself failed to run: $other")
  }
