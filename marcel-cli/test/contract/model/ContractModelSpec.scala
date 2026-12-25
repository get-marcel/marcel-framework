package marcel.cli.contract.model

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.{CursorOp, Decoder, Encoder, Json, JsonObject}
import io.circe.parser.{decode, parse}
import io.circe.syntax.*
import marcel.forms.IntervalEndpoint
import marcel.values.IntervalEnd
import marcel.appaccess.{EntryMode, ManagementReach}
import marcel.cli.contract.*
import marcel.cli.naming.*
import munit.{FunSuite, Location}

import java.nio.file.{Files, Path}

final class ContractModelSpec extends FunSuite:
  private def wireNames[Value: Encoder](values: Iterable[Value]): List[String] =
    values.toList.map(_.asJson.asString.getOrElse(fail("expected a JSON string")))

  private def roundTrips[Value: Encoder: Decoder](raw: String): Unit =
    val json = parse(raw).fold(throw _, identity)
    assertEquals(json.as[Value].map(_.asJson), Right(json))

  test("a previous generated contract reads transitions without action titles") {
    val raw =
      Files.readString(Path.of("marcel-cli/test/fixtures/agendamento.use-cases.json"))
    val document = decode[ContractDocument](raw).fold(failure => fail(failure.getMessage), identity)
    val booking = document.model.entities.find(_.id == "booking").getOrElse(fail("booking missing"))
    assertEquals(
      booking.lifecycle.toList
        .flatMap(_.transitions)
        .map(transition => transition.id -> transition.title),
      List("cancel" -> None, "complete" -> None, "mark-no-show" -> None)
    )
  }

  test("a transition action title round trips and refuses blank source prose") {
    val transition = Transition(
      "close",
      NonEmptyList.of("open"),
      "closed",
      "CloseCommand",
      title = Some(NonBlankText.unsafe("Close the ticket"))
    )
    assertEquals(transition.asJson.as[Transition], Right(transition))
    assertEquals(transition.asJson.hcursor.get[String]("title"), Right("Close the ticket"))
    assertEquals(
      transition.copy(title = None).asJson.as[Transition],
      Right(transition.copy(title = None))
    )
    assert(transition.asJson.mapObject(_.add("title", " \u200b ".asJson)).as[Transition].isLeft)
  }

  test("a currency is three uppercase letters, parsed once") {
    assertEquals(CurrencyCode.parse("BRL").map(_.value), Right("BRL"))
    assert(CurrencyCode.parse("brl").isLeft)
    assert(CurrencyCode.parse("BR").isLeft)
    assert(CurrencyCode.parse("BRLX").isLeft)
    assert(CurrencyCode.parse("B1L").isLeft)
  }

  test("a temporal span is 1 up to the most a FiniteDuration holds of its unit") {
    TemporalUnit.values.foreach { unit =>
      val maximum = TemporalUnit.maxFiniteAmount(unit)
      assertEquals(
        TemporalSpan.of(1, unit).map(span => (span.amount, span.unit)),
        Right((1L, unit))
      )
      assertEquals(TemporalSpan.of(maximum, unit).map(_.amount), Right(maximum), clues(unit))
      assertEquals(
        TemporalSpan.of(maximum + 1, unit),
        Left(TemporalSpanError.ExceedsFiniteDuration(maximum + 1, unit)),
        clues(unit)
      )
      assertEquals(TemporalSpan.of(0, unit), Left(TemporalSpanError.NotPositive(0)))
      assertEquals(TemporalSpan.of(-1, unit), Left(TemporalSpanError.NotPositive(-1)))
    }
    assert(compileErrors("val span: TemporalSpan = (0L, TemporalUnit.Days)").nonEmpty)
  }

  test("a temporal offset's decode failure names why its amount is no span") {
    def failure(amount: Long): Option[String] =
      decode[TemporalOffset](s"""{"kind":"after","amount":$amount,"unit":"days"}""").left.toOption
        .map(_.getMessage)
    assert(failure(0).exists(_.contains("amount 0 is not positive")), failure(0))
    val beyond = TemporalUnit.maxFiniteAmount(TemporalUnit.Days) + 1
    assert(failure(beyond).exists(_.contains(s"$beyond days exceeds")), failure(beyond))
  }

  test("a temporal offset keeps its kind, amount and unit JSON for every direction") {
    roundTrips[TemporalOffset]("""{"kind":"at"}""")
    TemporalDirection.values.foreach { direction =>
      val raw = s"""{"kind":"${direction.wireName}","amount":30,"unit":"minutes"}"""
      assertEquals(
        decode[TemporalOffset](raw),
        Right(TemporalOffset.Shifted(direction, ContractFixtures.span(30, TemporalUnit.Minutes)))
      )
      roundTrips[TemporalOffset](raw)
    }
    assertEquals(TemporalDirection.values.map(_.wireName).toList, List("before", "after"))
    assertEquals(
      Json
        .obj("kind" -> "during".asJson, "amount" -> 1.asJson, "unit" -> "days".asJson)
        .as[TemporalOffset]
        .left
        .map(_.message),
      Left("expected one of at, before, after, got 'during'")
    )
  }

  test("a temporal offset's kind is at or its shifted direction") {
    val span = ContractFixtures.span(30, TemporalUnit.Minutes)
    assertEquals(TemporalOffset.At.kind, TemporalOffset.Kind.At)
    assertEquals(
      TemporalOffset.Shifted(TemporalDirection.Before, span).kind,
      TemporalOffset.Kind.Shifted(TemporalDirection.Before)
    )
    assertEquals(TemporalOffset.Kind.values.map(_.wireName), List("at", "before", "after"))
  }

  test("a temporal direction signs milliseconds and flips to its opposite") {
    assertEquals(TemporalDirection.Before.signed(5L), -5L)
    assertEquals(TemporalDirection.After.signed(5L), 5L)
    assertEquals(TemporalDirection.Before.opposite, TemporalDirection.After)
    assertEquals(TemporalDirection.After.opposite, TemporalDirection.Before)
  }

  test("a temporal direction reads as before or after in prose") {
    assertEquals(TemporalDirection.Before.prose, "before")
    assertEquals(TemporalDirection.After.prose, "after")
  }

  test("a shifted offset's milliseconds take their sign and leave room to add a step") {
    val span = ContractFixtures.span(2, TemporalUnit.Hours)
    assertEquals(TemporalOffset.millis(TemporalOffset.At), 0L)
    assertEquals(
      TemporalOffset.millis(TemporalOffset.Shifted(TemporalDirection.Before, span)),
      -7_200_000L
    )
    assertEquals(
      TemporalOffset.millis(TemporalOffset.Shifted(TemporalDirection.After, span)),
      7_200_000L
    )
    TemporalUnit.values.foreach { unit =>
      val largest = ContractFixtures.span(TemporalUnit.maxFiniteAmount(unit), unit)
      val latest = TemporalOffset.millis(TemporalOffset.Shifted(TemporalDirection.After, largest))
      val earliest =
        TemporalOffset.millis(TemporalOffset.Shifted(TemporalDirection.Before, largest))
      assertEquals(earliest, -latest, clues(unit))
      assert(latest <= Long.MaxValue / 2, clues(unit, latest))
    }
  }

  test("adding temporal offsets answers the sum or an overflow") {
    assertEquals(TemporalOffset.add(7_200_000L, -1_800_000L), Right(5_400_000L))
    assertEquals(TemporalOffset.add(Long.MaxValue, -1L), Right(Long.MaxValue - 1))
    assertEquals(TemporalOffset.add(Long.MaxValue, 1L), Left(TemporalOffsetError.Overflow))
    assertEquals(TemporalOffset.add(Long.MinValue, -1L), Left(TemporalOffsetError.Overflow))
  }

  test("a temporal span's milliseconds fit a Long at its largest amount") {
    assertEquals(TemporalSpan.of(2, TemporalUnit.Hours).map(_.millis), Right(7_200_000L))
    TemporalUnit.values.foreach { unit =>
      val maximum = TemporalUnit.maxFiniteAmount(unit)
      assertEquals(
        TemporalSpan.of(maximum, unit).map(_.millis),
        Right(maximum * TemporalUnit.millis(unit)),
        clues(unit)
      )
    }
  }

  test("value shapes decode their fixed sets as values and keep their JSON shape") {
    val text = """{"kind":"text","format":"email","multiline":false}"""
    assertEquals(
      decode[ValueShape](text),
      Right(ValueShape.Text(format = TextFormatKind.Email))
    )
    roundTrips[ValueShape](text)
    roundTrips[ValueShape]("""{"kind":"money","currency":"BRL","minCents":0}""")
    roundTrips[ValueShape]("""{"kind":"duration","unit":"minutes","min":15}""")
    assertEquals(
      decode[ValueShape]("""{"kind":"text"}"""),
      Right(ValueShape.Text(format = TextFormatKind.Plain))
    )
    assertEquals(
      decode[ValueShape]("""{"kind":"duration"}"""),
      Right(ValueShape.Duration(TimeUnit.Minutes))
    )
    assert(decode[ValueShape]("""{"kind":"money","currency":"brl"}""").isLeft)
    assertEquals(
      decode[ValueShape]("""{"kind":"duration","unit":"hours","max":8}"""),
      Right(ValueShape.Duration(TimeUnit.Hours, NumericDomain.Range(None, Some(8))))
    )
    roundTrips[ValueShape]("""{"kind":"duration","unit":"days","allowedValues":[1,7]}""")
    assert(decode[ValueShape]("""{"kind":"duration","unit":"weeks"}""").isLeft)
    roundTrips[ValueShape]("""{"kind":"date-interval","end":"inclusive"}""")
    roundTrips[ValueShape]("""{"kind":"month-interval","end":"exclusive"}""")
    assert(decode[ValueShape]("""{"kind":"date-interval"}""").isLeft)
    assert(decode[ValueShape]("""{"kind":"text","format":"markdown"}""").isLeft)
  }

  test("scoped access decodes its mode as a value, defaulting to all") {
    assertEquals(
      decode[Access]("""{"kind":"scoped","roles":["staff"]}"""),
      Right(Access.Scoped(NonEmptyList.of("staff"), ScopeMode.All))
    )
    roundTrips[Access]("""{"kind":"scoped","roles":["staff"],"mode":"any"}""")
    assert(decode[Access]("""{"kind":"scoped","roles":["staff"],"mode":"some"}""").isLeft)
  }

  test("public, authenticated and scoped access are literal; owner and custom are not") {
    val literalAccesses =
      List(Access.Public, Access.Authenticated, Access.Scoped(NonEmptyList.of("staff")))
    assert(literalAccesses.forall(_.isLiteral))
    assert(!Access.Owner("bookingId", "booking").isLiteral)
    assert(!Access.Custom("staff only").isLiteral)
  }

  test("an identity reference captures nothing and a capture at least one field") {
    roundTrips[ReferenceSemantics](
      """{"kind":"identity","onDelete":"cascade","capturedFields":[]}"""
    )
    roundTrips[ReferenceSemantics](
      """{"kind":"capture","onDelete":"restrict",""" +
        """"capturedFields":[{"source":"name","target":"serviceName"}]}"""
    )
    def failure(raw: String): Either[String, ReferenceSemantics] =
      decode[ReferenceSemantics](raw).left.map(_.getMessage)
    assert(
      failure(
        """{"kind":"identity","onDelete":"restrict",""" +
          """"capturedFields":[{"source":"name","target":"serviceName"}]}"""
      ).left.exists(_.contains("an identity reference captures no fields"))
    )
    assert(
      failure("""{"kind":"capture","onDelete":"restrict","capturedFields":[]}""").left
        .exists(_.contains("a capture reference captures at least one field"))
    )
  }

  test("an argument with a patch type reads as a required patch argument, else as a field") {
    val patch = """{"kind":"patch","entity":"task","shape":"TaskDetails","fields":["title"]}"""
    def argument(extra: String): Either[String, Argument] =
      decode[Argument](s"""{"name":"task","label":"Task","type":$patch$extra}""").left
        .map(_.getMessage)
    val edit =
      PatchArgument("task", "Task", PatchOf("task", "TaskDetails", NonEmptyList.of("title")))
    assertEquals(
      List("", ""","required":true,"default":null,"referenceSemantics":null""").map(argument),
      List(Right(edit), Right(edit))
    )
    assertEquals(
      List(""","required":false""", ""","default":{}""").map(argument(_).left.toOption),
      List(
        Some("DecodingFailure at : patch argument 'task' is always required"),
        Some("DecodingFailure at : patch argument 'task' has no default")
      )
    )
    assertEquals(
      decode[Argument]("""{"name":"done","label":"Done","type":{"kind":"boolean"}}"""),
      Right(Field("done", "Done", ValueShape.Bool))
    )
    assert(decode[ValueShape](patch).isLeft)
    assertEquals(
      (edit: Argument).asJson,
      Json.obj(
        "name" -> "task".asJson,
        "label" -> "Task".asJson,
        "type" -> parse(patch).fold(throw _, identity),
        "required" -> true.asJson,
        "description" -> Json.Null,
        "default" -> Json.Null,
        "referenceSemantics" -> Json.Null,
        "satisfies" -> Json.arr()
      )
    )
  }

  test("an anchor spells its endpoint only when it names one") {
    val instant = TemporalAnchor("startsAt")
    val periodEnd = TemporalAnchor("period", Some(IntervalEndpoint.End))
    assertEquals(instant.asJson, Json.obj("field" -> "startsAt".asJson))
    assertEquals(periodEnd.asJson.as[TemporalAnchor], Right(periodEnd))
    assertEquals(periodEnd.asJson.hcursor.get[String]("endpoint"), Right("end"))
    assertEquals(List(instant, periodEnd).map(_.toString), List("startsAt", "period.end"))
  }

  private def assertKindsOnTheWire[Value: Encoder: Decoder, Kind <: KebabWireName](
      variants: List[Value],
      kindOf: Value => Kind,
      kinds: Array[Kind]
  )(using Location): Unit =
    assertEquals(variants.map(kindOf).toSet, kinds.toSet)
    variants.foreach { variant =>
      val json = variant.asJson
      assertEquals(json.hcursor.get[String]("kind"), Right(kindOf(variant).wireName))
      assertEquals(json.as[Value], Right(variant))
    }
    val unknownKind = Json.obj("kind" -> "teleport".asJson).as[Value].left.map(_.message)
    assert(unknownKind.left.exists(_.contains("got 'teleport'")), unknownKind)

  test("each union variant spells its own kind on the wire and decodes back to itself") {
    val brl = CurrencyCode.parse("BRL").fold(fail(_), identity)
    assertKindsOnTheWire[Access, Access.Kind](
      List(
        Access.Public,
        Access.Authenticated,
        Access.Scoped(NonEmptyList.of("staff")),
        Access.Owner("bookingId", "booking"),
        Access.Custom("staff only")
      ),
      _.kind,
      Access.Kind.values
    )
    assertKindsOnTheWire[ValueShape, ValueShape.Kind](
      List(
        ValueShape.Text(),
        ValueShape.Integer(),
        ValueShape.Decimal(),
        ValueShape.Money(brl),
        ValueShape.Duration(TimeUnit.Minutes),
        ValueShape.Bool,
        ValueShape.Date,
        ValueShape.Month,
        ValueShape.Week,
        ValueShape.TimeOfDay,
        ValueShape.DateTime,
        ValueShape.DateTimeInterval,
        ValueShape.DateInterval(IntervalEnd.Inclusive),
        ValueShape.MonthInterval(IntervalEnd.Exclusive),
        ValueShape.TimeOfDayInterval,
        ValueShape.File,
        ValueShape.FileContent,
        ValueShape.Reference("booking"),
        ValueShape.EnumRef("status"),
        ValueShape.ListOf(ValueShape.Bool),
        ValueShape.ObjectOf(Nil),
        ValueShape.JsonValue()
      ),
      _.kind,
      ValueShape.Kind.values
    )
    assertKindsOnTheWire[Effect, Effect.Kind](
      List(
        Effect.Create("booking"),
        Effect.Update("booking"),
        Effect.Delete("booking"),
        Effect.Transition("booking", "confirm"),
        Effect.EmitEvent("BookingConfirmed"),
        Effect.RequestEffect("SendReceipt")
      ),
      _.kind,
      Effect.Kind.values
    )
    assertKindsOnTheWire[Enforcement, Enforcement.Kind](
      List(
        Enforcement.Validation("LATE"),
        Enforcement.Invariant("FULL", List("booking")),
        Enforcement.WriteConstraint(
          "LOCKED",
          "booking",
          NonEmptySet.of(ContractMutationVerb.Update),
          Nil
        ),
        Enforcement.Workflow("confirm", "UNPAID"),
        Enforcement.AccessRule("staff only", "FORBIDDEN"),
        Enforcement.MinTimeBefore(
          "TOO_LATE",
          "booking",
          TemporalAnchor("startsAt"),
          TimeAmount(2, TimeUnit.Hours)
        ),
        Enforcement.Advisory
      ),
      _.kind,
      Enforcement.Kind.values
    )
    assertKindsOnTheWire[ReferenceSemantics, ReferenceSemantics.Kind](
      List(
        ReferenceSemantics.Identity(),
        ReferenceSemantics.Capture(NonEmptyList.of(CapturedField("name", "serviceName")))
      ),
      _.kind,
      ReferenceSemantics.Kind.values
    )
    assertKindsOnTheWire[TemporalAction, TemporalAction.Kind](
      List(
        TemporalAction.Emit(NonEmptyList.of(emission)),
        TemporalAction.Escalate(NonEmptyList.of(step))
      ),
      _.kind,
      TemporalAction.Kind.values
    )
    assertKindsOnTheWire[Visibility, Visibility.Kind](
      List(
        Visibility.Public,
        Visibility.Authenticated,
        Visibility.Owner,
        Visibility.Hidden,
        Visibility.Custom("staff only")
      ),
      _.kind,
      Visibility.Kind.values
    )
    assertKindsOnTheWire[ContractDecision, ContractDecision.Kind](
      List(
        ContractDecision.Deviation(
          "fewer-sizes",
          NonEmptyList.of(RequirementId.unsafe("R-1")),
          DecisionOutcome.Dropped,
          NonBlankText.unsafe("Two sizes cover every order.")
        ),
        ContractDecision.Resolution(
          "sizes",
          Nil,
          NonBlankText.unsafe("Which sizes?"),
          NonBlankText.unsafe("Small and large.")
        )
      ),
      _.kind,
      ContractDecision.Kind.values
    )
    assertKindsOnTheWire[RequirementValue, RequirementValue.Kind](
      List(
        RequirementValue.AllowedValues(allowedValues, QuantityUnit.Minutes),
        RequirementValue.AllowedLabels(allowedLabels),
        RequirementValue.NumericBound(BoundDirection.Maximum, 4, QuantityUnit.Hours, true),
        RequirementValue.ExactCount(NonNegativeCount.unsafe(6), QuantityUnit.Characters),
        RequirementValue.MinTimeBefore(PositiveTimeAmount.unsafe(2), TimeUnit.Hours, true),
        RequirementValue.MinTimeAfter(PositiveTimeAmount.unsafe(1), TimeUnit.Days, false),
        RequirementValue.TextFormat(TextFormatKind.Email),
        RequirementValue.Audience(AudienceKind.Public),
        RequirementValue.Qualitative(QualitativeTopic.Selection)
      ),
      _.kind,
      RequirementValue.Kind.values
    )
  }

  private def assertRoundTripsAndRejectsEmpty[Value: Encoder: Decoder](value: Value, field: String)(
      using Location
  ): Unit =
    val json = value.asJson
    assertEquals(json.as[Value], Right(value))
    val emptied = json.mapObject(_.add(field, Json.arr()))
    assert(emptied.as[Value].isLeft, clues(field, emptied))

  private val emission = TemporalEmission("Reminded")
  private val step =
    ContractTemporalStep("first", "First", None, TemporalOffset.At, NonEmptyList.of(emission))
  private val rule = Rule(
    "gates",
    "Gates",
    None,
    Nil,
    RuleSeverity.Blocking,
    NonEmptyList.of(Enforcement.Validation("LATE"), Enforcement.Advisory)
  )

  private val allowedValues = AllowedValueSet.unsafe(15, 30)
  private val allowedLabels = AllowedLabelSet.unsafe("small", "large")

  /** Each position (`*` is any step) the schemas hold non-empty, and its case. */
  private val nonEmptyListCases: List[(String, () => Unit)] = List(
    "contract/$defs/enum/properties/values" -> (() =>
      assertRoundTripsAndRejectsEmpty(
        ContractEnum(
          "status",
          "Status",
          "Status",
          "A status.",
          NonEmptyList.of(EnumValue("open", "Open", "Open", "Open."))
        ),
        "values"
      )
    ),
    "contract/$defs/unique/properties/fields" -> (() =>
      assertRoundTripsAndRejectsEmpty(UniqueConstraint(NonEmptyList.of("email")), "fields")
    ),
    "contract/$defs/lifecycle/properties/deletableFrom/oneOf/1" -> (() =>
      assertRoundTripsAndRejectsEmpty(
        Lifecycle("status", "status", "open", Nil, Some(NonEmptyList.of("open"))),
        "deletableFrom"
      )
    ),
    "contract/$defs/transition/properties/from" -> (() =>
      assertRoundTripsAndRejectsEmpty(
        Transition("close", NonEmptyList.of("open"), "closed", "CloseCommand"),
        "from"
      )
    ),
    "contract/$defs/access/oneOf/scoped/properties/roles" -> (() =>
      assertRoundTripsAndRejectsEmpty[Access](
        Access.Scoped(NonEmptyList.of("staff", "admin")),
        "roles"
      )
    ),
    "contract/$defs/enforcement/oneOf/write-constraint/properties/verbs" -> (() =>
      assertRoundTripsAndRejectsEmpty[Enforcement](
        Enforcement.WriteConstraint(
          "FROZEN",
          "booking",
          NonEmptySet.of(ContractMutationVerb.Update, ContractMutationVerb.Create),
          Nil
        ),
        "verbs"
      )
    ),
    "contract/$defs/rule/properties/enforcement/oneOf/1" -> (() =>
      assertRoundTripsAndRejectsEmpty(rule, "enforcement")
    ),
    "contract/$defs/temporalStep/properties/emits" -> (() =>
      assertRoundTripsAndRejectsEmpty(step, "emits")
    ),
    "contract/$defs/temporalAction/oneOf/emit/properties/emits" -> (() =>
      assertRoundTripsAndRejectsEmpty[TemporalAction](
        TemporalAction.Emit(NonEmptyList.of(emission)),
        "emits"
      )
    ),
    "contract/$defs/temporalAction/oneOf/escalate/properties/steps" -> (() =>
      assertRoundTripsAndRejectsEmpty[TemporalAction](
        TemporalAction.Escalate(NonEmptyList.of(step)),
        "steps"
      )
    ),
    "contract/$defs/temporalRule/properties/appliesTo" -> (() =>
      assertRoundTripsAndRejectsEmpty(
        ContractTemporalRule(
          "remind",
          "Remind",
          "Reminds.",
          NonEmptyList.of("book"),
          "booking",
          "remind",
          TemporalAnchor("startsAt"),
          AlreadyPast.Skip,
          action = TemporalAction.Emit(NonEmptyList.of(emission))
        ),
        "appliesTo"
      )
    ),
    "contract/$defs/valueShape/oneOf/*/oneOf/integer/properties/allowedValues" -> (() =>
      assertRoundTripsAndRejectsEmpty[ValueShape](
        ValueShape.Integer(NumericDomain.Allowed(allowedValues)),
        "allowedValues"
      )
    ),
    "contract/$defs/valueShape/oneOf/*/oneOf/duration/properties/allowedValues" -> (() =>
      assertRoundTripsAndRejectsEmpty[ValueShape](
        ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Allowed(allowedValues)),
        "allowedValues"
      )
    ),
    "contract/$defs/patch/properties/fields" -> (() =>
      assertRoundTripsAndRejectsEmpty[PatchOf](
        PatchOf("task", "TaskDetails", NonEmptyList.of("title")),
        "fields"
      )
    ),
    "contract/$defs/useCase/allOf/0/then/properties/effects" -> (() =>
      assertRoundTripsAndRejectsEmpty[UseCase](
        UseCase.Command("close", "Close", "CloseCommand", NonEmptyList.of(Effect.Create("note"))),
        "effects"
      )
    ),
    "contract/$defs/decisionDeviation/properties/satisfies/allOf/1" -> (() =>
      assertRoundTripsAndRejectsEmpty[ContractDecision](
        ContractDecision.Deviation(
          "fewer-sizes",
          NonEmptyList.of(RequirementId.unsafe("R-1")),
          DecisionOutcome.Delivers(
            DeliverableValue.unsafe(RequirementValue.AllowedLabels(allowedLabels))
          ),
          NonBlankText.unsafe("Two sizes cover every order.")
        ),
        "satisfies"
      )
    ),
    "contract/$defs/decisionOutcome/oneOf/allowed-values/properties/values" -> (() =>
      assertRoundTripsAndRejectsEmpty[DecisionOutcome](
        DecisionOutcome.Delivers(
          DeliverableValue.unsafe(
            RequirementValue.AllowedValues(allowedValues, QuantityUnit.Minutes)
          )
        ),
        "values"
      )
    ),
    "contract/$defs/decisionOutcome/oneOf/allowed-labels/properties/labels" -> (() =>
      assertRoundTripsAndRejectsEmpty[DecisionOutcome](
        DecisionOutcome.Delivers(
          DeliverableValue.unsafe(RequirementValue.AllowedLabels(allowedLabels))
        ),
        "labels"
      )
    ),
    "requirements/$defs/requirementValue/oneOf/allowed-values/properties/values" -> (() =>
      assertRoundTripsAndRejectsEmpty[RequirementValue](
        RequirementValue.AllowedValues(allowedValues, QuantityUnit.Minutes),
        "values"
      )
    ),
    "requirements/$defs/requirementValue/oneOf/allowed-labels/properties/labels" -> (() =>
      assertRoundTripsAndRejectsEmpty[RequirementValue](
        RequirementValue.AllowedLabels(allowedLabels),
        "labels"
      )
    ),
    "contract/$defs/referenceSemantics/oneOf/capture/properties/capturedFields" -> (() =>
      assertRoundTripsAndRejectsEmpty[ReferenceSemantics](
        ReferenceSemantics.Capture(NonEmptyList.of(CapturedField("name", "serviceName"))),
        "capturedFields"
      )
    )
  )

  test("every list the schemas hold non-empty round-trips and rejects an empty list") {
    nonEmptyListCases.foreach((_, assertRejectsEmpty) => assertRejectsEmpty())
  }

  test("a rule's enforcement reads as an object or an array and writes one bare") {
    val single = rule.copy(enforcement = NonEmptyList.one(Enforcement.Validation("LATE")))
    val bareEnforcement =
      Json.obj("kind" -> Json.fromString("validation"), "code" -> Json.fromString("LATE"))
    assertEquals(single.asJson.hcursor.downField("enforcement").focus, Some(bareEnforcement))
    assertEquals(single.asJson.as[Rule], Right(single))
    val oneElementArray = single.asJson.mapObject(_.add("enforcement", Json.arr(bareEnforcement)))
    assertEquals(oneElementArray.as[Rule], Right(single))
    assert(rule.asJson.hcursor.downField("enforcement").focus.exists(_.isArray))
    assertEquals(rule.asJson.as[Rule], Right(rule))
  }

  test("a lifecycle's deletable states are its deletableFrom states, none when absent") {
    val lifecycle = Lifecycle("status", "status", "open", Nil)
    assertEquals(lifecycle.deletableStates, Nil)
    assertEquals(
      lifecycle.copy(deletableFrom = Some(NonEmptyList.of("open", "closed"))).deletableStates,
      List("open", "closed")
    )
  }

  test("a rule's empty enforcement array fails as an empty list, not as one enforcement") {
    val emptied = rule.asJson.mapObject(_.add("enforcement", Json.arr()))
    val failure = emptied.as[Rule].left.getOrElse(fail("an empty enforcement must not decode"))
    assertEquals(failure.history, List(CursorOp.DownArray, CursorOp.DownField("enforcement")))
  }

  test("write-constraint verbs are a set ordered as the enum declares, each named once") {
    def writeConstraintVerbs(verbs: String) =
      decode[Enforcement](
        s"""{"kind":"write-constraint","code":"X","entity":"e","verbs":$verbs}"""
      ).map {
        case writeConstraint: Enforcement.WriteConstraint =>
          writeConstraint.verbs.toSortedSet.toList
        case other => fail(s"expected a write constraint, got $other")
      }
    assertEquals(
      writeConstraintVerbs("""["update","create"]"""),
      Right(List(ContractMutationVerb.Create, ContractMutationVerb.Update))
    )
    assert(
      writeConstraintVerbs("""["update","create","update"]""").left
        .exists(_.getMessage.contains("names each verb once"))
    )
  }

  private def schemaAt(path: String): Json =
    parse(Files.readString(Path.of(path))).fold(throw _, identity)

  private final case class SpelledPosition(label: String, spellings: Set[String])

  private final case class SchemaNode(label: String, node: JsonObject)

  private val SubschemaMaps = List("$defs", "properties")
  private val SubschemaLists = List("oneOf", "anyOf", "allOf")
  private val Subschemas = List("items", "then", "else", "additionalProperties")
  // `if` and `not` restate a value as a condition, so they are not walked.
  private val ConditionKeywords = List("if", "not")
  private val SpellingKeywords = List("enum", "const")
  private val LeafKeywords = List(
    "$id",
    "$schema",
    "$ref",
    "$comment",
    "title",
    "description",
    "type",
    "required",
    "pattern",
    "format",
    "minLength",
    "maxLength",
    "minimum",
    "maximum",
    "exclusiveMinimum",
    "exclusiveMaximum",
    "multipleOf",
    "minItems",
    "maxItems",
    "uniqueItems",
    "minProperties",
    "maxProperties",
    "default",
    "examples"
  )
  private val KnownKeywords =
    SubschemaMaps ++ SubschemaLists ++ Subschemas ++ ConditionKeywords ++ SpellingKeywords ++
      LeafKeywords

  private def schemaNodes(label: String, schema: Json): List[SchemaNode] =
    schema.asObject.toList.flatMap { node =>
      val children =
        SubschemaMaps.flatMap(keyword =>
          node(keyword)
            .flatMap(_.asObject)
            .toList
            .flatMap(
              _.toList.map((name, child) => s"$keyword/$name" -> child)
            )
        ) ++
          SubschemaLists.flatMap(keyword =>
            node(keyword)
              .flatMap(_.asArray)
              .toList
              .flatMap(
                _.zipWithIndex
                  .map((child, index) => s"$keyword/${branchLabel(child, index)}" -> child)
              )
          ) ++
          Subschemas.flatMap(keyword => node(keyword).map(keyword -> _))
      SchemaNode(label, node) ::
        children.flatMap((step, child) => schemaNodes(s"$label/$step", child))
    }

  // A non-string `const` (a version, a null) fixes a value; it spells no set.
  private def spelledPosition(schemaNode: SchemaNode): Option[SpelledPosition] =
    schemaNode
      .node("enum")
      .flatMap(_.asArray)
      .map(_.toList.flatMap(_.asString))
      .orElse(schemaNode.node("const").flatMap(_.asString).map(List(_)))
      .map(spellings => SpelledPosition(schemaNode.label, spellings.toSet))

  /** Keywords the walk does not know and `enum` members that are not text. */
  private def unhandledParts(schemaNode: SchemaNode): List[String] =
    val keywords = schemaNode.node.keys.filterNot(KnownKeywords.contains).toList
    val members = schemaNode.node("enum").flatMap(_.asArray).toList.flatten
    keywords.map(keyword => s"${schemaNode.label}: keyword $keyword") ++
      members.filterNot(_.isString).map(member => s"${schemaNode.label}: member ${member.noSpaces}")

  /** A union branch is labeled by its `kind` spelling, else by its index. */
  private def branchLabel(branch: Json, index: Int): String =
    val kind = branch.hcursor.downField("properties").downField("kind")
    kind
      .get[String]("const")
      .orElse(kind.get[List[String]]("enum").map(_.mkString("|")))
      .getOrElse(index.toString)

  private val walkedNodes =
    schemaNodes("contract", schemaAt("framework/contract/app-contract.schema.json")) ++
      schemaNodes(
        "requirements",
        schemaAt("framework/contract/structured-requirements.schema.json")
      )

  private val schemaPositions = walkedNodes.flatMap(spelledPosition)

  private def labelMatches(pattern: String, label: String): Boolean =
    val patternSteps = pattern.split('/').toList
    val labelSteps = label.split('/').toList
    patternSteps.sizeIs == labelSteps.size &&
    patternSteps
      .zip(labelSteps)
      .forall((patternStep, labelStep) => patternStep == "*" || patternStep == labelStep)

  private def isAt(pattern: String)(position: SpelledPosition): Boolean =
    labelMatches(pattern, position.label)

  private val nonEmptyListPositions: List[String] =
    walkedNodes
      .filter(_.node("minItems").flatMap(_.asNumber).flatMap(_.toInt).exists(_ >= 1))
      .map(_.label)

  test("every list the schemas hold non-empty has a case") {
    val listedPatterns = nonEmptyListCases.map(_._1)
    listedPatterns.foreach(pattern =>
      assert(nonEmptyListPositions.exists(labelMatches(pattern, _)), s"no list at $pattern")
    )
    assertEquals(
      nonEmptyListPositions.filterNot(label => listedPatterns.exists(labelMatches(_, label))),
      Nil
    )
  }

  private def spellingsOf[Value: Encoder](values: Iterable[Value]): Set[String] =
    wireNames(values).toSet

  /** Each closed set and the positions (`*` is any step) that spell it. */
  private val closedSets: List[(Set[String], List[String])] = List(
    spellingsOf(IdentityMode.values) -> List("contract/properties/identity"),
    spellingsOf(RecordKind.values) -> List("contract/$defs/entity/properties/recordKind"),
    spellingsOf(Durability.values) -> List("contract/$defs/entity/properties/durability"),
    spellingsOf(Boundedness.values) -> List("contract/$defs/entity/properties/boundedness"),
    spellingsOf(ContractOnDelete.values) ->
      List("contract/$defs/referenceSemantics/oneOf/*/properties/onDelete"),
    spellingsOf(TextFormatKind.values) -> List(
      "contract/$defs/valueShape/oneOf/text/properties/format",
      "contract/$defs/decisionOutcome/oneOf/text-format/properties/format",
      "requirements/$defs/requirementValue/oneOf/text-format/properties/format"
    ),
    spellingsOf(IntervalEnd.values) ->
      List("contract/$defs/valueShape/oneOf/*/properties/end"),
    spellingsOf(ScopeMode.values) -> List("contract/$defs/access/oneOf/scoped/properties/mode"),
    spellingsOf(ScheduleMechanism.values) -> List("contract/$defs/useCase/properties/schedule"),
    spellingsOf(TemporalConditionOperator.values) ->
      List("contract/$defs/temporalCondition/properties/operator"),
    spellingsOf(AlreadyPast.values) ->
      List("contract/$defs/temporalRule/properties/whenAlreadyPast"),
    IntervalEndpoint.values.map(TemporalAnchor.endpointName).toSet ->
      List("contract/$defs/temporalAnchor/properties/endpoint"),
    spellingsOf(RuleSeverity.values) -> List("contract/$defs/rule/properties/severity"),
    spellingsOf(ContractMutationVerb.values) ->
      List("contract/$defs/enforcement/oneOf/write-constraint/properties/verbs/items"),
    spellingsOf(DiagramType.values) -> List("contract/$defs/diagram/properties/type"),
    spellingsOf(UseCase.Type.values) -> List("contract/$defs/useCase/properties/type"),
    spellingsOf(TimeUnit.values) -> List(
      "contract/$defs/valueShape/oneOf/*/oneOf/duration/properties/unit",
      "contract/$defs/timeAmount/properties/unit",
      "contract/$defs/decisionOutcome/oneOf/min-time-before/properties/unit",
      "contract/$defs/decisionOutcome/oneOf/min-time-after/properties/unit",
      "requirements/$defs/timeUnit"
    ),
    spellingsOf(QuantityUnit.values) -> List(
      "contract/$defs/decisionOutcome/oneOf/allowed-values/properties/unit",
      "contract/$defs/decisionOutcome/oneOf/numeric-bound/properties/unit",
      "contract/$defs/decisionOutcome/oneOf/exact-count/properties/unit",
      "requirements/$defs/quantityUnit"
    ),
    spellingsOf(BoundDirection.values) -> List(
      "contract/$defs/decisionOutcome/oneOf/numeric-bound/properties/direction",
      "requirements/$defs/requirementValue/oneOf/numeric-bound/properties/direction"
    ),
    spellingsOf(AudienceKind.values) -> List(
      "contract/$defs/decisionOutcome/oneOf/audience/properties/audience",
      "requirements/$defs/requirementValue/oneOf/audience/properties/audience"
    ),
    spellingsOf(QualitativeTopic.values) ->
      List("requirements/$defs/requirementValue/oneOf/qualitative/properties/topic"),
    ManagementReach.values.map(AccessPolicyDeclaration.wireName).toSet ->
      List("contract/$defs/peopleAuthority/properties/management")
  )

  /** Sets whose union branches each spell one of their values. */
  private val closedSetsAcrossBranches: List[(Set[String], List[String])] = List(
    spellingsOf(ReferenceSemantics.Kind.values) ->
      List("contract/$defs/referenceSemantics/oneOf/*/properties/kind"),
    spellingsOf(TemporalUnit.values) ->
      List("contract/$defs/temporalOffset/oneOf/*/properties/unit"),
    spellingsOf(Access.Kind.values) -> List("contract/$defs/access/oneOf/*/properties/kind"),
    spellingsOf(Effect.Kind.values) -> List("contract/$defs/effect/oneOf/*/properties/kind"),
    spellingsOf(Enforcement.Kind.values) ->
      List("contract/$defs/enforcement/oneOf/*/properties/kind"),
    spellingsOf(TemporalAction.Kind.values) ->
      List("contract/$defs/temporalAction/oneOf/*/properties/kind"),
    spellingsOf(ValueShape.Kind.values) -> List(
      "contract/$defs/valueShape/oneOf/*/properties/kind",
      "contract/$defs/valueShape/oneOf/*/oneOf/*/properties/kind"
    ),
    Set(PatchOf.Kind) -> List("contract/$defs/patch/properties/kind"),
    spellingsOf(Visibility.Kind.values) ->
      List("contract/$defs/visibility/oneOf/*/properties/kind"),
    spellingsOf(ContractDecision.Kind.values) -> List(
      "contract/$defs/decisionDeviation/properties/kind",
      "contract/$defs/decisionResolution/properties/kind"
    ),
    spellingsOf(RequirementValue.Kind.values) ->
      List("requirements/$defs/requirementValue/oneOf/*/properties/kind"),
    spellingsOf(DecisionOutcome.Kind.values) ->
      List("contract/$defs/decisionOutcome/oneOf/*/properties/kind"),
    spellingsOf(TemporalOffset.Kind.values) ->
      List("contract/$defs/temporalOffset/oneOf/*/properties/kind"),
    EntryMode.values.map(AccessPolicyDeclaration.wireName).toSet ->
      List("contract/$defs/entryPolicy/oneOf/*/properties/kind")
  )

  test("each listed enum spells exactly the schema's set at each of its positions") {
    closedSets.foreach { (spellings, patterns) =>
      patterns.foreach { pattern =>
        val positions = schemaPositions.filter(isAt(pattern))
        assert(positions.nonEmpty, s"no closed set at $pattern")
        positions.foreach(position => assertEquals(position.spellings, spellings, position.label))
      }
    }
    closedSetsAcrossBranches.foreach { (spellings, patterns) =>
      assertEquals(
        schemaPositions
          .filter(position => patterns.exists(isAt(_)(position)))
          .flatMap(_.spellings)
          .toSet,
        spellings,
        patterns.mkString(", ")
      )
    }
  }

  test("the schema walk visits every keyword and spelling the schemas use") {
    assertEquals(walkedNodes.flatMap(unhandledParts), Nil)
  }

  test("every closed value set the schemas spell is listed") {
    val listedPatterns = closedSets.flatMap(_._2) ++ closedSetsAcrossBranches.flatMap(_._2)
    assertEquals(
      schemaPositions
        .filterNot(position => listedPatterns.exists(isAt(_)(position)))
        .map(_.label),
      Nil
    )
  }

  test("kebab-case value sets decode their multi-word spellings") {
    assertEquals(
      decode[ScheduleMechanism]("\"temporal-rule\""),
      Right(ScheduleMechanism.TemporalRule)
    )
    assertEquals(Json.fromString("fire-now").as[AlreadyPast], Right(AlreadyPast.FireNow))
  }

  private val ownedMatch = Entity(
    "match",
    "Match",
    "Match",
    "A game between two players.",
    fields = List(
      Field("creatorId", "Creator", ValueShape.Reference("user")),
      Field("opponentId", "Opponent", ValueShape.Reference("user")),
      Field("title", "Title", ValueShape.Text())
    ),
    ownership = Some(Ownership("creatorId")),
    visibility = Visibility.Authenticated
  )

  test("callerSuppliedFields drops the stamped owner field and nothing else") {
    assertEquals(ownedMatch.callerSuppliedFields.map(_.name), List("opponentId", "title"))
    assertEquals(
      ownedMatch.copy(ownership = None).callerSuppliedFields.map(_.name),
      List("creatorId", "opponentId", "title")
    )
    assertEquals(
      ownedMatch.copy(ownership = Some(Ownership("authorId"))).callerSuppliedFields,
      ownedMatch.fields
    )
  }

  test("writtenEntity names the entity a row effect writes and nothing for the others") {
    assertEquals(Effect.Create("note").writtenEntity, Some("note"))
    assertEquals(Effect.Update("note").writtenEntity, Some("note"))
    assertEquals(Effect.Delete("note").writtenEntity, Some("note"))
    assertEquals(Effect.Transition("note", "archive").writtenEntity, Some("note"))
    assertEquals(Effect.EmitEvent("NoteArchived").writtenEntity, None)
    assertEquals(Effect.RequestEffect("SendEmail").writtenEntity, None)
  }

  test("system entities are known by id and by Scala ref") {
    assert(SystemEntity.isSystemEntityId("user"))
    assert(!SystemEntity.isSystemEntityId("User"))
    assert(!SystemEntity.isSystemEntityId("match"))
    assert(SystemEntity.isSystemEntityRef("User"))
    assert(!SystemEntity.isSystemEntityRef("user"))
    assert(!SystemEntity.isSystemEntityRef("Match"))
  }

  test("a reference renders its app or system entity's Scala name, never its id") {
    val references = ContractFixtures
      .resolvedOnlyContract(
        ContractFixtures.initializedDocument
          .copy(model = ContractModel(entities = List(ownedMatch)))
      )
    assertEquals(SemanticTypes.expected(ValueShape.Reference("user"), references), "RefTo[User]")
    assertEquals(SemanticTypes.expected(ValueShape.Reference("match"), references), "RefTo[Match]")
    intercept[IllegalStateException](
      SemanticTypes.expected(ValueShape.Reference("ghost"), references)
    ): Unit
    intercept[IllegalStateException](
      SemanticTypes.expected(ValueShape.EnumRef("ghost"), references)
    ): Unit
  }

  test("each interval kind expects the framework interval type of its endpoints") {
    val references = ContractFixtures.emptyContract
    assertEquals(
      List(
        ValueShape.DateTimeInterval,
        ValueShape.DateInterval(IntervalEnd.Inclusive),
        ValueShape.DateInterval(IntervalEnd.Exclusive),
        ValueShape.MonthInterval(IntervalEnd.Inclusive),
        ValueShape.MonthInterval(IntervalEnd.Exclusive),
        ValueShape.TimeOfDayInterval
      ).map(SemanticTypes.expected(_, references)),
      List(
        "marcel.DateTimeInterval",
        "marcel.DateInterval.Inclusive",
        "marcel.DateInterval.Exclusive",
        "marcel.MonthInterval.Inclusive",
        "marcel.MonthInterval.Exclusive",
        "marcel.TimeOfDayInterval"
      )
    )
    assertEquals(
      SemanticTypes.expected(
        Field("extension", "Extensão", ValueShape.DateTimeInterval, required = false),
        references
      ),
      "Option[marcel.DateTimeInterval]"
    )
  }

  test("a duration with a positive minimum expects PositiveDuration; others NonNegativeDuration") {
    val references = ContractFixtures.emptyContract
    assertEquals(
      List(
        NumericDomain.Range(Some(1), None),
        NumericDomain.Range(Some(15), Some(240)),
        NumericDomain.Allowed(AllowedValueSet.unsafe(30, 60)),
        NumericDomain.Unbounded,
        NumericDomain.Range(Some(0), None),
        NumericDomain.Range(None, Some(60)),
        NumericDomain.Allowed(AllowedValueSet.unsafe(0, 30))
      ).map(domain =>
        SemanticTypes.expected(ValueShape.Duration(TimeUnit.Hours, domain), references)
      ),
      List.fill(3)("marcel.PositiveDuration") ++ List.fill(4)("marcel.NonNegativeDuration")
    )
  }

  test("contract enums spell their wire values and prose in kebab case") {
    assertEquals(ScopeMode.Any.asJson.noSpaces, "\"any\"")
    assertEquals(
      Json.fromString("some").as[ScopeMode].left.map(_.message),
      Left("expected one of all, any, got 'some'")
    )
    assertEquals(WireNameOrigin.Declared.asJson.noSpaces, "\"declared\"")
    assertEquals(TimeUnit.Days.prose(1), "1 day")
    assertEquals(TimeUnit.Hours.prose(3), "3 hours")
    assertEquals(TemporalUnit.Milliseconds.prose(1), "1 millisecond")
    assertEquals(TemporalUnit.Minutes.prose(0), "0 minutes")
  }
