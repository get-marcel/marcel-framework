package marcel.simulator

import io.circe.Json
import io.circe.syntax.EncoderOps
import marcel.core.{EntityName, RawDb, Ref, RefTo}
import marcel.entity.MarcelEntity
import marcel.read.TypedDb

import java.time.Instant
import scala.concurrent.duration.{Duration, DurationInt}

/** Proofs that the locked surface compiles with no type ascriptions and produces plain
  * interpretable data; `MarcelSimulatorSpec` proves the data runs.
  */
object ScenarioFixtures:
  val t0: Instant = Instant.parse("2026-01-01T09:00:00Z")

  val anaRef: String = "0198a0a0-0000-7000-8000-000000000001"
  val corteRef: String = "0198a0a0-0000-7000-8000-000000000002"
  val firstSlotRef: String = "0198a0a0-0000-7000-8000-000000000003"
  val secondSlotRef: String = "0198a0a0-0000-7000-8000-000000000004"

  val ana: Professional = Professional(RefTo(anaRef), Instant.EPOCH, Instant.EPOCH, "Ana")
  val corte: Service = Service(RefTo(corteRef), Instant.EPOCH, Instant.EPOCH, "Corte", 30, None)
  val slots: List[Slot] = List(
    Slot(
      RefTo(firstSlotRef),
      Instant.EPOCH,
      Instant.EPOCH,
      RefTo(anaRef),
      t0.plusSeconds(3600),
      None,
      None,
      None
    ),
    Slot(
      RefTo(secondSlotRef),
      Instant.EPOCH,
      Instant.EPOCH,
      RefTo(anaRef),
      t0.plusSeconds(7200),
      None,
      None,
      None
    )
  )

  val professionalEntity: EntityName = MarcelEntity.of[Professional].name
  val serviceEntity: EntityName = MarcelEntity.of[Service].name
  val slotEntity: EntityName = MarcelEntity.of[Slot].name

  /** Rows in the shape the projection holds them — what a `World` built by hand reads through. */
  def rowsOf(entityName: EntityName, rows: (Ref, Json)*): RawDb =
    Map(entityName -> rows.toMap.view.mapValues(_.asObject.get.toMap).toMap)

  val observedWorld: WorldView = WorldView(
    Map(
      "ana" -> ScenarioValue.CreatedRef(Ref(anaRef)),
      "corte" -> ScenarioValue.CreatedRef(Ref(corteRef)),
      "slots" -> ScenarioValue.CreatedRefs(slots.map(_.id.toRef))
    )
  )

  /** The rows [[observedWorld]]'s names point at. */
  val observedProjection: RawDb =
    rowsOf(professionalEntity, Ref(anaRef) -> ana.asJson) ++
      rowsOf(serviceEntity, Ref(corteRef) -> corte.asJson) ++
      rowsOf(slotEntity, slots.map(slot => slot.id.toRef -> slot.asJson)*)

  /** Annotated with the alias so a Found/Required message prints one type parameter on BOTH halves,
    * not just the Required one.
    */
  val empty: SalonApp.SalonScenario[Any] = SalonApp.scenario.startingAt(t0)

  val withOwner = SalonApp.scenario.startingAt(t0).register("dono@x.com", as = "owner")

  /** One type parameter, through the app's own alias — what a generated app's fragments look like.
    * The five-parameter form is what a fragment needs only when it must also accept a scenario that
    * replaced a fake with `.withPort`.
    */
  def seedSalon[Values <: Acts["owner"]](
      scenarioSoFar: SalonApp.SalonScenario[Values]
  ) =
    scenarioSoFar.command(
      "owner",
      CreateStaffedServiceCommand("Ana", "Corte", 30),
      creates = ("ana".as[Professional], "corte".as[Service])
    )

  /** Compiles even when the caller already bound "ana" — the hole `FreshName` cannot see. */
  def rebindsAna[Values <: Acts["owner"]](
      scenarioSoFar: SalonApp.SalonScenario[Values]
  ) =
    scenarioSoFar.command(
      "owner",
      CreateProfessionalCommand("Ana II"),
      creates = "ana".as[Professional]
    )

class ScenarioDslSpec extends munit.FunSuite:
  import ScenarioFixtures.{
    corteRef,
    firstSlotRef,
    observedWorld,
    secondSlotRef,
    seedSalon,
    t0,
    withOwner
  }

  val booking = SalonApp.scenario
    .startingAt(t0)
    .register("dono@x.com", as = "owner")
    .register("cliente@x.com", as = "cliente")
    .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
    .command("owner", CreateServiceCommand("Corte", 30), creates = "corte".as[Service])
    .command("owner", AssignServiceCommand(ref("ana"), ref("corte")))
    .command("owner", OpenWeekCommand(ref("ana"), 2), creates = "slots".asAllOf[Slot])
    .expect("the salon is set up"): world =>
      // Plain `assert`, not munit's: the stored closure must not capture the suite.
      assert(world.entityFor("ana").name == "Ana", "ana decodes to the bound Professional")
      assert(world.value("corte").value == corteRef, "corte resolves to its ref")
      assert(
        world.entitiesFor("slots").map(_.professionalId.value) == List(
          ScenarioFixtures.anaRef,
          ScenarioFixtures.anaRef
        ),
        "the collective binding decodes every created Slot"
      )
      assert(
        world.value("slots").map(_.value) == List(firstSlotRef, secondSlotRef),
        "the collective binding exposes every created ref"
      )
    .advance(2.hours)
    .fireDue(creates = "reminder".as[Reminder])

  test("the scenario is a list of plain steps"):
    assertEquals(booking.steps.size, 9)
    assertEquals(booking.steps(7), ScenarioStep.Advance(2.hours): ScenarioStep)
    assertEquals(booking.steps.head, ScenarioStep.Register("dono@x.com", "owner"))

  test("actors are resolved from the environment"):
    val actors = booking.steps.collect { case command: ScenarioStep.Command => command.actor }
    assertEquals(actors, Vector.fill(4)(ActingAs("owner")))

  test("`creates` is recorded for the simulator to verify and bind"):
    val creations = booking.steps.collect:
      case command: ScenarioStep.Command => command.creates
      case fireDue: ScenarioStep.FireDue => fireDue.creates
    assertEquals(
      creations.flatten,
      Vector(
        CreatedBinding("ana", EntityName("professional"), BindingCardinality.ExactlyOne),
        CreatedBinding("corte", EntityName("service"), BindingCardinality.ExactlyOne),
        CreatedBinding("slots", EntityName("slot"), BindingCardinality.AllCreated),
        CreatedBinding("reminder", EntityName("reminder"), BindingCardinality.ExactlyOne)
      )
    )

  test("entity names are the app schema's, derived from MarcelEntity"):
    assertEquals("x".as[Professional].recorded.entityTypeName, EntityName("professional"))
    assertEquals("x".asAllOf[Slot].recorded.entityTypeName, EntityName("slot"))

  test("registration is its own step, because marcel.entity.User is a system entity"):
    val registrations = booking.steps.collect { case register: ScenarioStep.Register => register }
    assertEquals(
      registrations,
      Vector(
        ScenarioStep.Register("dono@x.com", "owner"),
        ScenarioStep.Register("cliente@x.com", "cliente")
      )
    )

  test("command names come from the payload's companion CommandSpec, not a JVM class name"):
    val names = booking.steps.collect { case command: ScenarioStep.Command => command.commandName }
    assertEquals(
      names.map(_.value),
      Vector(
        "CreateProfessionalCommand",
        "CreateServiceCommand",
        "AssignServiceCommand",
        "OpenWeekCommand"
      )
    )
    assertEquals(
      summon[CommandNameOf[BookSlotCommand]].value,
      BookSlotCommand.name
    )

  test("`ref` reaches the encoded payload as a substitutable sentinel"):
    val assign = booking.steps
      .collectFirst {
        case command: ScenarioStep.Command if command.commandName.value == "AssignServiceCommand" =>
          command
      }
      .getOrElse(fail("no AssignServiceCommand step"))
    assertEquals(
      assign.payload.hcursor.get[String]("professionalId").toOption,
      Some("$scenario-ref:ana")
    )
    assertEquals(
      assign.payload.hcursor.get[String]("serviceId").toOption,
      Some("$scenario-ref:corte")
    )
    assertEquals(ScenarioRef.unapply("$scenario-ref:ana"), Some("ana"))
    assertEquals(ScenarioRef.unapply("0198a0a0-0000-7000-8000-000000000000"), None)

  test("a stored assertion runs against the world the simulator supplies"):
    val expectation = booking.steps
      .collectFirst { case expect: ScenarioStep.Expect => expect }
      .getOrElse(fail("no Expect step"))
    assertEquals(expectation.label, "the salon is set up")
    expectation.assertion(
      ScenarioObservation
        .omniscientOnly(
          observedWorld,
          TypedDb.detached[Any](ScenarioFixtures.observedProjection),
          ScenarioPortRegistries((), (), ())
        )
    )
    interceptMessage[ScenarioObservationFailure]("scenario name 'ana' was never bound"):
      expectation.assertion(
        ScenarioObservation.omniscientOnly(
          WorldView(Map.empty),
          TypedDb.detached[Any](Map.empty),
          ScenarioPortRegistries((), (), ())
        )
      )

  test("a sub-scenario composes through `pipe` when the environment satisfies its bound"):
    val composed =
      withOwner.pipe(seedSalon).command("owner", AssignServiceCommand(ref("ana"), ref("corte")))
    assertEquals(composed.steps.size, 3)
    val staffed = composed.steps
      .collectFirst {
        case command: ScenarioStep.Command
            if command.commandName.value == "CreateStaffedServiceCommand" =>
          command
      }
      .getOrElse(fail("no CreateStaffedServiceCommand step"))
    assertEquals(
      staffed.creates,
      List(
        CreatedBinding("ana", EntityName("professional"), BindingCardinality.ExactlyOne),
        CreatedBinding("corte", EntityName("service"), BindingCardinality.ExactlyOne)
      )
    )

  test("a command expects success unless the step says otherwise"):
    val outcomes = booking.steps.collect { case command: ScenarioStep.Command => command.expecting }
    assertEquals(outcomes, Vector.fill(4)(ExpectedOutcome.Succeeds))

  test("`expecting` records the code the step demands the command be refused with"):
    val refusal = withOwner
      .commandExpecting(
        "owner",
        BookSlotCommand(RefTo("0198a0a0-0000-7000-8000-00000000000a"), "cliente@x.com"),
        expecting = ExpectedOutcome.RejectedWith("MIN_TIME_BEFORE")
      )
      .steps
      .collectFirst { case command: ScenarioStep.Command => command }
      .getOrElse(fail("no command step"))
    assertEquals(refusal.expecting, ExpectedOutcome.RejectedWith("MIN_TIME_BEFORE"))
    assertEquals(refusal.creates, Nil)

  test("`drainEffects` binds through the same machinery as `fireDue`"):
    val drained = withOwner.drainEffects(creates = "reminder".as[Reminder]).steps.last
    assertEquals(
      drained,
      ScenarioStep.DrainEffects(
        List(
          CreatedBinding("reminder", EntityName("reminder"), BindingCardinality.ExactlyOne)
        )
      )
    )
    assertEquals(withOwner.drainEffects().steps.last, ScenarioStep.DrainEffects(Nil))

  test("Anonymous is an actor everywhere, with no binding needed"):
    val anonymous = ScenarioFixtures.empty
      .command(Anonymous, CreateProfessionalCommand("Ana"))
      .steps
      .collectFirst { case command: ScenarioStep.Command => command.actor }
    assertEquals(anonymous, Some(Anonymous))

class ScenarioStepValidationSpec extends munit.FunSuite:
  import ScenarioFixtures.{rebindsAna, seedSalon, t0, withOwner}

  test("bindingNames lists every bound name in step order, repeats included"):
    val steps = withOwner.pipe(seedSalon).pipe(rebindsAna).advance(1.hour).fireDue().steps
    assertEquals(ScenarioValidation.bindingNames(steps), Vector("owner", "ana", "corte", "ana"))

  test("bindingNames is empty for a scenario that binds nothing"):
    val steps = SalonApp.scenario.startingAt(t0).advance(1.hour).fireDue().drainEffects().steps
    assertEquals(ScenarioValidation.bindingNames(steps), Vector.empty)

  test("expectLabels lists every expect label in step order"):
    val steps = withOwner.expect("first")(_ => ()).expect("second")(_ => ()).steps
    assertEquals(ScenarioValidation.expectLabels(steps), Vector("first", "second"))

  test("duplicateExpectLabels catches a label `Trace.at` could not disambiguate"):
    val steps = withOwner.expect("same")(_ => ()).expect("same")(_ => ()).steps
    assertEquals(ScenarioValidation.duplicateExpectLabels(steps), List("same"))

  test("duplicateExpectLabels is empty when every label is distinct"):
    val steps = withOwner.expect("first")(_ => ()).expect("second")(_ => ()).steps
    assertEquals(ScenarioValidation.duplicateExpectLabels(steps), Nil)

  test("bindingNames counts a drainEffects binding like any other"):
    val steps = withOwner.drainEffects(creates = "reminder".as[Reminder]).steps
    assertEquals(ScenarioValidation.bindingNames(steps), Vector("owner", "reminder"))

  test("duplicateBindingNames catches the rebinding `pipe` hides from the compiler"):
    val steps = withOwner.pipe(seedSalon).pipe(rebindsAna).steps
    assertEquals(ScenarioValidation.duplicateBindingNames(steps), List("ana"))

  test("duplicateBindingNames is empty when every name is bound once"):
    assertEquals(ScenarioValidation.duplicateBindingNames(withOwner.pipe(seedSalon).steps), Nil)

  test("duplicateBindingNames reports each repeated name once, in first-binding order"):
    val steps = withOwner
      .pipe(rebindsAna)
      .pipe(rebindsAna)
      .pipe(rebindsAna)
      .steps
    assertEquals(ScenarioValidation.duplicateBindingNames(steps), List("ana"))

  test("negativeAdvanceSteps lists each negative advance with its index and duration"):
    val steps = withOwner
      .advance(1.hour)
      .advance((-2).hours)
      .advance(Duration.Zero)
      .advance((-1).minute)
      .steps
    assertEquals(
      ScenarioValidation.backwardsClockSteps(steps, t0),
      List(
        BackwardsClockStep.ByDuration(2, (-2).hours),
        BackwardsClockStep.ByDuration(4, (-1).minute)
      )
    )

  test("an advanceTo target further out than a FiniteDuration holds is simply forward"):
    // `Duration.between(...).toNanos` overflows past ~292 years, so a validation pass that
    // subtracted instants would throw here instead of answering "nothing moves backwards".
    val steps = withOwner.advanceTo(t0.plus(400L * 365L, java.time.temporal.ChronoUnit.DAYS)).steps
    assertEquals(ScenarioValidation.backwardsClockSteps(steps, t0), Nil)

  test("the longest advance there is moves the cursor whole, so an advanceTo behind it is caught"):
    val landing = t0.plus(106751L, java.time.temporal.ChronoUnit.DAYS)
    val behind = t0.plus(100000L, java.time.temporal.ChronoUnit.DAYS)
    val steps = withOwner.advance(106751.days).advanceTo(behind).steps
    assertEquals(
      ScenarioValidation.backwardsClockSteps(steps, t0),
      List(BackwardsClockStep.ToInstant(2, behind, landing))
    )

  test("an advanceTo into the past is reported as the instant it named"):
    val past = t0.minusSeconds(3600)
    val steps = withOwner.advanceTo(past).steps
    assertEquals(
      ScenarioValidation.backwardsClockSteps(steps, t0),
      List(BackwardsClockStep.ToInstant(1, past, t0))
    )

  test("negativeAdvanceSteps is empty when every advance moves forward or stands still"):
    val steps =
      withOwner.advance(1.hour).advance(Duration.Zero).steps
    assertEquals(ScenarioValidation.backwardsClockSteps(steps, t0), Nil)

  test("conflictingBindingTypes catches two single bindings of one type in one step"):
    val conflicted = Vector(
      ScenarioStep.FireDue(
        List(
          CreatedBinding("first", EntityName("professional"), BindingCardinality.ExactlyOne),
          CreatedBinding("second", EntityName("professional"), BindingCardinality.ExactlyOne)
        )
      )
    )
    assertEquals(
      ScenarioValidation.conflictingBindingTypes(conflicted),
      List(BindingTypeConflict(0, "professional"))
    )

  test("conflictingBindingTypes catches a single and a collective binding of one type in one step"):
    val conflicted = Vector(
      ScenarioStep.DrainEffects(
        List(
          CreatedBinding("one", EntityName("slot"), BindingCardinality.ExactlyOne),
          CreatedBinding("all", EntityName("slot"), BindingCardinality.AllCreated)
        )
      )
    )
    assertEquals(
      ScenarioValidation.conflictingBindingTypes(conflicted),
      List(BindingTypeConflict(0, "slot"))
    )

  test("conflictingBindingTypes reports every conflicted type of a step, ordered by type name"):
    val conflicted = Vector(
      ScenarioStep.FireDue(
        List(
          CreatedBinding("a", EntityName("slot"), BindingCardinality.ExactlyOne),
          CreatedBinding("b", EntityName("slot"), BindingCardinality.ExactlyOne),
          CreatedBinding("c", EntityName("professional"), BindingCardinality.ExactlyOne),
          CreatedBinding("d", EntityName("professional"), BindingCardinality.ExactlyOne)
        )
      )
    )
    assertEquals(
      ScenarioValidation.conflictingBindingTypes(conflicted),
      List(BindingTypeConflict(0, "professional"), BindingTypeConflict(0, "slot"))
    )

  test("conflictingBindingTypes allows the same type bound on DIFFERENT steps"):
    val steps = withOwner
      .pipe(seedSalon)
      .command("owner", CreateProfessionalCommand("Bia"), creates = "bia".as[Professional])
      .steps
    assertEquals(ScenarioValidation.conflictingBindingTypes(steps), Nil)

  test("conflictingBindingTypes allows two distinct types in one step"):
    assertEquals(
      ScenarioValidation.conflictingBindingTypes(withOwner.pipe(seedSalon).steps),
      Nil
    )
