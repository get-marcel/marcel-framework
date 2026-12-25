package marcel.simulator

import java.time.Instant

import io.circe.Json
import io.circe.syntax.EncoderOps
import marcel.core.{CommandName, EntityName, RawDb, Ref, RefTo}
import marcel.entity.MarcelEntity
import marcel.read.TypedDb

/** `.commandWith` end to end: the payload closure runs against the world at the step's own moment,
  * which is the only way a value the APP computed during the run reaches a later command. The
  * canonical flow is cancel-by-code — the salon mints a confirmation code from the `Random` port,
  * so no scenario can spell it when it is built.
  */

/** Reads the code the booking carries RIGHT NOW. Generic in the environment, so the same function
  * can be the payload of two steps at different points of one scenario — which is what makes the
  * closure's evaluation moment observable.
  */
def cancelWithCurrentCode[S, C, E, F <: Tuple, Env <: ("booking" Bound RefTo[Booking])](
    world: World[S, C, E, F, Env]
): CancelBookingCommand =
  CancelBookingCommand(world.value("booking"), world.entityFor("booking").confirmationCode)

class SimulatorCommandWithSpec extends SalonScenarioSuite:

  private val reserved =
    seededSalon.command(
      "cliente",
      ReserveBookingCommand(ref("slot"), "cliente@x.com"),
      creates = "booking".as[Booking]
    )

  test("the client cancels with the code the APP generated, which no scenario could have spelled"):
    traceOf(
      reserved
        .expect("the booking carries a generated code"): world =>
          val booking = world.entityFor("booking")
          assert(booking.confirmationCode.length == 6, booking.confirmationCode)
          assert(booking.confirmationCode.forall(_.isDigit), booking.confirmationCode)
          assert(booking.cancelledWith.isEmpty, "the booking was cancelled before it was asked")
        .commandWith("cliente")(world =>
          CancelBookingCommand(
            world.value("booking"),
            world.entityFor("booking").confirmationCode
          )
        )
        .expect("the booking is cancelled with its own code"): world =>
          val booking = world.entityFor("booking")
          assert(
            booking.cancelledWith == Some(booking.confirmationCode),
            s"cancelled with ${booking.cancelledWith}, code is ${booking.confirmationCode}"
          )
    ).map { trace =>
      assertEquals(trace.rejections, Nil)
      assertEquals(
        trace.steps
          .collect { case ran: StepRecord.CommandRan => ran.commandName.value }
          .takeRight(2),
        List("ReserveBookingCommand", "CancelBookingCommand")
      )
    }

  test("a wrong code derived at run time is refused, through commandWithExpecting"):
    traceOf(
      reserved
        .commandWithExpecting(
          "cliente",
          expecting = ExpectedOutcome.RejectedWith("WRONG_CONFIRMATION_CODE")
        )(world =>
          // Derived from the real code, so the payload is still a run-time value — and still wrong.
          CancelBookingCommand(
            world.value("booking"),
            s"x${world.entityFor("booking").confirmationCode}"
          )
        )
        .expect("the refused cancellation left the booking alone"): world =>
          assert(
            world.entityFor("booking").cancelledWith.isEmpty,
            "a refused cancellation cancelled the booking anyway"
          )
    ).map { trace =>
      assertEquals(
        trace.rejections.map(rejection =>
          (rejection.commandName.value, rejection.errors.map(_.code))
        ),
        List(("CancelBookingCommand", List("WRONG_CONFIRMATION_CODE")))
      )
    }

  test("an expected rejection that does not happen fails the step, run-time payload included"):
    failureOf(
      reserved.commandWithExpecting(
        "cliente",
        expecting = ExpectedOutcome.RejectedWith("WRONG_CONFIRMATION_CODE")
      )(cancelWithCurrentCode)
    ).map { error =>
      error match
        case missing: SimulatorError.ExpectedRejectionMissing =>
          assertEquals(missing.operationName, "CancelBookingCommand")
          assertEquals(missing.stepDescription, ".commandWith CancelBookingCommand")
        case other => fail(s"expected the missing-rejection refusal, got $other")
    }

  test("the closure is evaluated at ITS step: the same payload function reads two different codes"):
    traceOf(
      reserved
        .commandWith("cliente")(cancelWithCurrentCode)
        // `.capture` is how a past state reaches a later assertion: the row as it stood HERE,
        // held in memory and read back at the bound type.
        .capture("firstCancellation")(world => world.entityFor("booking"))
        .command("owner", RotateConfirmationCodeCommand(ref("booking")))
        .capture("rotated")(world => world.entityFor("booking"))
        .commandWith("cliente")(cancelWithCurrentCode)
        .expect("cancelled with the rotated code"): world =>
          val firstCancellation = world.value("firstCancellation")
          val rotated = world.value("rotated")
          val secondCancellation = world.entityFor("booking")
          assert(
            rotated.confirmationCode != firstCancellation.confirmationCode,
            "the rotation did not change the code, so the test proves nothing"
          )
          // One function, two steps, two payloads: each run read the row as it stood then.
          assert(firstCancellation.cancelledWith == Some(firstCancellation.confirmationCode))
          assert(secondCancellation.cancelledWith == Some(rotated.confirmationCode))
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("a run-time payload binds what its command creates, like any other command step"):
    traceOf(
      seededSalon
        .commandWith("owner", creates = "bia".as[Professional])(world =>
          CreateProfessionalCommand(s"${world.entityFor("ana").name} II")
        )
        .expect("the second professional is named after the first"): world =>
          assert(world.entityFor("bia").name == "Ana II", world.entityFor("bia").name)
    ).map { trace =>
      assertEquals(trace.createdRefs[Professional].size, 2)
    }

  test("a payload closure that raises refuses the run, naming the closure and not the runtime"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", RemoveProfessionalCommand(ref("ana")))
        .commandWith("owner")(world => CreateProfessionalCommand(world.entityFor("ana").name))
    ).map { error =>
      error match
        case raised: SimulatorError.PayloadClosureRaised =>
          assertEquals(raised.stepIndex, 3)
          assertEquals(raised.stepDescription, ".commandWith CreateProfessionalCommand")
          assertEquals(raised.errorClass, "ScenarioObservationFailure")
          assert(
            raised.errorMessage.contains("entity bound to 'ana' did not decode"),
            raised.errorMessage
          )
          assert(raised.message.contains("Nothing was invoked"), raised.message)
        case other => fail(s"expected the payload-closure refusal, got $other")
    }

  test("a sentinel-shaped string in a closure payload is data and reaches the app verbatim"):
    // `ref(...)` cannot appear inside the closure, so substitution must not touch its output:
    // "owner" IS bound, and a rewrite here would silently turn the literal name into a UUID.
    val sentinelShapedName = ScenarioRef.sentinel("owner")
    traceOf(
      seededSalon
        .commandWith("owner", creates = "bia".as[Professional])(_ =>
          CreateProfessionalCommand(sentinelShapedName)
        )
        .expect("the professional keeps the literal string as its name"): world =>
          assertEquals(world.entityFor("bia").name, sentinelShapedName)
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("a sentinel-shaped string naming nothing bound is not refused on the closure path"):
    // A `.command` payload carrying this would refuse with UnresolvedScenarioRef, telling the
    // author to fix a `ref(...)` — advice that cannot apply inside a closure. Here it is data.
    val sentinelShapedName = ScenarioRef.sentinel("no-such-binding")
    traceOf(
      seededSalon
        .commandWith("owner", creates = "bia".as[Professional])(_ =>
          CreateProfessionalCommand(sentinelShapedName)
        )
        .expect("the payload passed through untouched"): world =>
          assertEquals(world.entityFor("bia").name, sentinelShapedName)
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("an unknown actor on the dynamic path refuses before the closure runs"):
    // Unreachable through the typed surface (an unbound actor is a compile error), so the step
    // list is built the dynamic layer's way. The actor refusal must match `.command`'s, not be
    // masked by whatever a closure that could never invoke happens to throw.
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.CommandWith(
            ActingAs("ghost"),
            CommandName("CreateProfessionalCommand"),
            _ =>
              throw new IllegalStateException(
                "the closure ran for a step that could never invoke"
              ),
            ExpectedOutcome.Succeeds,
            Nil
          )
        )
      )
    failureOf(dynamic).map(error =>
      assertEquals(
        error,
        SimulatorError.UnknownActor(0, ".commandWith CreateProfessionalCommand", "ghost")
      )
    )

  test("a run-time payload acts as the bound user, through the same actor resolution"):
    traceOf(reserved.commandWith("cliente")(cancelWithCurrentCode)).map { trace =>
      assertEquals(
        trace.steps.collect {
          case ran: StepRecord.CommandRan if ran.commandName.value == "CancelBookingCommand" =>
            ran.actor
        },
        List(ActingAs("cliente"): ScenarioActor)
      )
    }

/** Build-time shape: what `.commandWith` puts in the step list, and what its stored closure does
  * when handed a world — asserted without booting an app.
  */
class CommandWithStepSpec extends munit.FunSuite:
  import ScenarioFixtures.{observedWorld, t0}

  private val bookingRef: String = "0198a0a0-0000-7000-8000-00000000000b"

  private val bookingEntity: EntityName = MarcelEntity.of[Booking].name

  private val bookingWorld: WorldView =
    WorldView(Map("booking" -> ScenarioValue.CreatedRef(Ref(bookingRef))))

  private def bookingRows(confirmationCode: String): RawDb =
    ScenarioFixtures.rowsOf(
      bookingEntity,
      Ref(bookingRef) -> Booking(
        RefTo(bookingRef),
        Instant.EPOCH,
        Instant.EPOCH,
        RefTo(ScenarioFixtures.firstSlotRef),
        "cliente@x.com",
        confirmationCode,
        None
      ).asJson
    )

  private def onlyCommandWith(scenario: Scenario[?, ?, ?, ?, ?]): ScenarioStep.CommandWith =
    scenario.steps
      .collectFirst { case step: ScenarioStep.CommandWith => step }
      .getOrElse(fail("no commandWith step"))

  /** What the simulator hands a payload closure. These tests exercise only the name-shaped reads,
    * so the projection behind `world.db[S]` is empty.
    */
  private def observationOf(world: WorldView, projection: RawDb = Map.empty): ScenarioObservation =
    ScenarioObservation.omniscientOnly(
      world,
      TypedDb.detached[Any](projection),
      ScenarioPortRegistries((), (), ())
    )

  private val cancelling = SalonApp.scenario
    .startingAt(t0)
    .register("cliente@x.com", as = "cliente")
    .command(
      "cliente",
      ReserveBookingCommand(RefTo(ScenarioFixtures.firstSlotRef), "cliente@x.com"),
      creates = "booking".as[Booking]
    )
    .commandWith("cliente")(cancelWithCurrentCode)

  test("the step records the actor, the wire command name and its expected outcome"):
    val step = onlyCommandWith(cancelling)
    assertEquals(step.actor, ActingAs("cliente"): ScenarioActor)
    assertEquals(step.commandName, CancelBookingCommand.name)
    assertEquals(step.expecting, ExpectedOutcome.Succeeds)
    assertEquals(step.creates, Nil)

  test("the stored closure encodes the payload from the world it is handed"):
    val payload =
      onlyCommandWith(cancelling).payload(observationOf(bookingWorld, bookingRows("424242")))
    assertEquals(payload.hcursor.get[String]("bookingId").toOption, Some(bookingRef))
    assertEquals(payload.hcursor.get[String]("confirmationCode").toOption, Some("424242"))

  test("the closure reads the world it is given, so two worlds produce two payloads"):
    val step = onlyCommandWith(cancelling)
    assertEquals(
      step
        .payload(observationOf(bookingWorld, bookingRows("424242")))
        .hcursor
        .get[String]("confirmationCode")
        .toOption,
      Some("424242")
    )
    assertEquals(
      step
        .payload(observationOf(bookingWorld, bookingRows("999999")))
        .hcursor
        .get[String]("confirmationCode")
        .toOption,
      Some("999999")
    )

  test("a closure reading a name the world does not carry raises the observation failure"):
    val step = onlyCommandWith(cancelling)
    interceptMessage[ScenarioObservationFailure]("scenario name 'booking' was never bound"):
      val _ = step.payload(observationOf(WorldView(Map.empty)))

  test("commandWithExpecting records the code the step demands, and binds nothing"):
    val step = onlyCommandWith(
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .commandWithExpecting(
          "owner",
          expecting = ExpectedOutcome.RejectedWith("NONPOSITIVE_MINUTES")
        )(world => CreateServiceCommand(world.entityFor("ana").name, 0))
    )
    assertEquals(step.expecting, ExpectedOutcome.RejectedWith("NONPOSITIVE_MINUTES"))
    assertEquals(step.creates, Nil)
    assertEquals(
      step
        .payload(observationOf(observedWorld, ScenarioFixtures.observedProjection))
        .hcursor
        .get[String]("name")
        .toOption,
      Some("Ana")
    )

  test("the `creates` variant records the binding through the same machinery as `.command`"):
    val step = onlyCommandWith(
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .commandWith("owner", creates = "bia".as[Professional])(world =>
          CreateProfessionalCommand(world.entityFor("ana").name)
        )
    )
    assertEquals(
      step.creates,
      List(
        CreatedBinding("bia", EntityName("professional"), BindingCardinality.ExactlyOne)
      )
    )

  test("StepDescription names the step by its DSL method and the command it posts"):
    assertEquals(
      StepDescription.of(onlyCommandWith(cancelling)),
      ".commandWith CancelBookingCommand"
    )

  test("a commandWith binding counts like any other in the run-time validation"):
    val steps = ScenarioFixtures.withOwner
      .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
      .commandWith("owner", creates = "bia".as[Professional])(world =>
        CreateProfessionalCommand(world.entityFor("ana").name)
      )
      .steps
    assertEquals(ScenarioValidation.bindingNames(steps), Vector("owner", "ana", "bia"))
    assertEquals(ScenarioValidation.duplicateBindingNames(steps), Nil)
    assertEquals(ScenarioValidation.conflictingBindingTypes(steps), Nil)

  test("conflictingBindingTypes reaches a commandWith step built without the typed surface"):
    val conflicted = Vector(
      ScenarioStep.CommandWith(
        Anonymous,
        CancelBookingCommand.name,
        _ => Json.obj(),
        ExpectedOutcome.Succeeds,
        List(
          CreatedBinding("one", EntityName("booking"), BindingCardinality.ExactlyOne),
          CreatedBinding("two", EntityName("booking"), BindingCardinality.ExactlyOne)
        )
      )
    )
    assertEquals(
      ScenarioValidation.conflictingBindingTypes(conflicted),
      List(BindingTypeConflict(0, "booking"))
    )

/** The fixture's own pure helper: the app-computed value the whole feature exists to carry. */
class ConfirmationCodeSpec extends munit.FunSuite:

  test("a code is always six digits, zero-padded"):
    assertEquals(SalonRules.confirmationCodeFrom(7L), "000007")
    assertEquals(SalonRules.confirmationCodeFrom(0L), "000000")
    assertEquals(SalonRules.confirmationCodeFrom(123456L), "123456")

  test("the low six digits of a large value are what the code keeps"):
    assertEquals(SalonRules.confirmationCodeFrom(9876543210L), "543210")

  test("negative bits still produce digits: the sign is masked, not abs-ed"):
    assert(
      SalonRules.confirmationCodeFrom(-1L).forall(_.isDigit),
      SalonRules.confirmationCodeFrom(-1L)
    )
    assert(
      SalonRules.confirmationCodeFrom(Long.MinValue).forall(_.isDigit),
      SalonRules.confirmationCodeFrom(Long.MinValue)
    )
    assertEquals(SalonRules.confirmationCodeFrom(Long.MinValue), "000000")
