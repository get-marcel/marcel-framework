package marcel.simulator

import io.circe.Json
import marcel.core.{DefectCode, QueryName}
import marcel.i18n.TestMessages

import java.time.Instant

class SimulatorQuerySpec extends SalonScenarioSuite:

  private val booked = seededSalon
    .command("cliente", ReserveBookingCommand(ref("slot"), "cliente@x.com"), "booking".as[Booking])

  // --- a query that answers ---------------------------------------------------

  test("a query answers, and its result is bound to a name and read back fully typed"):
    traceOf(
      seededSalon
        .query("cliente", OpenSlotsQuery(ref("ana")), as = "grid")
        .expect("the open grid holds the slot the week opened"): world =>
          val grid: List[OpenSlot] = world.value("grid")
          assertEquals(grid.map(_.slotId), List(world.value("slot")))
    ).map { trace =>
      assertEquals(trace.queryResults.map(_.queryName), List(QueryName("OpenSlotsQuery")))
      assertEquals(trace.queryRejections, Nil)
    }

  test("the anonymous actor may run a public query — the access rule is the app's, not the DSL's"):
    traceOf(
      seededSalon
        .query(Anonymous, OpenSlotsQuery(ref("ana")), as = "publicGrid")
        .expect("a walk-in sees the same grid")(world =>
          assertEquals(world.value("publicGrid").size, 1)
        )
    ).void

  test("the query runs at ITS step, so two calls around a command answer differently"):
    traceOf(
      seededSalon
        .query("cliente", OpenSlotsQuery(ref("ana")), as = "before")
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .query("cliente", OpenSlotsQuery(ref("ana")), as = "after")
        .expect("booking the slot took it out of the grid"): world =>
          assertEquals(world.value("before").size, 1)
          assertEquals(world.value("after"), Nil)
    ).void

  test("`ref(...)` in query args is substituted exactly as in a command payload"):
    traceOf(
      seededSalon
        .query("cliente", OpenSlotsQuery(ref("ana")), as = "grid")
        .expect("the sentinel never reached the app")(world =>
          assertEquals(world.value("grid").size, 1)
        )
    ).map { trace =>
      val args = trace.queryResults.map(_.args.hcursor.get[String]("professionalId").toOption)
      assert(
        args.forall(_.exists(!_.startsWith(ScenarioRef.prefix))),
        s"a scenario-ref sentinel reached the query args: $args"
      )
    }

  test("a query result reads the world at its own step, even when a later step changes the rows"):
    traceOf(
      seededSalon
        .query("cliente", OpenSlotsQuery(ref("ana")), as = "snapshot")
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .expect("the binding still holds what the query answered back then")(world =>
          assertEquals(world.value("snapshot").size, 1)
        )
    ).void

  // --- a query that is refused ------------------------------------------------

  test("an anonymous actor on an authed query is refused by the app's own access rule"):
    traceOf(
      booked.queryExpecting(
        Anonymous,
        BookingByCodeQuery("000000"),
        expecting = ExpectedOutcome.RejectedWith("REQUIRES_LOGIN")
      )
    ).map { trace =>
      assertEquals(
        trace.queryRejections.map(rejection => rejection.errors.map(_.code)),
        List(List("REQUIRES_LOGIN"))
      )
      assertEquals(trace.queryResults, Nil)
    }

  test("`Rejected` accepts the refusal without naming its code, and records what it was"):
    traceOf(
      booked.queryExpecting(
        Anonymous,
        BookingByCodeQuery("000000"),
        expecting = ExpectedOutcome.Rejected
      )
    ).map { trace =>
      assertEquals(
        trace.queryRejections.map(rejection => rejection.errors.map(_.code)),
        List(List("REQUIRES_LOGIN"))
      )
    }

  test("a signed-in actor with a code that matches nothing is refused by the query body"):
    traceOf(
      booked.queryExpecting(
        "cliente",
        BookingByCodeQuery("nope-not-a-code"),
        expecting = ExpectedOutcome.RejectedWith("NO_SUCH_BOOKING")
      )
    ).map { trace =>
      assertEquals(
        trace.queryRejections.map(rejection => rejection.errors.map(_.code)),
        List(List("NO_SUCH_BOOKING"))
      )
    }

  test("a query that answers where the step demanded a refusal fails the run, naming the query"):
    failureOf(
      seededSalon.queryExpecting(
        "cliente",
        OpenSlotsQuery(ref("ana")),
        expecting = ExpectedOutcome.RejectedWith("NOPE")
      )
    ).map {
      case missing: SimulatorError.ExpectedRejectionMissing =>
        assertEquals(missing.operationName, "OpenSlotsQuery")
        assertEquals(missing.stepDescription, ".query OpenSlotsQuery")
      case other => fail(s"expected the missing-rejection refusal, got ${other.message}")
    }

  test("`Rejected` on a query that answers says the app ALLOWED what the step forbade"):
    failureOf(
      seededSalon.queryExpecting(
        "cliente",
        OpenSlotsQuery(ref("ana")),
        expecting = ExpectedOutcome.Rejected
      )
    ).map {
      case missing: SimulatorError.ExpectedAnyRejectionMissing =>
        assertEquals(missing.operationName, "OpenSlotsQuery")
        assert(clue(missing.message).contains("the app allowed it"))
      case other => fail(s"expected the any-rejection refusal, got ${other.message}")
    }

  test("a refused query the step expected to answer fails the run, with the codes and the advice"):
    failureOf(booked.query(Anonymous, BookingByCodeQuery("000000"), as = "found")).map {
      case rejected: SimulatorError.UnexpectedQueryRejection =>
        assertEquals(rejected.queryName, "BookingByCodeQuery")
        assertEquals(rejected.errors.map(_.code), List("REQUIRES_LOGIN"))
        assert(clue(rejected.message).contains(".queryExpecting"))
      case other => fail(s"expected the unexpected-rejection refusal, got ${other.message}")
    }

  test("a rejection under the wrong code is a mismatch, not a pass"):
    failureOf(
      booked.queryExpecting(
        Anonymous,
        BookingByCodeQuery("000000"),
        expecting = ExpectedOutcome.RejectedWith("NO_SUCH_BOOKING")
      )
    ).map {
      case mismatch: SimulatorError.RejectionCodeMismatch =>
        assertEquals(mismatch.operationName, "BookingByCodeQuery")
        assertEquals(mismatch.expectedErrorCode, "NO_SUCH_BOOKING")
        assertEquals(mismatch.errors.map(_.code), List("REQUIRES_LOGIN"))
      case other => fail(s"expected the code mismatch, got ${other.message}")
    }

  // --- a crash is not a refusal -----------------------------------------------

  test("a query body that THROWS does not satisfy `Rejected` — the app decided nothing"):
    failureOf(
      seededSalon
        .queryExpecting("cliente", ExplodeQuery("kaboom"), expecting = ExpectedOutcome.Rejected)
    ).map {
      case crashed: SimulatorError.OperationCrashed =>
        assertEquals(crashed.operationName, "ExplodeQuery")
        assertEquals(crashed.defectCodes.toList, List(DefectCode.QueryThrew))
        assert(clue(crashed.message).contains("CRASHED"))
        assert(clue(crashed.message).contains("""RejectedWith("QUERY_THREW")"""))
      case other => fail(s"expected the crash refusal, got ${other.message}")
    }

  test("naming QUERY_THREW is still how a step asserts a crash on purpose"):
    traceOf(
      seededSalon.queryExpecting(
        "cliente",
        ExplodeQuery("kaboom"),
        expecting = ExpectedOutcome.RejectedWith("QUERY_THREW")
      )
    ).map { trace =>
      assertEquals(
        trace.queryRejections.map(rejection => rejection.errors.map(_.code)),
        List(List("QUERY_THREW"))
      )
    }

  test("a crashing query the step expected to answer says so, with the diagnostic the wire omits"):
    failureOf(seededSalon.query("cliente", ExplodeQuery("kaboom"), as = "boom")).map {
      case rejected: SimulatorError.UnexpectedQueryRejection =>
        assertEquals(rejected.errors.map(_.code), List("QUERY_THREW"))
        assert(clue(rejected.message).contains("This is a CRASH"))
        assert(clue(rejected.message).contains("QUERY_THREW: kaboom"))
      case other => fail(s"expected the unexpected-rejection refusal, got ${other.message}")
    }

  // --- queryWith: args the APP computed ---------------------------------------

  test("queryWith carries the code the app minted, which no scenario could have spelled"):
    traceOf(
      booked
        .queryWith("cliente", as = "found")(world =>
          BookingByCodeQuery(world.entityFor("booking").confirmationCode)
        )
        .expect("the lookup found the booking the client made"): world =>
          assertEquals(world.value("found"), BookingSummary("cliente@x.com", false))
    ).map { trace =>
      assertEquals(trace.queryResults.map(_.queryName), List(QueryName("BookingByCodeQuery")))
    }

  test("queryWithExpecting refuses a WRONG app-derived value, which is what proves the gate"):
    traceOf(
      booked.queryWithExpecting(
        "cliente",
        expecting = ExpectedOutcome.RejectedWith("NO_SUCH_BOOKING")
      )(world => BookingByCodeQuery(s"x${world.entityFor("booking").confirmationCode}"))
    ).map { trace =>
      assertEquals(
        trace.queryRejections.map(rejection => rejection.errors.map(_.code)),
        List(List("NO_SUCH_BOOKING"))
      )
    }

  test("a query args closure that raises refuses the run, naming the closure and not the runtime"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", RemoveProfessionalCommand(ref("ana")))
        // `entityFor`, not `value`: a ref survives a delete, the row is what stops decoding.
        .queryWith("owner", as = "grid")(world => OpenSlotsQuery(world.entityFor("ana").id))
    ).map {
      case raised: SimulatorError.PayloadClosureRaised =>
        assertEquals(raised.stepDescription, ".queryWith OpenSlotsQuery")
        assertEquals(raised.errorClass, "ScenarioObservationFailure")
      case other => fail(s"expected the payload-closure refusal, got ${other.message}")
    }

  // --- the query view and the row view, side by side --------------------------

  test("a query sees what no row-shaped read can: a value the app derived, not a row"):
    traceOf(
      seededSalon
        .query("cliente", OpenSlotsQuery(ref("ana")), as = "grid")
        .expect("the derived grid and the raw rows agree, by different routes"): world =>
          val slots = world.db.slots.all
          assertEquals(slots.size, 1)
          assertEquals(world.value("grid").map(_.startsAt), slots.map(_.startsAt))
    ).void

/** The step's build-time shape, with no app booted. */
class QueryStepSpec extends munit.FunSuite:

  private val t0: Instant = Instant.parse("2026-01-01T09:00:00Z")

  private val asking = SalonApp.scenario
    .startingAt(t0)
    .register("cliente@x.com", as = "cliente")
    .command("cliente", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
    .query("cliente", OpenSlotsQuery(ref("ana")), as = "grid")

  private def onlyQuery(scenario: Scenario[?, ?, ?, ?, ?]): ScenarioStep.Query =
    scenario.steps
      .collectFirst { case step: ScenarioStep.Query => step }
      .getOrElse(fail("no query step"))

  test("the step records the actor, the derived wire name, the outcome and the bound name"):
    val step = onlyQuery(asking)
    assertEquals(step.actor, ActingAs("cliente"): ScenarioActor)
    assertEquals(step.queryName, QueryName("OpenSlotsQuery"))
    assertEquals(step.expecting, ExpectedOutcome.Succeeds)
    assertEquals(step.bindsResultTo.map(_.scenarioName), Some("grid"))

  test("the args are encoded at build time, with `ref` left as a sentinel for the simulator"):
    assertEquals(
      onlyQuery(asking).args.hcursor.get[String]("professionalId").toOption,
      Some(ScenarioRef.sentinel("ana"))
    )

  test("queryExpecting binds nothing, because a refused query answers no result"):
    val step = onlyQuery(
      SalonApp.scenario
        .startingAt(t0)
        .register("cliente@x.com", as = "cliente")
        .command("cliente", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .queryExpecting(
          Anonymous,
          OpenSlotsQuery(ref("ana")),
          expecting = ExpectedOutcome.Rejected
        )
    )
    assertEquals(step.actor, Anonymous: ScenarioActor)
    assertEquals(step.expecting, ExpectedOutcome.Rejected)
    assertEquals(step.bindsResultTo, None)

  test("a queryWith step carries a closure, and its name is bound all the same"):
    val step = SalonApp.scenario
      .startingAt(t0)
      .register("cliente@x.com", as = "cliente")
      .command("cliente", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
      .queryWith("cliente", as = "grid")(world => OpenSlotsQuery(world.value("ana")))
      .steps
      .collectFirst { case step: ScenarioStep.QueryWith => step }
      .getOrElse(fail("no queryWith step"))
    assertEquals(step.queryName, QueryName("OpenSlotsQuery"))
    assertEquals(step.bindsResultTo.map(_.scenarioName), Some("grid"))

  test("a query result name joins the one binding namespace the duplicate check reads"):
    assertEquals(ScenarioValidation.bindingNames(asking.steps), Vector("cliente", "ana", "grid"))

  test("a query step creates no entity, so it never enters the same-type conflict check"):
    assertEquals(ScenarioValidation.conflictingBindingTypes(asking.steps), Nil)

  test("a name bound by a query and then by a registration is refused before the run starts"):
    val clashing = Vector(
      ScenarioStep.Query(
        Anonymous,
        QueryName("OpenSlotsQuery"),
        Json.obj(),
        ExpectedOutcome.Succeeds,
        Some(ResultBinding.raw("x"))
      ),
      ScenarioStep.Register("a@x.com", "x")
    )
    assertEquals(ScenarioValidation.duplicateBindingNames(clashing), List("x"))

  // --- the trace's query accessors -------------------------------------------

  private val answeredArgs = Json.obj("professionalId" -> Json.fromString("p-1"))

  private val answered = StepRecord.Queried(
    2,
    QueryName("OpenSlotsQuery"),
    Anonymous,
    answeredArgs,
    QueryOutcomeRecord.Answered(Json.arr(Json.fromInt(1)))
  )

  private val refused = StepRecord.Queried(
    5,
    QueryName("BookingByCodeQuery"),
    ActingAs("cliente"),
    Json.obj(),
    QueryOutcomeRecord.Refused(
      List(
        marcel.core.OperationError.Permission("REQUIRES_LOGIN", TestMessages.text("Sign in."))
      )
    )
  )

  private val mixedTrace = Trace(List(answered, refused))

  test("queryResults reports the queries the app answered, with their args and result"):
    assertEquals(
      mixedTrace.queryResults,
      List(
        RecordedQueryResult(2, QueryName("OpenSlotsQuery"), answeredArgs, Json.arr(Json.fromInt(1)))
      )
    )

  test("queryRejections reports the refusals, with the codes the app gave"):
    assertEquals(
      mixedTrace.queryRejections.map(rejection =>
        (rejection.queryName, rejection.errors.map(_.code))
      ),
      List((QueryName("BookingByCodeQuery"), List("REQUIRES_LOGIN")))
    )

  test("a run with no query step has neither results nor rejections"):
    assertEquals(Trace(Nil).queryResults, Nil)
    assertEquals(Trace(Nil).queryRejections, Nil)

  test("StepDescription names both query step kinds by their wire name"):
    assertEquals(StepDescription.of(onlyQuery(asking)), ".query OpenSlotsQuery")
    assertEquals(
      StepDescription.of(
        ScenarioStep.QueryWith(
          Anonymous,
          QueryName("X"),
          _ => Json.obj(),
          ExpectedOutcome.Succeeds,
          None
        )
      ),
      ".queryWith X"
    )
