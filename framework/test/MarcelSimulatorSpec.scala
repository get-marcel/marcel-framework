package marcel.simulator

import cats.data.NonEmptyList
import io.circe.Json
import marcel.core.{ClientReqId, CommandName, EntityDef, EntityName, OperationError, RefTo, TxnId}
import marcel.policy.RowKey
import marcel.runtime.files.StoredFileSweep
import marcel.runtime.Runtime
import marcel.values.DomainPrimitiveFailure
import marcel.i18n.TestMessages

import java.time.Instant
import scala.concurrent.duration.DurationInt

/** End to end against a freshly booted salon app; only the clock, the app's ports and the event log
  * are the simulator's.
  */
class MarcelSimulatorSpec extends SalonScenarioSuite:

  test("a full scenario runs against the real app: refs are substituted and the wire invoke lands"):
    traceOf(
      seededSalon.expect("the salon is set up"): world =>
        assert(world.entityFor("ana").name == "Ana", "ana decodes to the created Professional")
        assert(world.entityFor("corte").name == "Corte", "corte decodes to the created Service")
        assert(
          world.entityFor("corte").professionalId.map(_.value) ==
            Some(world.value("ana").value),
          "the `ref(\"ana\")` sentinel really became Ana's minted ref"
        )
        assert(
          world.entityFor("slot").professionalId.value == world.value("ana").value,
          "the slot belongs to Ana"
        )
    ).map { trace =>
      val creations = trace.steps.collect {
        case StepRecord.CommandRan(_, name, _, CommandOutcomeRecord.Accepted(created, _)) =>
          name.value -> created.keySet.map(_.value)
      }
      assertEquals(
        creations,
        List(
          "CreateProfessionalCommand" -> Set("professional"),
          "CreateServiceCommand" -> Set("service"),
          // Assign only patches an existing row — nothing is created.
          "AssignServiceCommand" -> Set.empty[String],
          "OpenWeekCommand" -> Set("slot")
        )
      )
      assertEquals(trace.rejections, Nil)
    }

  test("no sentinel survives into the app: the persisted row holds a real ref"):
    traceOf(seededSalon.expect("assigned"): world =>
      assert(
        !world.entityFor("corte").professionalId.exists(_.value.startsWith(ScenarioRef.prefix)),
        "an unsubstituted sentinel reached the runtime"
      )).map(trace => assert(trace.at("assigned").isDefined, "the expect step recorded its world"))

  test("registration binds a real user, and a bound actor acts as that user"):
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .expect("booked by the client"): world =>
          assert(
            world.entityFor("slot").bookedById.map(_.value) == Some(world.value("cliente").value),
            "the slot is stamped with the acting user's ref, not the owner's"
          )
          assert(world.entityFor("cliente").email.value == "cliente@x.com", "the User row is real")
    ).map { trace =>
      val registered = trace.steps.collect { case r: StepRecord.Registered => r.scenarioName }
      assertEquals(registered, List("owner", "cliente"))
    }

  test("Anonymous really is unauthenticated: an authenticated command refuses it"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .commandExpecting(
          Anonymous,
          CreateProfessionalCommand("Ana"),
          expecting = ExpectedOutcome.RejectedWith("REQUIRES_LOGIN")
        )
    ).map { trace =>
      assertEquals(
        trace.rejections.map(_.commandName.value),
        List("CreateProfessionalCommand")
      )
      assertEquals(trace.rejections.flatMap(_.errors.map(_.code)), List("REQUIRES_LOGIN"))
    }

  // --- expected outcomes ----------------------------------------------------

  test("an expected rejection passes, and the trace carries the code and the sentence"):
    traceOf(
      seededSalon
        // The slot opens 24h out; move to an hour before it and the minimum-notice rule bites.
        .advance(23.hours)
        .commandExpecting(
          "cliente",
          BookSlotCommand(ref("slot"), "cliente@x.com"),
          expecting = ExpectedOutcome.RejectedWith("MIN_TIME_BEFORE")
        )
        .expect("the slot is still free"): world =>
          assert(world.entityFor("slot").bookedById.isEmpty, "a refused command persisted nothing")
    ).map { trace =>
      assertEquals(
        trace.rejections.flatMap(_.errors),
        List(
          OperationError.Form(
            "MIN_TIME_BEFORE",
            TestMessages.text("Book at least two hours before the appointment.")
          ): OperationError
        )
      )
    }

  test("validate reads the scenario clock: refused inside the 15:00-16:00 shift, accepted after"):
    traceOf(
      seededSalon
        .advanceTo(Instant.parse("2026-01-01T15:30:00Z"))
        .commandExpecting(
          "owner",
          FileShiftReportCommand("still on shift"),
          expecting = ExpectedOutcome.RejectedWith("SHIFT_NOT_OVER")
        )
        .advanceTo(Instant.parse("2026-01-01T16:01:00Z"))
        .command("owner", FileShiftReportCommand("shift over"))
    ).map { trace =>
      assertEquals(trace.rejections.flatMap(_.errors.map(_.code)), List("SHIFT_NOT_OVER"))
      val acceptedCommands = trace.steps.collect {
        case StepRecord.CommandRan(_, name, _, _: CommandOutcomeRecord.Accepted) => name.value
      }
      assertEquals(acceptedCommands.lastOption, Some("FileShiftReportCommand"))
    }

  test("an unexpected rejection fails the scenario, naming the step, command and code"):
    failureOf(
      seededSalon
        .advance(23.hours)
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
    ).map { error =>
      assertEquals(
        error,
        SimulatorError.UnexpectedRejection(
          7,
          ".command BookSlotCommand",
          "BookSlotCommand",
          List(
            OperationError.Form(
              "MIN_TIME_BEFORE",
              TestMessages.text("Book at least two hours before the appointment.")
            )
          )
        )
      )
      assert(
        error.message.startsWith(
          "step 7 (.command BookSlotCommand): expected 'BookSlotCommand' to succeed, " +
            "but it was rejected with MIN_TIME_BEFORE."
        ),
        error.message
      )
      assert(
        error.message.contains("""expecting = RejectedWith("MIN_TIME_BEFORE")"""),
        error.message
      )
    }

  test("an expected rejection that never happens fails the scenario"):
    failureOf(
      seededSalon.commandExpecting(
        "cliente",
        BookSlotCommand(ref("slot"), "cliente@x.com"),
        expecting = ExpectedOutcome.RejectedWith("MIN_TIME_BEFORE")
      )
    ).map(error =>
      assertEquals(
        error,
        SimulatorError.ExpectedRejectionMissing(
          6,
          ".command BookSlotCommand",
          "BookSlotCommand",
          "MIN_TIME_BEFORE"
        )
      )
    )

  /** The `Rejected` twin of the test above: the step named no code, so neither does the error. */
  test("`Rejected` on a command the app allows fails the scenario, saying it was allowed"):
    failureOf(
      seededSalon.commandExpecting(
        "cliente",
        BookSlotCommand(ref("slot"), "cliente@x.com"),
        expecting = ExpectedOutcome.Rejected
      )
    ).map { error =>
      assertEquals(
        error,
        SimulatorError.ExpectedAnyRejectionMissing(
          6,
          ".command BookSlotCommand",
          "BookSlotCommand"
        )
      )
      assert(clue(error.message).contains("the app allowed it"))
    }

  test("a rejection under a different code fails the scenario, showing expected and actual"):
    failureOf(
      seededSalon.commandExpecting(
        "cliente",
        BookSlotCommand(ref("slot"), "cliente@x.com"),
        expecting = ExpectedOutcome.RejectedWith("SLOT_TAKEN")
      )
    ).map(error =>
      assertEquals(
        error,
        SimulatorError.ExpectedRejectionMissing(
          6,
          ".command BookSlotCommand",
          "BookSlotCommand",
          "SLOT_TAKEN"
        )
      )
    )

  // --- creates verification -------------------------------------------------

  test("a `creates` claim the step did not satisfy — nothing created — fails with the exact text"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "corte".as[Service])
    ).map { error =>
      assertEquals(
        error,
        SimulatorError.SingleCreationUnsatisfied(
          1,
          ".command CreateProfessionalCommand",
          "corte",
          "service",
          Nil
        )
      )
      assertEquals(
        error.message,
        "step 1 (.command CreateProfessionalCommand): `creates = \"corte\".as[...]` claims this " +
          "step creates exactly one 'service' entity, but it created none.\n" +
          "Either the command does not create a service, or the step that does is a later one — " +
          "move the binding there."
      )
    }

  test("a `creates` claim the step over-satisfied — two created — fails, listing the refs"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", OpenWeekCommand(ref("ana"), 2), creates = "slot".as[Slot])
    ).map { error =>
      error match
        case unsatisfied: SimulatorError.SingleCreationUnsatisfied =>
          assertEquals(unsatisfied.stepIndex, 2)
          assertEquals(unsatisfied.scenarioName, "slot")
          assertEquals(unsatisfied.entityTypeName, "slot")
          assertEquals(unsatisfied.createdRefs.size, 2)
          assert(
            unsatisfied.message.contains(
              "claims this step creates exactly one 'slot' entity, but it created 2 ("
            ),
            unsatisfied.message
          )
          assert(
            unsatisfied.message.contains(
              """Bind them all under one name with `creates = "slot".asAllOf[...]`"""
            ),
            unsatisfied.message
          )
        case other => fail(s"expected a creates failure, got $other")
    }

  test("`asAllOf` binds every created entity, in creation order, decoded"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", OpenWeekCommand(ref("ana"), 3), creates = "slots".asAllOf[Slot])
        .expect("three slots, a day apart, in order"): world =>
          val slots = world.entitiesFor("slots")
          assert(slots.size == 3, s"expected 3 slots, got ${slots.size}")
          assert(
            slots.map(_.startsAt) == List(1L, 2L, 3L).map(days =>
              Instant.parse("2026-01-01T09:00:00Z").plusSeconds(days * 24L * 60L * 60L)
            ),
            s"slots are not in creation order: ${slots.map(_.startsAt)}"
          )
          assert(
            world.value("slots").map(_.value) == slots.map(_.id.value),
            "value and entitiesFor disagree on order"
          )
    ).map(trace => assertEquals(trace.createdRefs[Slot].size, 3))

  // --- time and the async side ---------------------------------------------

  test("advance + fireDue: the timer fires, the effect delivers, the reminder row lands"):
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .advance(23.hours)
        .fireDue(creates = "reminder".as[Reminder])
        .expect("the reminder was recorded against the booked slot"): world =>
          assert(
            world.entityFor("reminder").slotId.value == world.value("slot").value,
            "the reminder points at the slot the timer fired for"
          )
          assert(world.entityFor("reminder").sentTo == "cliente@x.com", "wrong recipient recorded")
    ).map { trace =>
      assertEquals(reminderRecipients(trace), List("cliente@x.com"))
      assertEquals(
        trace.firedJobs.map(_.jobType),
        List("__marcel.TemporalRuleExecution", "__marcel.EffectExecution")
      )
      // Not `nonEmpty`: every job satisfies that through its own lifecycle events alone.
      val requestedEffects = trace.firedJobs.flatMap(_.producedEvents).collect {
        case requested: marcel.core.Event.EffectRequested => requested.effectType
      }
      assertEquals(requestedEffects, List("SlotReminderRequested"))
      assertEquals(trace.createdRefs[Reminder].size, 1)
    }

  test("a timer fires and settles when the clock stands between two milliseconds"):
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .advance(23.hours + 500.microseconds)
        .fireDue(creates = "reminder".as[Reminder])
    ).map { trace =>
      assertEquals(reminderRecipients(trace), List("cliente@x.com"))
      assertEquals(
        trace.firedJobs.map(_.jobType),
        List("__marcel.TemporalRuleExecution", "__marcel.EffectExecution")
      )
    }

  test("a booking made inside the reminder window still fires: AlreadyPast.FireNow is honoured"):
    traceOf(
      seededSalon
        // The slot opens 24h out with a 3h reminder lead, so booking 21h30 in arms an already-due
        // timer.
        .advance(21.hours + 30.minutes)
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .fireDue(creates = "reminder".as[Reminder])
        .expect("the late reminder was still recorded"): world =>
          assert(world.entityFor("reminder").sentTo == "cliente@x.com", "wrong recipient recorded")
    ).map { trace =>
      assertEquals(reminderRecipients(trace), List("cliente@x.com"))
      assertEquals(
        trace.firedJobs.map(_.jobType),
        List("__marcel.TemporalRuleExecution", "__marcel.EffectExecution")
      )
    }

  test("a job armed after an earlier fireDue is still found: the ready index is rebuilt per step"):
    // Regression: without a per-step index rebuild, the second fireDue sees the first one's stale
    // snapshot and reports quiescence having run nothing.
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .advance(21.hours + 30.minutes)
        .fireDue(creates = "firstReminder".as[Reminder])
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "secondSlot".as[Slot])
        .command("cliente", BookSlotCommand(ref("secondSlot"), "outro@x.com"))
        .advance(21.hours + 30.minutes)
        .fireDue(creates = "secondReminder".as[Reminder])
        .expect("both reminders exist, one per booking"): world =>
          assert(
            world.entityFor("firstReminder").sentTo == "cliente@x.com",
            "the first reminder went to the first booking"
          )
          assert(
            world.entityFor("secondReminder").sentTo == "outro@x.com",
            "the second fireDue found the job armed after the first one"
          )
    ).map { trace =>
      assertEquals(reminderRecipients(trace), List("cliente@x.com", "outro@x.com"))
      assertEquals(
        trace.firedJobs.map(_.jobType),
        List(
          "__marcel.TemporalRuleExecution",
          "__marcel.EffectExecution",
          "__marcel.TemporalRuleExecution",
          "__marcel.EffectExecution"
        )
      )
      assertEquals(trace.firedJobs.map(_.jobId).distinct.size, 4)
    }

  test("a timer whose condition never held does not fire, and sends nothing"):
    traceOf(
      seededSalon.advance(23.hours).fireDue()
    ).map { trace =>
      assertEquals(reminderRecipients(trace), Nil)
      assertEquals(trace.firedJobs, Nil)
    }

  test("advance moves the app's own clock, not just the worker's"):
    traceOf(
      seededSalon
        .advance(23.hours)
        // OpenWeek stamps `startsAt` from the app's clock: 24h past the NEW now.
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "later".as[Slot])
        .expect("the second slot is dated from the advanced clock"): world =>
          assert(
            world.entityFor("later").startsAt == Instant
              .parse("2026-01-01T09:00:00Z")
              .plusSeconds(23L * 3600L + 24L * 3600L),
            s"clock did not move: ${world.entityFor("later").startsAt}"
          )
    ).map { trace =>
      assertEquals(
        trace.steps.collect { case advanced: StepRecord.ClockAdvanced => advanced.landedAt },
        List(Instant.parse("2026-01-02T08:00:00Z"))
      )
    }

  test("drainEffects runs only effect jobs, so a due timer stays unfired"):
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .advance(23.hours)
        .drainEffects()
    ).map { trace =>
      assertEquals(
        reminderRecipients(trace),
        Nil,
        "the timer has not run, so no effect exists to deliver"
      )
      assertEquals(trace.firedJobs, Nil)
    }

  // --- refusals the typed layer cannot prevent ------------------------------

  test("a rejection carrying an extra code fails an exact `expecting`, showing both lists"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .commandExpecting(
          Anonymous,
          CreateProfessionalCommand("Ana"),
          expecting = ExpectedOutcome.RejectedWith("SOMETHING_ELSE")
        )
    ).map { error =>
      error match
        case mismatch: SimulatorError.RejectionCodeMismatch =>
          assertEquals(mismatch.expectedErrorCode, "SOMETHING_ELSE")
          assertEquals(mismatch.errors.map(_.code), List("REQUIRES_LOGIN"))
        case other => fail(s"expected a code mismatch, got $other")
      assert(
        error.message.contains(
          "rejected with SOMETHING_ELSE, but it was rejected with REQUIRES_LOGIN"
        ),
        error.message
      )
    }

  test("two `.expect` steps sharing a label are refused before anything runs"):
    failureOf(
      seededSalon
        .expect("the salon is set up")(_ => ())
        .expect("the salon is set up")(_ => ())
    ).map { error =>
      assertEquals(
        error,
        SimulatorError.DuplicateExpectLabels(NonEmptyList.of("the salon is set up"))
      )
      assert(error.message.contains("`trace.at(label)` reads one world per label"), error.message)
    }

  test("a scenario that binds one name twice is refused before anything runs"):
    val rebound = ScenarioFixtures.withOwner
      .pipe(ScenarioFixtures.seedSalon)
      .pipe(ScenarioFixtures.rebindsAna)
    failureOf(rebound).map { error =>
      assertEquals(error, SimulatorError.DuplicateBindingNames(NonEmptyList.of("ana")))
      assert(error.message.contains("binds ana more than once"), error.message)
    }

  test("an unresolved `ref` sentinel is a loud failure that names the step and the name"):
    // Unreachable through the typed surface, so the step list is built the dynamic layer's way.
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Register("dono@x.com", "owner"),
          ScenarioStep.Command(
            ActingAs("owner"),
            CommandName("AssignServiceCommand"),
            Json.obj(
              "professionalId" -> Json.fromString(ScenarioRef.sentinel("ana")),
              "serviceId" -> Json.fromString(ScenarioRef.sentinel("corte"))
            ),
            ExpectedOutcome.Succeeds,
            Nil
          )
        )
      )
    failureOf(dynamic).map { error =>
      assertEquals(
        error,
        SimulatorError.UnresolvedScenarioRef(
          1,
          ".command AssignServiceCommand",
          NonEmptyList.of("ana", "corte"),
          List("owner"),
          Nil
        )
      )
      assertEquals(
        error.message,
        "step 1 (.command AssignServiceCommand): 'ana', 'corte' were referenced with `ref(...)` " +
          "but no earlier step bound them.\n" +
          "  bound at this point: owner\n" +
          "  unresolved in the payload: \"$scenario-ref:ana\", \"$scenario-ref:corte\"\n" +
          "An unresolved sentinel would reach the app as a literal string, so the step is " +
          "refused instead of invoked."
      )
    }

  test("acting as a name no registration bound is refused with the name"):
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Command(
            ActingAs("ghost"),
            CommandName("CreateProfessionalCommand"),
            Json.obj("name" -> Json.fromString("Ana")),
            ExpectedOutcome.Succeeds,
            Nil
          )
        )
      )
    failureOf(dynamic).map(error =>
      assertEquals(
        error,
        SimulatorError.UnknownActor(0, ".command CreateProfessionalCommand", "ghost")
      )
    )

  test("a command the app does not declare is refused by name"):
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Command(
            Anonymous,
            CommandName("NopeCommand"),
            Json.obj(),
            ExpectedOutcome.Succeeds,
            Nil
          )
        )
      )
    failureOf(dynamic).map(error =>
      assertEquals(error, SimulatorError.UnknownCommand(0, ".command NopeCommand", "NopeCommand"))
    )

  test("a failing assertion fails the scenario at its label, carrying the assertion's message"):
    failureOf(
      seededSalon.expect("ana is called Bia"): world =>
        assert(world.entityFor("ana").name == "Bia", "ana should have been called Bia")
    ).map { error =>
      error match
        case failed: SimulatorError.ExpectationFailed =>
          assertEquals(failed.stepIndex, 6)
          assertEquals(failed.label, "ana is called Bia")
          assert(
            failed.failureMessage.contains("ana should have been called Bia"),
            failed.failureMessage
          )
        case other => fail(s"expected an assertion failure, got $other")
      assert(
        error.message.startsWith("""step 6 (.expect("ana is called Bia")): the assertion failed"""),
        error.message
      )
    }

  test("registering an address that is not an email is refused before the command runs"):
    failureOf(SalonApp.scenario.startingAt(t0).register("not-an-email", as = "owner")).map(error =>
      assertEquals(
        error,
        SimulatorError.InvalidEmail(
          0,
          """.register("not-an-email", as = "owner")""",
          "not-an-email",
          DomainPrimitiveFailure.InvalidEmail
        )
      )
    )

  test("registering the same address twice is refused with the app's own uniqueness code"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .register("dono@x.com", as = "outro")
    ).map { error =>
      error match
        case rejected: SimulatorError.RegistrationRejected =>
          assertEquals(rejected.stepIndex, 1)
          assertEquals(rejected.errors.map(_.code), List("UNIQUENESS_VIOLATION"))
        case other => fail(s"expected a registration refusal, got $other")
    }

  test("every run gets its own storage: the same scenario twice mints different refs"):
    for
      first <- traceOf(seededSalon)
      second <- traceOf(seededSalon)
    yield assertNotEquals(
      first.createdRefs[Professional],
      second.createdRefs[Professional],
      "two runs shared an event log"
    )

  test("re-running the same returned IO is a fresh execution: same instants, same pipeline"):
    // Regression: allocating the clock and the port fakes when the IO is CONSTRUCTED made the
    // second execution start an hour late and reuse the first execution's fakes.
    val execution = seededSalon
      .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
      .advance(23.hours)
      .fireDue(creates = "reminder".as[Reminder])
      .runOutcome()
    def unwrapped = execution.map(
      _.fold(error => fail(s"expected the scenario to pass, but:\n${error.message}"), identity)
    )
    for
      first <- unwrapped
      second <- unwrapped
    yield
      val landedAt = (trace: Trace) =>
        trace.steps.collect { case advanced: StepRecord.ClockAdvanced => advanced.landedAt }
      assertEquals(landedAt(second), landedAt(first))
      assertEquals(landedAt(second), List(t0.plusSeconds(23L * 3600L)))
      assertEquals(reminderRecipients(first), List("cliente@x.com"))
      assertEquals(reminderRecipients(second), List("cliente@x.com"))

/** The other half of the per-run isolation contract: a run must not reach the CANONICAL stores its
  * options name. A `dbPath` override alone does not give that — `s3EventLog` + `appId` would take
  * the live app's lease and ship the scenario's commits into its log, and an injected event store
  * bypasses `dbPath` entirely — so the simulator clears them, and these tests hand it options that
  * scream if any of them is used.
  */
class SimulatorStorageIsolationSpec extends SalonScenarioSuite:
  import cats.effect.IO
  import fs2.Stream
  import marcel.effects.{
    FileStorageBackend,
    FileStorageError,
    IdempotentWriteEffect,
    PortFailure,
    ReadEffect
  }
  import marcel.effects.FileStorageBackend.{WriteError, WriteMode}
  import marcel.boot.Secrets
  import marcel.core.{Event, EventId}
  import marcel.entity.StoredFileRef
  import marcel.runtime.db.{EntityTableRepo, EntityTables, TableReads}
  import marcel.runtime.store.{
    BucketLocation,
    EventStore,
    FlyMachineId,
    LoggedEvents,
    MachineAddress,
    Precondition,
    RetryDeadline,
    S3EventLog,
    S3EventLogConfig,
    S3Failure,
    S3Ops,
    Shipper
  }
  import marcel.server.SensitiveRedaction
  import org.http4s.MediaType
  import java.nio.file.Files

  private def reached(store: String): Nothing =
    fail(s"the scenario run reached $store")

  private object ForbiddenS3Ops extends S3Ops:
    def put(key: String, bytes: Array[Byte], pre: Precondition): IO[Either[S3Failure, String]] =
      reached("the canonical S3 event log")
    def get(key: String): IO[Either[S3Failure, Option[(Array[Byte], String)]]] =
      reached("the canonical S3 event log")
    def list(prefix: String): IO[List[String]] = reached("the canonical S3 event log")
    def deleteAll(keys: List[String]): IO[Unit] = reached("the canonical S3 event log")
    def location: IO[Either[S3Failure, BucketLocation]] = reached("the canonical S3 event log")
    def until(deadline: RetryDeadline): S3Ops = this

  private object ForbiddenEventStore extends EventStore:
    private[marcel] def readAdminPage(
        durableCursor: EventId,
        query: Runtime.OperatorEventLogQuery
    ) = IO.raiseError(new AssertionError("event store read is forbidden"))
    def readAll: IO[List[Event]] = reached("an injected event store")
    def append(events: List[Event]): IO[Option[(Long, Long)]] = reached("an injected event store")
    def eventsSince(cursor: EventId): IO[Option[List[Event]]] = reached("an injected event store")
    private[marcel] def readRecordHistory[E](
        entityDef: EntityDef[E],
        ref: RefTo[E],
        cursor: EventId
    ): IO[List[Event]] = reached("an injected event store")
    private[marcel] def readCommand(id: ClientReqId): IO[Option[List[Event]]] =
      reached("an injected event store")
    private[marcel] def commandIdsAfter(
        previous: Option[ClientReqId],
        limit: Int
    ): IO[List[ClientReqId]] = reached("an injected event store")
    private[marcel] def positionOf(cursor: EventId): IO[Option[Long]] =
      reached("an injected event store")
    private[marcel] def rowWrites(
        row: RowKey,
        afterSeq: Long,
        lastSeq: Long
    ): IO[List[Event]] = reached("an injected event store")
    private[marcel] def transactionsOf(ids: List[ClientReqId]): IO[Map[ClientReqId, TxnId]] =
      reached("an injected event store")
    private[marcel] def writesToDeleted(
        entity: EntityName,
        afterSeq: Long,
        limit: Int
    ): IO[List[(Long, Event)]] =
      reached("an injected event store")
    private[marcel] def eventCount: IO[Long] = reached("an injected event store")
    private[marcel] def readPage(afterSeq: Long, limit: Int): IO[List[(Long, Event)]] =
      reached("an injected event store")
    def replaceAfter(seq: Long, events: Stream[IO, Event]): IO[Unit] =
      reached("an injected event store")
    private[marcel] def entityTables(tables: EntityTables): EntityTableRepo =
      throw AssertionError("an injected event store is forbidden")
    private[marcel] def tableReads: TableReads =
      throw AssertionError("an injected event store is forbidden")

  private object ForbiddenShipper extends Shipper:
    def ship(logged: LoggedEvents): IO[Unit] =
      reached("the app's shipper")

  private object ForbiddenFileStorage extends FileStorageBackend:
    override private[marcel] def put_!(
        file: StoredFileRef,
        bytes: Array[Byte],
        contentType: Option[MediaType],
        mode: WriteMode
    )(using IdempotentWriteEffect): Either[PortFailure[WriteError], Unit] =
      reached("the app's file storage")
    def read_!(file: StoredFileRef)(using
        ReadEffect
    ): Either[PortFailure[FileStorageError], Array[Byte]] =
      reached("the app's file storage")
    override private[marcel] def delete_!(file: StoredFileRef)(using
        IdempotentWriteEffect
    ): Either[PortFailure[FileStorageBackend.CleanupError], Unit] =
      reached("the app's file storage")
    override private[marcel] def listUploads_!(using
        ReadEffect
    ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]] =
      reached("the app's file storage")
    def url(file: StoredFileRef): String = reached("the app's file storage")

  private val liveAppId = "0198a0a0-0000-7000-8000-0000000000ff"

  /** The salon app as a supervisor would hand it over in production. */
  private val productionEnriched: marcel.boot.RuntimeOptions[Unit, SalonCommandPorts, SalonPorts] =
    SalonApp.options
      .copy(
        appId = Some(liveAppId),
        s3EventLog = Some(S3EventLog.over(ForbiddenS3Ops)),
        s3LeaseConfig = Some(S3EventLogConfig()),
        machine = Some(MachineAddress(FlyMachineId("live"), "http://live")),
        shipperOverride = Some(ForbiddenShipper),
        eventStoreOverride = Some(ForbiddenEventStore),
        fileStorage = Some(ForbiddenFileStorage),
        storedFileSweep = Right(StoredFileSweep.Schedule.daily),
        secrets = Map("STRIPE_SECRET_KEY" -> "sk_live_hostkey"),
        // The host process's restart signal: a scenario's write failure must never complete it.
        fatalWriteSignal = Some(
          cats.effect.Deferred
            .in[cats.effect.SyncIO, cats.effect.IO, Throwable]
            .unsafeRunSync()
        ),
        startJobWorker = true,
        beforeShipQueueHandoff = ForbiddenTestHook,
        beforeShipQueueAdmission = ForbiddenTestHook,
        afterRawShipQueueAdmission = ForbiddenTestHook,
        afterShipQueueAdmission = ForbiddenTestHook,
        afterCommitAttempt = ForbiddenTestHook
      )

  /** A hook the lending app installed for its OWN test: if a scenario run were to fire it, the
    * scenario would be driving the host's test instead of its own app.
    */
  private val ForbiddenTestHook: cats.effect.IO[Unit] =
    cats.effect.IO.raiseError(new AssertionError("a scenario run fired the host's test hook"))

  /** The fields a throwaway boot must NOT inherit: every durable handle, the process-lifetime
    * signal, the host's secrets, and the lending app's runtime test hooks.
    */
  private val detachedFieldNames: Set[String] = Set(
    "dbPath",
    "s3EventLog",
    "s3LeaseConfig",
    "machine",
    "appId",
    "shipperOverride",
    "eventStoreOverride",
    "fileStorage",
    "storedFileSweep",
    "secrets",
    "fatalWriteSignal",
    "startJobWorker",
    "beforeShipQueueHandoff",
    "beforeShipQueueAdmission",
    "afterRawShipQueueAdmission",
    "afterShipQueueAdmission",
    "afterCommitAttempt"
  )

  test("detachedFromDurableStores clears every durable attachment, and leaves the app alone"):
    val logPath = Files.createTempFile("simulator-isolation-", ".db")
    val enriched = productionEnriched
    val isolated = enriched.detachedFromDurableStores(logPath)
    assertEquals(isolated.dbPath, logPath)
    assertEquals(isolated.s3EventLog, None)
    assertEquals(isolated.s3LeaseConfig, None)
    assertEquals(isolated.machine, None)
    assertEquals(isolated.appId, None)
    assertEquals(isolated.shipperOverride, None)
    assertEquals(isolated.eventStoreOverride, None)
    assertEquals(isolated.fileStorage, None)
    assertEquals(isolated.storedFileSweep, Left(StoredFileSweep.Disabled.Unscheduled))
    assertEquals(isolated.secrets, Map.empty)
    assertEquals(isolated.fatalWriteSignal, None)
    assertEquals(isolated.startJobWorker, false)
    // The app is the app: only the runtime's attachments move.
    assertEquals(isolated.entities, enriched.entities)
    assertEquals(isolated.handlers, enriched.handlers)
    assertEquals(isolated.effectHandlers, enriched.effectHandlers)
    val _ = Files.deleteIfExists(logPath)

  test("every RuntimeOptions field is either detached or carried through untouched"):
    // The tripwire the docstring's promise needs: a new durable handle or process hook added to
    // RuntimeOptions has to be classified HERE — and cleared there — or this fails.
    val logPath = Files.createTempFile("simulator-isolation-", ".db")
    val enriched = productionEnriched
    val isolated = enriched.detachedFromDurableStores(logPath)
    val fieldNames = enriched.productElementNames.toList
    assertEquals(
      fieldNames.size,
      55,
      "RuntimeOptions gained or lost a field: decide whether a throwaway boot must clear it " +
        "(add it to detachedFromDurableStores and to detachedFieldNames) or whether it is the " +
        "app's own, then update this count"
    )
    assertEquals(
      detachedFieldNames.diff(fieldNames.toSet),
      Set.empty[String],
      "detachedFieldNames names a field RuntimeOptions no longer has"
    )
    val changedFieldNames = fieldNames.zipWithIndex.collect {
      case (fieldName, index) if enriched.productElement(index) != isolated.productElement(index) =>
        fieldName
    }.toSet
    assertEquals(
      detachedFieldNames.diff(changedFieldNames),
      Set.empty[String],
      "a field classified as detached came through the copy unchanged"
    )
    assertEquals(
      changedFieldNames.diff(detachedFieldNames),
      Set.empty[String],
      "a field the app owns was changed by the throwaway copy"
    )
    val _ = Files.deleteIfExists(logPath)

  test("a whole scenario runs against production-enriched options without reaching any of them"):
    Scenario
      .ofOptions[SalonSchema](productionEnriched, SalonApp.portFakes)
      .pipe(seedSalon)
      .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
      .advance(23.hours)
      .fireDue(creates = "reminder".as[Reminder])
      .expect("the run stayed inside its own throwaway log")(world =>
        assert(world.entityFor("reminder").sentTo == "cliente@x.com", "wrong recipient")
      )
      .run()
      .map(trace => assertEquals(reminderRecipients(trace), List("cliente@x.com")))

  test("a run leaves the host process's secrets and redaction key exactly as it found them"):
    // Runtime.create installs BOTH process-globals from the options it boots with; the
    // simulator must hand the host's configuration back when the scenario ends.
    val hostSecretValue = "host-value"
    val probe = io.circe.Json.fromString("probe")
    for
      _ <- IO(Secrets.init(Map("HOST_KEY" -> hostSecretValue)))
      hostPlaceholder <- IO(SensitiveRedaction.redact(probe))
      _ <- traceOf(seededSalon)
      secretAfterRun <- IO(Secrets.get("HOST_KEY"))
      placeholderAfterRun <- IO(SensitiveRedaction.redact(probe))
    yield
      assertEquals(
        secretAfterRun,
        Some(hostSecretValue),
        "the scenario's Secrets.init clobbered the host registry"
      )
      assertEquals(
        placeholderAfterRun,
        hostPlaceholder,
        "the scenario's redaction key survived past its run"
      )
