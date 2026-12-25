package marcel.simulator

import cats.data.NonEmptyList
import io.circe.Json
import marcel.auth.RegisterUserCommand
import marcel.effects.{CommandPortRegistry, MovableClock}
import marcel.core.{CommandName, EntityName, QueryName}
import marcel.entity.User
import marcel.values.Email

import scala.concurrent.duration.{Duration, DurationInt}

/** Per-step-kind deep coverage, end to end against the salon app: every suite here exercises one
  * region of the simulator's behavior — the clock, the job/effect drains, the observation side, and
  * the run-time refusals a dynamically built scenario needs — with assertions on CONTENT (which
  * instant, which job, which code), never on "something happened". `MarcelSimulatorSpec.scala`
  * holds the original end-to-end pass.
  */

class SimulatorClockSpec extends SalonScenarioSuite:

  test("a negative advance is refused before anything runs, naming every offending step"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .advance((-1).hour)
        .advance(2.hours)
        .advance((-30).minutes)
    ).map { error =>
      assertEquals(
        error,
        SimulatorError.AdvanceIntoPast(
          NonEmptyList.of(
            BackwardsClockStep.ByDuration(1, (-1).hour),
            BackwardsClockStep.ByDuration(3, (-30).minutes)
          )
        )
      )
      assert(error.message.contains("step 1 moves the clock by "), error.message)
      assert(error.message.contains("step 3 moves the clock by "), error.message)
      assert(
        error.message.contains("refused instead of silently retreating the clock"),
        error.message
      )
    }

  test("advance(Duration.Zero) is a recorded no-op: the clock stays put and the app sees t0"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .advance(Duration.Zero)
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
        .expect("the slot is dated from the unmoved clock"): world =>
          assert(
            world.entityFor("slot").startsAt == t0.plusSeconds(24L * 3600L),
            s"a zero advance moved the clock: ${world.entityFor("slot").startsAt}"
          )
    ).map { trace =>
      assertEquals(
        trace.steps.collect { case advanced: StepRecord.ClockAdvanced =>
          (advanced.by, advanced.landedAt)
        },
        List((Duration.Zero, t0))
      )
    }

  test("advances accumulate: each later step sees the sum of every earlier advance"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .advance(1.hour)
        .advance(30.minutes)
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
        .expect("the slot is dated from the accumulated clock"): world =>
          assert(
            world.entityFor("slot").startsAt == t0.plusSeconds(90L * 60L + 24L * 3600L),
            s"advances did not accumulate: ${world.entityFor("slot").startsAt}"
          )
    ).map { trace =>
      assertEquals(
        trace.steps.collect { case advanced: StepRecord.ClockAdvanced => advanced.landedAt },
        List(t0.plusSeconds(3600L), t0.plusSeconds(5400L))
      )
    }

  test("a decade-long jump lands exactly, with no truncation, and the app dates from it"):
    val decade = 3650L * 24L * 3600L
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .advance(3650.days)
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
        .expect("the slot is dated a decade out"): world =>
          assert(
            world.entityFor("slot").startsAt == t0.plusSeconds(decade + 24L * 3600L),
            s"the decade jump drifted: ${world.entityFor("slot").startsAt}"
          )
    ).map { trace =>
      assertEquals(
        trace.steps.collect { case advanced: StepRecord.ClockAdvanced => advanced.landedAt },
        List(t0.plusSeconds(decade))
      )
    }

  test(
    "a job due exactly AT the post-advance instant fires: due is inclusive, one milli early is not"
  ):
    // The slot opens at t0+24h and its reminder is 3h ahead of that: due at exactly t0+21h.
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .advance(21.hours - 1.second)
        .fireDue()
        .advance(1.second)
        .fireDue(creates = "reminder".as[Reminder])
        .expect("the reminder exists only after the exact due instant"): world =>
          assert(world.entityFor("reminder").sentTo == "cliente@x.com", "wrong recipient")
    ).map { trace =>
      val firedByStep = trace.steps.collect { case StepRecord.JobsFired(index, _, fired) =>
        index -> fired.map(_.jobType)
      }
      assertEquals(
        firedByStep,
        List(
          8 -> Nil, // one second before the due instant: nothing to run
          10 -> List("__marcel.TemporalRuleExecution", "__marcel.EffectExecution")
        )
      )
      assertEquals(reminderRecipients(trace), List("cliente@x.com"))
    }

class SimulatorJobsSpec extends SalonScenarioSuite:

  private val ShortJobTickBudget: Int = 20

  test("a fireDue FIRST step, against an app that has appended nothing, quiesces on zero jobs"):
    // The runtime snapshots the start of the log as an empty cursor, which is a sentinel and not
    // an event id. Reading it as a lost cursor would make an empty first drain a raised failure.
    traceOf(SalonApp.scenario.startingAt(t0).fireDue()).map { trace =>
      assertEquals(trace.firedJobs, Nil)
      assertEquals(
        trace.steps.collect { case fired: StepRecord.JobsFired => fired.stepIndex },
        List(0)
      )
    }

  test("a drainEffects FIRST step on an empty app quiesces the same way"):
    traceOf(SalonApp.scenario.startingAt(t0).drainEffects()).map { trace =>
      assertEquals(trace.firedJobs, Nil)
      assertEquals(
        trace.steps.collect { case drained: StepRecord.EffectsDrained => drained.stepIndex },
        List(0)
      )
    }

  test("an empty first drain still leaves the log readable: a later step binds what it created"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .fireDue()
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .fireDue()
        .expect("the professional created after the empty drain is bound"): world =>
          assert(world.entityFor("ana").name == "Ana", "the binding after an empty drain broke")
    ).map(trace => assertEquals(trace.firedJobs, Nil))

  test("a second fireDue after the rule already fired runs nothing: a timer fires exactly once"):
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .advance(23.hours)
        .fireDue(creates = "reminder".as[Reminder])
        .fireDue()
    ).map { trace =>
      val firedByStep = trace.steps.collect { case StepRecord.JobsFired(index, _, fired) =>
        index -> fired.map(_.jobType)
      }
      assertEquals(
        firedByStep,
        List(
          8 -> List("__marcel.TemporalRuleExecution", "__marcel.EffectExecution"),
          9 -> Nil // the rule fired once; a second drain finds a quiet queue, not a rerun
        )
      )
      assertEquals(reminderRecipients(trace), List("cliente@x.com"))
    }

  test("a fired job that arms another timer is drained to quiescence inside ONE fireDue step"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", StartChainCommand(3), creates = "firstLetter".as[ChainLetter])
        .fireDue(creates = "laterLetters".asAllOf[ChainLetter])
        .expect("the cascade produced generations 2 and 3, in order"): world =>
          assert(
            world.entitiesFor("laterLetters").map(_.generation) == List(2, 3),
            s"cascade generations: ${world.entitiesFor("laterLetters").map(_.generation)}"
          )
          assert(world.entityFor("firstLetter").generation == 1, "the seed letter is generation 1")
    ).map { trace =>
      // Three rule firings in one step: the seed's, then one per job-created row — each armed by
      // the PREVIOUS job, which is exactly what tick-until-quiescent has to keep seeing.
      assertEquals(
        trace.firedJobs.map(_.jobType),
        List.fill(3)("__marcel.TemporalRuleExecution")
      )
      assertEquals(trace.firedJobs.map(_.jobId).distinct.size, 3)
      assertEquals(trace.createdRefs[ChainLetter].size, 3)
    }

  test("AlreadyPast.Skip: a timer already past at the row's creation is never armed"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", LaunchPromoCommand("Relampago", -3600), creates = "promo".as[Promo])
        .advance(2.hours)
        .fireDue()
        .expect("the already-over promo never expires 'again'"): world =>
          assert(!world.entityFor("promo").isExpired, "a Skip timer fired")
    ).map(trace => assertEquals(trace.firedJobs, Nil))

  test(
    "the same Skip rule fires when the expiry was still ahead at creation — and the world sees the job's update"
  ):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", LaunchPromoCommand("Semana", 3600), creates = "promo".as[Promo])
        .advance(2.hours)
        .fireDue()
        .expect("the promo expired through the fired timer"): world =>
          // The binding was made at creation (isExpired = false); the assertion reads the CURRENT
          // row, after the JOB's update — never a creation-time snapshot.
          assert(world.entityFor("promo").isExpired, "the armed timer never fired")
    ).map(trace =>
      assertEquals(trace.firedJobs.map(_.jobType), List("__marcel.TemporalRuleExecution"))
    )

  test(
    "a timer at the row's own creation instant is armed under Skip, and due with no advance at all"
  ):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", LaunchPromoCommand("Agora", 0), creates = "promo".as[Promo])
        .fireDue()
        .expect("expiring at the creation instant counts as armable and due"): world =>
          assert(world.entityFor("promo").isExpired, "the boundary timer never fired")
    ).map(trace =>
      assertEquals(trace.firedJobs.map(_.jobType), List("__marcel.TemporalRuleExecution"))
    )

  test("a fireDue `creates` claim nothing satisfied fails naming the .fireDue step"):
    failureOf(seededSalon.fireDue(creates = "reminder".as[Reminder])).map { error =>
      assertEquals(
        error,
        SimulatorError.SingleCreationUnsatisfied(6, ".fireDue", "reminder", "reminder", Nil)
      )
      assert(error.message.startsWith("step 6 (.fireDue):"), error.message)
    }

  test("a drainEffects `creates` claim nothing satisfied fails naming the .drainEffects step"):
    failureOf(seededSalon.drainEffects(creates = "reminder".as[Reminder])).map(error =>
      assertEquals(
        error,
        SimulatorError.SingleCreationUnsatisfied(6, ".drainEffects", "reminder", "reminder", Nil)
      )
    )

  test(
    "drainEffects delivers a command-requested effect: the row is bound, the request is in the trace"
  ):
    traceOf(
      seededSalon
        .command("owner", RequestReminderCommand(ref("slot"), "vip@x.com"))
        .drainEffects(creates = "reminder".as[Reminder])
        .expect("the effect's entity points at the slot and carries the recipient"): world =>
          assert(world.entityFor("reminder").sentTo == "vip@x.com", "wrong recipient recorded")
          assert(
            world.entityFor("reminder").slotId.value == world.value("slot").value,
            "the reminder does not point at the requested slot"
          )
    ).map { trace =>
      assertEquals(reminderRecipients(trace), List("vip@x.com"))
      // Only the effect carrier ran — no temporal rule was due, and drainEffects must not run one.
      assertEquals(trace.firedJobs.map(_.jobType), List("__marcel.EffectExecution"))
    }

  test("a cascade of exactly the budget is not refused: the last job runs and the step quiesces"):
    // Refusing on the count alone, before asking what is due, fails this step.
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command(
          "owner",
          StartChainCommand(ShortJobTickBudget),
          creates = "seed".as[ChainLetter]
        )
        .fireDue(creates = "cascade".asAllOf[ChainLetter])
        .expect("the cascade ran to its last generation"): world =>
          assert(
            world.entitiesFor("cascade").map(_.generation).lastOption ==
              Some(ShortJobTickBudget),
            "the last generation of the chain was never created"
          ),
      jobTickBudget = ShortJobTickBudget
    ).map(trace => assertEquals(trace.firedJobs.size, ShortJobTickBudget))

  test("a cascade that never quiesces is refused at the job budget, naming it and the instant"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        // Every fired timer arms the next, so due work outlasts the budget.
        .command("owner", StartChainCommand(5000), creates = "seed".as[ChainLetter])
        .fireDue(),
      jobTickBudget = ShortJobTickBudget
    ).map { error =>
      error match
        case neverQuiesced: SimulatorError.JobsNeverQuiesced =>
          assertEquals(neverQuiesced.stepIndex, 2)
          assertEquals(neverQuiesced.stepDescription, ".fireDue")
          assertEquals(neverQuiesced.firedJobBudget, ShortJobTickBudget)
          assertEquals(neverQuiesced.atInstant, t0.toString)
        case other => fail(s"expected the budget refusal, got $other")
      assert(
        error.message.contains(s"still finding due work after running $ShortJobTickBudget jobs"),
        error.message
      )
    }

  test(
    "an effect whose success events the writer refuses fails the step, naming attempt and reason"
  ):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", IssueVoucherCommand("SAVE10", 3600), creates = "voucher".as[Voucher])
        .advance(2.hours)
        .fireDue()
    ).map { error =>
      error match
        case rejected: SimulatorError.EffectCompletionRejected =>
          assertEquals(rejected.stepIndex, 3)
          assertEquals(rejected.stepDescription, ".fireDue")
          assertEquals(rejected.rejections.toList.map(_.attemptNumber), List(1))
          assert(
            rejected.rejections.head.reason.contains("ASYNC_WRITE_SCOPE_DENIED"),
            rejected.rejections.head.reason
          )
          assert(rejected.rejections.head.trackedEffectId.nonEmpty, "no tracked effect id")
        case other => fail(s"expected an effect completion rejection, got $other")
      assert(
        error.message.contains(
          "an effect delivered, but the events its handler returned on success were refused"
        ),
        error.message
      )
      assert(error.message.contains("`AsyncWriteScope` upstream"), error.message)
    }

class SimulatorClockThreadingSpec extends SalonScenarioSuite:

  private val clocklessOptions = SalonApp.options.copy(
    commandPorts = CommandPortRegistry(()),
    handlers = Nil,
    queries = Nil,
    webhooks = Nil
  )

  test("an app whose command ports declare no clock port is refused before it boots"):
    Scenario
      .ofOptions[Any](clocklessOptions, SalonApp.portFakes)
      .startingAt(t0)
      .register("dono@x.com", as = "owner")
      .runOutcome()
      .map { outcome =>
        assertEquals(outcome.swap.toOption, Some(SimulatorError.ClockNotThreaded))
        assert(
          SimulatorError.ClockNotThreaded.message.contains("does not read the simulator's clock"),
          SimulatorError.ClockNotThreaded.message
        )
      }

  test("the threading check reads the app's own clock port over the substituted registry"):
    val clock = new MovableClock(t0)
    val threaded =
      SalonApp.options.copy(commandPorts = CommandPortRegistry(SalonCommandPorts(clock = clock)))
    assert(MarcelSimulator.isTransactionClockThreaded(threaded, clock))
    assert(!MarcelSimulator.isTransactionClockThreaded(clocklessOptions, clock))
    assert(!MarcelSimulator.isTransactionClockThreaded(threaded, new MovableClock(t0)))
    assert(
      !MarcelSimulator.isTransactionClockThreaded(SalonApp.options, clock),
      "the unsubstituted app reads its own SystemClock"
    )

class SimulatorFailedJobSpec extends SalonScenarioSuite:

  test("a `.drainEffects()` whose handler refuses fails the step instead of reporting quiescence"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", RequestRefusedDeliveryCommand("nightly digest"))
        .drainEffects()
    ).map { error =>
      error match
        case failed: SimulatorError.JobsFailed =>
          assertEquals(failed.stepIndex, 2)
          assertEquals(failed.failures.toList.map(_.jobType), List("__marcel.EffectExecution"))
          assert(
            failed.failures.head.error.contains("the provider refused: nightly digest"),
            failed.failures.head.error
          )
          assert(failed.failures.head.retryAt.isDefined, "a retryable failure schedules a retry")
        case other => fail(s"expected the failed job to be reported, got $other")
      assert(error.message.contains("a job the step fired failed"), error.message)
      assert(error.message.contains("leaves the work undone"), error.message)
    }

  test("a failed execution job fails the step even when its retry succeeds within it"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", RequestFlakyDeliveryCommand("nightly digest"))
        .drainEffects()
    ).map {
      case failed: SimulatorError.JobsFailed =>
        assertEquals(
          failed.failures.toList.map(failure => (failure.jobType, failure.error)),
          List(("__marcel.EffectExecution", "the provider was busy: nightly digest"))
        )
      case other => fail(s"expected the first attempt's failure to fail the step, got $other")
    }

  test("a `.drainEffects()` whose lookup finds the handed-off call delivered passes"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", RequestUncertainDeliveryCommand("delivered"))
        .drainEffects()
    ).map { trace =>
      assertEquals(
        trace.firedJobs.map(_.jobType),
        List("__marcel.EffectExecution", "__marcel.EffectReconciliation")
      )
    }

  test("a `.drainEffects()` whose lookup finds the call failed fails the step"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", RequestUncertainDeliveryCommand("lost"))
        .drainEffects()
    ).map {
      case failed: SimulatorError.JobsFailed =>
        assertEquals(
          failed.failures.toList.map(failure => (failure.jobType, failure.error, failure.retryAt)),
          List(("__marcel.EffectReconciliation", "Refused(the provider lost it)", None))
        )
      case other => fail(s"expected the found failure to fail the step, got $other")
    }

  test("a lookup with no answer yet stays pending until its policy parks the effect"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", RequestUncertainDeliveryCommand("pending"))
        .drainEffects()
        .advance(1.minute)
        .fireDue()
    ).map {
      case failed: SimulatorError.JobsFailed =>
        assertEquals(failed.stepIndex, 4)
        assertEquals(
          failed.failures.toList.map(failure => (failure.jobType, failure.error, failure.retryAt)),
          List(
            (
              "__marcel.EffectReconciliation",
              "automatic reconciliation gave up: the provider had no answer by the last lookup",
              None
            )
          )
        )
      case other => fail(s"expected the park to fail the later step, got $other")
    }

  test("a job step whose jobs all succeed still passes"):
    traceOf(
      seededSalon
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .advance(23.hours)
        .fireDue()
        .drainEffects()
    ).map { trace =>
      assertEquals(
        trace.firedJobs.map(_.outcome).distinct,
        List(FiredJobOutcome.Succeeded)
      )
      assertEquals(reminderRecipients(trace), List("cliente@x.com"))
    }

class SimulatorEphemeralSpec extends SalonScenarioSuite:

  test("a job step sees ephemeral-entity creations, exactly as a command step does"):
    // Regression: verifying a job step's `creates` from the durable store missed ephemeral
    // entities entirely — their events never reach the log, only the in-memory commits.
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", LightBeaconCommand(3600), creates = "beacon".as[Beacon])
        .advance(2.hours)
        .fireDue(creates = "flash".as[Flash])
        .expect("the ephemeral flash points at its beacon"): world =>
          assert(
            world.entityFor("flash").beaconId.value == world.value("beacon").value,
            "the flash does not point at the beacon that armed it"
          )
    ).map { trace =>
      assertEquals(trace.firedJobs.map(_.jobType), List("__marcel.TemporalRuleExecution"))
      assertEquals(trace.createdRefs[Flash].size, 1)
    }

class SimulatorCronSpec extends SalonScenarioSuite:

  test("a boot-armed cron is due on the SCENARIO clock, not the host wall clock"):
    // Regression: `reconcileAppCrons` armed the first run from `IO.realTime`, so a scenario
    // starting in the past never saw its crons fire (and one starting in the future saw every
    // cron due immediately).
    SalonApp.scenarioWithDigestCron
      .startingAt(t0)
      .advance(1.hour)
      .fireDue() // interval is 2h: one hour in, the cron must NOT be due yet
      .advance(90.minutes)
      .fireDue(creates = "digest".as[Digest])
      .expect("the digest row the cron created")(world =>
        assert(world.entityFor("digest").title == "daily digest", "wrong digest row")
      )
      .run()
      .map { trace =>
        val firedByStep = trace.steps.collect { case StepRecord.JobsFired(index, _, fired) =>
          index -> fired.map(_.jobType)
        }
        assertEquals(firedByStep, List(1 -> Nil, 3 -> List("__marcel.CronExecution")))
      }

class SimulatorWorldSpec extends SalonScenarioSuite:

  test("a name bound to a User by a command step's `creates` acts like a registered one"):
    // The framework's own RegisterUserCommand is an ordinary command to the DSL; binding the
    // user it creates must yield an actor — there is no separate registered-actors map to miss.
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .command(
          Anonymous,
          RegisterUserCommand(Email.unsafe("bob@x.com"), hashedPassword = "never-verified"),
          creates = "bob".as[User]
        )
        .command("bob", CreateProfessionalCommand("Zed"), creates = "zed".as[Professional])
        .expect("bob acted as the user his registration created"): world =>
          assert(world.entityFor("zed").name == "Zed", "the bound user could not act")
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("two errors sharing ONE code still fail an exact single-error expecting, listing both"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .commandExpecting(
          "owner",
          RenameSalonCommand("", ""),
          expecting = ExpectedOutcome.RejectedWith("EMPTY_NAME")
        )
    ).map { error =>
      error match
        case mismatch: SimulatorError.RejectionCodeMismatch =>
          assertEquals(mismatch.expectedErrorCode, "EMPTY_NAME")
          assertEquals(mismatch.errors.map(_.code), List("EMPTY_NAME", "EMPTY_NAME"))
        case other => fail(s"expected a code mismatch, got $other")
      assert(error.message.contains("The salon needs a public name."), error.message)
      assert(error.message.contains("The salon needs a legal name."), error.message)
    }

  test("a tuple `creates` binds both entities one step created, and the forward reference holds"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command(
          "owner",
          CreateStaffedServiceCommand("Bia", "Escova", 45),
          creates = ("bia".as[Professional], "escova".as[Service])
        )
        .expect("both names resolve, and the service points at the professional"): world =>
          assert(world.entityFor("bia").name == "Bia", "bia decodes to the created Professional")
          assert(world.entityFor("escova").minutes == 45, "escova decodes to the created Service")
          assert(
            world.entityFor("escova").professionalId.map(_.value) ==
              Some(world.value("bia").value),
            "the forward reference minted inside one command did not survive"
          )
    ).map { trace =>
      val created = trace.steps.collectFirst {
        case StepRecord.CommandRan(_, _, _, CommandOutcomeRecord.Accepted(byEntity, _)) =>
          byEntity.keySet
      }
      assertEquals(created.map(_.map(_.value)), Some(Set("professional", "service")))
    }

  test("`asAllOf` on a step that created none binds the empty collective, and reads back empty"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", OpenWeekCommand(ref("ana"), 0), creates = "slots".asAllOf[Slot])
        .expect("an empty week is an empty collective, not a refusal"): world =>
          assert(world.entitiesFor("slots") == Nil, "entitiesFor of an empty collective")
          assert(world.value("slots") == Nil, "value of an empty collective")
    ).map(trace => assertEquals(trace.createdRefs[Slot], Nil))

  test("`ref` sentinels inside nested objects and arrays reach the app substituted"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", CreateServiceCommand("Corte", 30), creates = "corte".as[Service])
        .command("owner", CreateServiceCommand("Escova", 45), creates = "escova".as[Service])
        .command(
          "owner",
          AssignServicesCommand(
            ServiceAssignment(ref("ana"), List(ref("corte"), ref("escova")))
          )
        )
        .expect("every service in the array was patched with the nested professional ref"): world =>
          assert(
            world.entityFor("corte").professionalId.map(_.value) ==
              Some(world.value("ana").value),
            "the ref inside the array's first element did not substitute"
          )
          assert(
            world.entityFor("escova").professionalId.map(_.value) ==
              Some(world.value("ana").value),
            "the ref inside the array's second element did not substitute"
          )
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("two expect points see the world as of their own step, not a shared snapshot"):
    traceOf(
      seededSalon
        // `.capture` names the BEFORE state, in memory, at the type the lambda returned — so the
        // second expectation can compare against it without a cast.
        .capture("slotsBefore")(world => world.db.slots.all)
        .expect("before the booking"): world =>
          assert(world.entityFor("slot").bookedById.isEmpty, "the slot started out booked")
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .expect("after the booking"): world =>
          assert(world.entityFor("slot").bookedById.isDefined, "the booking is not visible")
          assert(
            world.value("slotsBefore").count(_.bookedById.isDefined) == 0,
            "the captured before-state moved with the world"
          )
          assert(
            world.db.slots.all.count(_.bookedById.isDefined) ==
              world.value("slotsBefore").count(_.bookedById.isDefined) + 1,
            "exactly one slot should have been booked since the capture"
          )
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("a deleted entity still answers its ref, and the trace still records the binding"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", RemoveProfessionalCommand(ref("ana")))
        .expect("the ref outlives the row"): world =>
          assert(world.value("ana").value.nonEmpty, "the ref stopped answering after the delete")
          assert(
            !world.value("ana").value.startsWith(ScenarioRef.prefix),
            "the value answered a sentinel, not a minted ref"
          )
    ).map { trace =>
      val anaRef = trace.createdRefs[Professional] match
        case ref :: Nil => ref.toRef
        case other => fail(s"expected exactly one created professional, got $other")
      assertEquals(
        trace.at("the ref outlives the row").flatMap(_.bound("ana")),
        Some(ScenarioValue.CreatedRef(anaRef))
      )
    }

  test("entityFor of a deleted entity fails the expectation, naming the binding that lost its row"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", RemoveProfessionalCommand(ref("ana")))
        .expect("reading a deleted row"): world =>
          val _ = world.entityFor("ana")
          ()
    ).map { error =>
      error match
        case failed: SimulatorError.ExpectationFailed =>
          assertEquals(failed.stepIndex, 3)
          assertEquals(failed.label, "reading a deleted row")
          assert(
            failed.failureMessage.contains("entity bound to 'ana' did not decode"),
            failed.failureMessage
          )
        case other => fail(s"expected the assertion to fail, got $other")
    }

  test("a registration between commands binds a user who can act immediately"):
    traceOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
        .register("tarde@x.com", as = "cliente")
        .command("cliente", BookSlotCommand(ref("slot"), "tarde@x.com"))
        .expect("the late registration acted on the very next step"): world =>
          assert(
            world.entityFor("slot").bookedById.map(_.value) ==
              Some(world.value("cliente").value),
            "the interleaved registration could not act"
          )
    ).map { trace =>
      assertEquals(
        trace.steps.collect { case registered: StepRecord.Registered =>
          (registered.stepIndex, registered.scenarioName)
        },
        List(0 -> "owner", 3 -> "cliente")
      )
    }

  test("an assertion that throws with no message still fails the run, naming the throwable class"):
    failureOf(
      seededSalon.expect("exploding expectation")(_ => throw new IllegalStateException())
    ).map { error =>
      error match
        case failed: SimulatorError.ExpectationFailed =>
          assertEquals(failed.stepIndex, 6)
          assertEquals(failed.label, "exploding expectation")
          assertEquals(failed.failureMessage, "IllegalStateException")
        case other => fail(s"expected the assertion failure, got $other")
    }

  test("a handler that throws surfaces as the runtime's HANDLER_THREW rejection, not a crash"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", ExplodeCommand("kaboom"))
    ).map { error =>
      error match
        case rejection: SimulatorError.UnexpectedRejection =>
          assertEquals(rejection.stepIndex, 1)
          assertEquals(rejection.commandName, "ExplodeCommand")
          assertEquals(rejection.errors.map(_.code), List("HANDLER_THREW"))
        case other => fail(s"expected the HANDLER_THREW rejection, got $other")
    }

  test("a rejection carrying two codes fails an exact single-code expecting, listing both"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .commandExpecting(
          "owner",
          CreateServiceCommand("", 0),
          expecting = ExpectedOutcome.RejectedWith("EMPTY_NAME")
        )
    ).map { error =>
      error match
        case mismatch: SimulatorError.RejectionCodeMismatch =>
          assertEquals(mismatch.expectedErrorCode, "EMPTY_NAME")
          assertEquals(mismatch.errors.map(_.code), List("EMPTY_NAME", "NONPOSITIVE_MINUTES"))
        case other => fail(s"expected a code mismatch, got $other")
      assert(
        error.message.contains(
          "rejected with EMPTY_NAME, but it was rejected with EMPTY_NAME, NONPOSITIVE_MINUTES"
        ),
        error.message
      )
    }

  test("an unexpected rejection with two codes reports both, each with its sentence"):
    failureOf(
      SalonApp.scenario
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateServiceCommand("", 0), creates = "corte".as[Service])
    ).map { error =>
      error match
        case rejection: SimulatorError.UnexpectedRejection =>
          assertEquals(rejection.errors.map(_.code), List("EMPTY_NAME", "NONPOSITIVE_MINUTES"))
        case other => fail(s"expected an unexpected rejection, got $other")
      assert(error.message.contains("EMPTY_NAME: A service needs a name."), error.message)
      assert(
        error.message.contains("NONPOSITIVE_MINUTES: A service needs a positive duration."),
        error.message
      )
    }

class SimulatorCaptureSpec extends SalonScenarioSuite:

  test("a scenario that names no start instant runs from Scenario.DefaultStart"):
    traceOf(
      SalonApp.scenario
        .expect("the app's clock reads the default start")(world =>
          assertEquals(world.ports.clock.currentInstant, Scenario.DefaultStart)
        )
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("startingAt overrides the default, whichever order the steps were added in"):
    traceOf(
      SalonApp.scenario
        .expect("the clock reads what the scenario asked for")(world =>
          assertEquals(world.ports.clock.currentInstant, t0)
        )
        .startingAt(t0)
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("`capture` binds whatever the lambda returned, at that type, with no encoding"):
    traceOf(
      seededSalon
        .capture("openSlots")(world => world.db.slots.all.count(_.bookedById.isEmpty))
        .capture("firstSlotStart")(world => world.entityFor("slot").startsAt)
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .expect("the captures answer at the lambda's own type")(world =>
          assertEquals(world.value("openSlots") - 1, world.db.slots.all.count(_.bookedById.isEmpty))
          assertEquals(world.value("firstSlotStart"), world.entityFor("slot").startsAt)
        )
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("a capture is readable from a later `commandWith` payload, not only from `.expect`"):
    traceOf(
      seededSalon
        .capture("slotToBook")(world => world.value("slot"))
        .commandWith("cliente")(world => BookSlotCommand(world.value("slotToBook"), "c@x.com"))
        .expect("the command reached the captured slot")(world =>
          assert(world.entityFor("slot").bookedById.isDefined, "the captured ref did not book")
        )
    ).map(trace => assertEquals(trace.rejections, Nil))

  test("a capture lambda that throws refuses the run against the step it was on"):
    failureOf(
      seededSalon.capture("boom")(_ => throw new IllegalStateException("kaboom"))
    ).map {
      case raised: SimulatorError.CaptureClosureRaised =>
        assertEquals(raised.stepDescription, ".capture(\"boom\")")
        assertEquals(raised.errorMessage, "kaboom")
        // A capture observes: the steps before it ran for real, so the message must not claim
        // the run reached nothing.
        assert(raised.message.contains("Nothing was captured"), raised.message)
        assert(!raised.message.contains("never reached the app"), raised.message)
      case other => fail(s"expected the capture closure to refuse the run, got $other")
    }

  test("the trace records what each name was bound to at the point an expect observed it"):
    traceOf(
      seededSalon
        .capture("openSlots")(world => world.db.slots.all.size)
        .expect("the capture is in the world the trace kept")(_ => ())
    ).map { trace =>
      assertEquals(
        trace
          .at("the capture is in the world the trace kept")
          .flatMap(_.bound("openSlots")),
        Some(ScenarioValue.Captured(1))
      )
    }

  test("a capture is a step of its own in the trace, so no step index is missing from it"):
    val scenario = seededSalon
    traceOf(
      scenario
        .capture("openSlots")(world => world.db.slots.all.size)
        .expect("the capture is the step before this one")(_ => ())
    ).map { trace =>
      assertEquals(
        trace.steps.collect { case captured: StepRecord.Captured => captured },
        List(StepRecord.Captured(scenario.steps.size, "openSlots"))
      )
    }

class SimulatorDynamicSpec extends SalonScenarioSuite:

  test("a dynamic step binding one entity type under two names is refused before anything runs"):
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Command(
            Anonymous,
            CommandName("CreateStaffedServiceCommand"),
            Json.obj(),
            ExpectedOutcome.Succeeds,
            List(
              CreatedBinding(
                "first",
                EntityName("professional"),
                BindingCardinality.ExactlyOne
              ),
              CreatedBinding(
                "second",
                EntityName("professional"),
                BindingCardinality.ExactlyOne
              )
            )
          )
        )
      )
    failureOf(dynamic).map { error =>
      assertEquals(
        error,
        SimulatorError.SameStepBindingTypeConflict(
          NonEmptyList.of(BindingTypeConflict(0, "professional"))
        )
      )
      assert(error.message.contains("step 0 binds 'professional' twice"), error.message)
      assert(error.message.contains(""".asAllOf[...]"""), error.message)
    }

  test("a dynamic step mixing single and collective bindings of one type is refused the same way"):
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.FireDue(
            List(
              CreatedBinding("one", EntityName("slot"), BindingCardinality.ExactlyOne),
              CreatedBinding("all", EntityName("slot"), BindingCardinality.AllCreated)
            )
          )
        )
      )
    failureOf(dynamic).map(error =>
      assertEquals(
        error,
        SimulatorError.SameStepBindingTypeConflict(
          NonEmptyList.of(BindingTypeConflict(0, "slot"))
        )
      )
    )

  test("a dynamic scenario rebinding one name across steps is refused like the piped rebinding"):
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Command(
            Anonymous,
            CommandName("CreateProfessionalCommand"),
            Json.obj("name" -> Json.fromString("Ana")),
            ExpectedOutcome.Succeeds,
            List(
              CreatedBinding("ana", EntityName("professional"), BindingCardinality.ExactlyOne)
            )
          ),
          ScenarioStep.Command(
            Anonymous,
            CommandName("CreateProfessionalCommand"),
            Json.obj("name" -> Json.fromString("Ana II")),
            ExpectedOutcome.Succeeds,
            List(
              CreatedBinding("ana", EntityName("professional"), BindingCardinality.ExactlyOne)
            )
          )
        )
      )
    failureOf(dynamic).map(error =>
      assertEquals(error, SimulatorError.DuplicateBindingNames(NonEmptyList.of("ana")))
    )

  test("a malformed payload is refused by the app's own decoder, reported as the rejection it is"):
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Register("dono@x.com", "owner"),
          ScenarioStep.Command(
            ActingAs("owner"),
            CommandName("CreateProfessionalCommand"),
            Json.obj(), // missing the required `name` field
            ExpectedOutcome.Succeeds,
            Nil
          )
        )
      )
    failureOf(dynamic).map { error =>
      error match
        case rejection: SimulatorError.UnexpectedRejection =>
          assertEquals(rejection.stepIndex, 1)
          assertEquals(rejection.errors.map(_.code), List("INVALID_ARGS"))
          assertEquals(
            rejection.errors.head.detail.map(_.startsWith("invalid args")),
            Some(true)
          )
        case other => fail(s"expected the decoder's rejection, got $other")
    }

  test("a dynamic ref to a COLLECTIVE binding is refused naming the asAllOf, not 'never bound'"):
    // Unreachable through the typed surface (`ref` requires BoundAs, not BoundAsAll); the
    // dynamic door can build it, and the refusal must not list the name as available while
    // simultaneously claiming it was never bound.
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Register("dono@x.com", "owner"),
          ScenarioStep.Command(
            ActingAs("owner"),
            CommandName("CreateProfessionalCommand"),
            Json.obj("name" -> Json.fromString("Ana")),
            ExpectedOutcome.Succeeds,
            List(
              CreatedBinding("ana", EntityName("professional"), BindingCardinality.ExactlyOne)
            )
          ),
          ScenarioStep.Command(
            ActingAs("owner"),
            CommandName("OpenWeekCommand"),
            Json.obj(
              "professionalId" -> Json.fromString(ScenarioRef.sentinel("ana")),
              "slots" -> Json.fromInt(2)
            ),
            ExpectedOutcome.Succeeds,
            List(CreatedBinding("slots", EntityName("slot"), BindingCardinality.AllCreated))
          ),
          ScenarioStep.Command(
            ActingAs("owner"),
            CommandName("BookSlotCommand"),
            Json.obj(
              "slotId" -> Json.fromString(ScenarioRef.sentinel("slots")),
              "contactEmail" -> Json.fromString("x@x.com")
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
          3,
          ".command BookSlotCommand",
          NonEmptyList.of("slots"),
          List("ana", "owner"),
          List("slots")
        )
      )
      assert(
        error.message.contains(
          "bound collectively with `asAllOf` (a single `ref(...)` cannot point into a list): slots"
        ),
        error.message
      )
    }

  test("a query answering a body its bound result type cannot read stops the run at that step"):
    // Decode-at-bind: the refusal names the query and the binding, rather than surfacing three
    // steps later as a cast failure on `world.value`.
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Query(
            Anonymous,
            QueryName("OpenSlotsQuery"),
            Json.obj(
              "professionalId" -> Json.fromString("01a00000-0000-7000-8000-000000000000")
            ),
            ExpectedOutcome.Succeeds,
            Some(ResultBinding.of[Int]("count", QueryName("OpenSlotsQuery")))
          )
        )
      )
    failureOf(dynamic).map { error =>
      error match
        case SimulatorError.QueryResultUndecodable(stepIndex, _, queryName, detail) =>
          assertEquals(stepIndex, 0)
          assertEquals(queryName, "OpenSlotsQuery")
          assert(detail.contains("bound to 'count', did not decode"), detail)
        case other => fail(s"expected an undecodable query result, got $other")
      assert(error.message.contains("'OpenSlotsQuery' answered, but"), error.message)
    }

  test("an answered query reports a missing expected refusal before its binding decode failure"):
    val dynamic = SalonApp.scenario
      .startingAt(t0)
      .withSteps(
        Vector(
          ScenarioStep.Query(
            Anonymous,
            QueryName("OpenSlotsQuery"),
            Json.obj(
              "professionalId" -> Json.fromString("01a00000-0000-7000-8000-000000000000")
            ),
            ExpectedOutcome.Rejected,
            Some(ResultBinding.of[Int]("count", QueryName("OpenSlotsQuery")))
          )
        )
      )
    failureOf(dynamic).map(error =>
      assertEquals(
        error,
        SimulatorError.ExpectedAnyRejectionMissing(0, ".query OpenSlotsQuery", "OpenSlotsQuery")
      )
    )

  test("run() hands back the trace when the scenario passes"):
    SalonApp.scenario
      .startingAt(t0)
      .register("dono@x.com", as = "owner")
      .run()
      .map { trace =>
        val registered = trace.steps.collect { case registered: StepRecord.Registered =>
          (registered.email, registered.scenarioName)
        }
        assertEquals(registered, List("dono@x.com" -> "owner"))
      }

  test("run() raises SimulatorFailure carrying the refusing error and its rendered message"):
    val duplicated = SalonApp.scenario
      .startingAt(t0)
      .register("dono@x.com", as = "owner")
      .expect("same label")(_ => ())
      .expect("same label")(_ => ())
    interceptIO[SimulatorFailure](duplicated.run())
      .map { failure =>
        assertEquals(
          failure.error,
          SimulatorError.DuplicateExpectLabels(NonEmptyList.of("same label"))
        )
        assertEquals(failure.getMessage, failure.error.message)
      }
