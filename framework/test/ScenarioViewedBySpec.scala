package marcel.simulator

import cats.effect.IO
import marcel.entity.User

import java.time.Instant

/** End to end for `world.viewedBy(...)`: every read here leaves the simulator, goes through the
  * salon app's OWN `MarcelServer.routes` under the real `AuthMiddleware`, and comes back filtered
  * by [[SalonReadPolicy]]. The bug class this exists for is "visible to someone who should not see
  * it", so EVERY rule is asserted in both directions, and against the omniscient [[World]] — a
  * viewer seeing nothing proves nothing unless the app actually holds the row.
  */
class ScenarioViewedBySpec extends munit.CatsEffectSuite:

  private val t0: Instant = Instant.parse("2026-01-01T09:00:00Z")

  private def traceOf(scenario: Scenario[?, ?, ?, ?, ?]): IO[Trace] =
    scenario
      .runOutcome()
      .map(
        _.fold(error => fail(s"expected the scenario to pass, but:\n${error.message}"), identity)
      )

  private def failureOf(scenario: Scenario[?, ?, ?, ?, ?]): IO[SimulatorError] =
    scenario.runOutcome().map(_.swap.getOrElse(fail("expected the scenario to be refused")))

  /** Two people, a professional, a service, and one slot the CLIENT books. Everything below reads
    * this same salon through a different pair of eyes.
    *
    * A function of the starting scenario rather than one value: the app is fixed when the scenario
    * is built, so the same steps run against a second read policy only by being built twice.
    */
  private def bookedSalonOn[S, C, E, F <: Tuple](start: Scenario[S, C, E, F, Any]) = start
    .startingAt(t0)
    .register("dono@x.com", as = "owner")
    .register("cliente@x.com", as = "cliente")
    .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
    .command("owner", CreateServiceCommand("Corte", 30), creates = "corte".as[Service])
    .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
    .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))

  private def bookedSalon = bookedSalonOn(SalonApp.scenarioWithReadRules)

  // --- public: everyone, the anonymous viewer included ------------------------

  test("a public entity reaches the anonymous viewer, and reaches a registered one too"):
    traceOf(
      bookedSalon.expect("Ana is public") { world =>
        assertEquals(
          world.viewedBy(Anonymous).db.professionals.all.map(_.name),
          List("Ana")
        )
        assertEquals(
          world.viewedBy("cliente").db.professionals.all.map(_.name),
          List("Ana")
        )
        assert(world.viewedBy(Anonymous).canSee("ana"))
        assertEquals(world.viewedBy(Anonymous).entityFor("ana").map(_.name), Some("Ana"))
      }
    ).void

  // --- authenticated: registered viewers only ---------------------------------

  test("an authenticated-only entity reaches registered viewers and NOT the anonymous one"):
    traceOf(
      bookedSalon.expect("the service list needs a login") { world =>
        assertEquals(
          world.viewedBy("owner").db.services.all.map(_.name),
          List("Corte")
        )
        assertEquals(
          world.viewedBy("cliente").db.services.all.map(_.name),
          List("Corte")
        )
        assertEquals(world.viewedBy(Anonymous).db.services.all, Nil)
        assert(world.viewedBy("owner").canSee("corte"))
        assert(!world.viewedBy(Anonymous).canSee("corte"))
        // …and the app does hold it, so the anonymous refusal is the policy, not an empty db.
        assertEquals(world.entityFor("corte").name, "Corte")
      }
    ).void

  // --- row-level: the booker, and nobody else ---------------------------------

  test("a row-level rule shows the slot to its booker and hides it from everyone else"):
    traceOf(
      bookedSalon.expect("the booking is the client's business") { world =>
        assert(world.viewedBy("cliente").canSee("slot"), "the client booked it")
        assert(!world.viewedBy("owner").canSee("slot"), "the owner opened the week, not the slot")
        assert(!world.viewedBy(Anonymous).canSee("slot"))
        assertEquals(
          world.viewedBy("cliente").entityFor("slot").flatMap(_.bookedEmail),
          Some("cliente@x.com")
        )
        assertEquals(world.viewedBy("owner").entityFor("slot"), None)
        assertEquals(world.viewedBy("owner").db.slots.all, Nil)
        assertEquals(world.viewedBy("cliente").db.slots.all.size, 1)
        // The contrast that gives the refusal meaning: omniscient sees it, the owner does not.
        assertEquals(world.entityFor("slot").bookedEmail, Some("cliente@x.com"))
      }
    ).void

  test("the same rule flips with the row: an unbooked slot is nobody's, not even the client's"):
    traceOf(
      SalonApp.scenarioWithReadRules
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .register("cliente@x.com", as = "cliente")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
        .expect("an open slot belongs to no viewer") { world =>
          assert(!world.viewedBy("cliente").canSee("slot"))
          assert(!world.viewedBy("owner").canSee("slot"))
          assert(!world.viewedBy(Anonymous).canSee("slot"))
          assertEquals(world.entityFor("slot").bookedEmail, None)
        }
    ).void

  // --- hidden, and the system entities ----------------------------------------

  test("a hidden entity reaches no viewer at all while the omniscient world still holds it"):
    traceOf(
      bookedSalon
        .command("cliente", RequestReminderCommand(ref("slot"), "cliente@x.com"))
        .drainEffects(creates = "lembrete".as[Reminder])
        .expect("the reminder trail is nobody's business") { world =>
          assertEquals(world.entityFor("lembrete").sentTo, "cliente@x.com")
          assertEquals(world.viewedBy(Anonymous).db.reminders.all, Nil)
          assertEquals(world.viewedBy("owner").db.reminders.all, Nil)
          assertEquals(world.viewedBy("cliente").db.reminders.all, Nil)
          assert(!world.viewedBy("cliente").canSee("lembrete"))
        }
    ).void

  test("an entity with no rule at all is hidden — the policy is fail-closed"):
    traceOf(
      bookedSalon
        .command("owner", LaunchPromoCommand("Verao", 3600), creates = "promo".as[Promo])
        .expect("an unlisted entity reaches nobody") { world =>
          assertEquals(world.entityFor("promo").name, "Verao")
          assertEquals(world.viewedBy(Anonymous).db.promos.all, Nil)
          assertEquals(world.viewedBy("owner").db.promos.all, Nil)
          assert(!world.viewedBy("owner").canSee("promo"))
        }
    ).void

  test("an @unbounded entity still reaches its viewers, though GET /__marcel/db strips it"):
    traceOf(
      bookedSalon
        .command(
          "owner",
          PostToFeedCommand(ref("ana"), "Ana is taking walk-ins"),
          creates = "aviso".as[FeedPost]
        )
        .expect("the public feed is public for real") { world =>
          val postedBody = List("Ana is taking walk-ins")
          assertEquals(
            world.viewedBy(Anonymous).db.feedPosts.all.map(_.body),
            postedBody
          )
          assertEquals(
            world.viewedBy("cliente").db.feedPosts.all.map(_.body),
            postedBody
          )
          assert(world.viewedBy(Anonymous).canSee("aviso"))
          assertEquals(
            world.viewedBy(Anonymous).entityFor("aviso").map(_.body),
            postedBody.headOption
          )
        }
    ).void

  test("a system entity is unreadable by every viewer, including the user it describes"):
    traceOf(
      bookedSalon.expect("nobody reads the user table over the wire") { world =>
        assertEquals(world.viewedBy("cliente").db.view[User].all, Nil)
        assertEquals(world.viewedBy("owner").db.view[User].all, Nil)
        assertEquals(world.viewedBy(Anonymous).db.view[User].all, Nil)
        assertEquals(world.entityFor("cliente").email.value, "cliente@x.com")
      }
    ).void

  // --- an app that shows its viewers nothing ----------------------------------

  test("under denyAll every viewer sees nothing while the omniscient world sees everything"):
    bookedSalonOn(SalonApp.scenario)
      .expect("denyAll hides the whole app") { world =>
        assertEquals(world.entityFor("ana").name, "Ana")
        assertEquals(world.viewedBy(Anonymous).db.professionals.all, Nil)
        assertEquals(world.viewedBy("owner").db.professionals.all, Nil)
        assertEquals(world.viewedBy("cliente").db.services.all, Nil)
        assert(!world.viewedBy("owner").canSee("ana"))
      }
      .run()
      .void

  // --- the viewer follows the app's state, step by step -----------------------

  test("a viewer's reads are taken fresh at each step, not once for the run"):
    traceOf(
      SalonApp.scenarioWithReadRules
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .register("cliente@x.com", as = "cliente")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
        .expect("before the booking, the client sees no slot") { world =>
          assert(!world.viewedBy("cliente").canSee("slot"))
        }
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .expect("after the booking, the same client sees it") { world =>
          assert(world.viewedBy("cliente").canSee("slot"))
          assert(!world.viewedBy("owner").canSee("slot"))
        }
    ).void

  test("a viewer registered later in the scenario is readable from the step that binds them"):
    traceOf(
      SalonApp.scenarioWithReadRules
        .startingAt(t0)
        .register("dono@x.com", as = "owner")
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .register("tarde@x.com", as = "atrasado")
        .expect("the late arrival reads the app like any other viewer") { world =>
          assertEquals(
            world.viewedBy("atrasado").db.professionals.all.map(_.name),
            List("Ana")
          )
        }
    ).void

  // --- an expectation failure still reads as an expectation failure -----------

  test("a viewedBy assertion that fails is reported against its own expect label"):
    failureOf(
      bookedSalon.expect("wrongly expects the owner to see the booking") { world =>
        assert(world.viewedBy("owner").canSee("slot"))
      }
    ).map {
      case SimulatorError.ExpectationFailed(_, label, _) =>
        assertEquals(label, "wrongly expects the owner to see the booking")
      case other => fail(s"expected an ExpectationFailed, got ${other.message}")
    }
