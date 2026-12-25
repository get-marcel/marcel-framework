//> using target.platform jvm

package app

import marcel.entity.User
import marcel.simulator.*
import munit.CatsEffectSuite

import java.time.Instant
import scala.concurrent.duration.DurationInt

/** Scenario tests — the use-case layer. THE template: copy the shape below for every use case.
  *
  * `Scenario.of(AppMain, AppPorts.fakes)` binds the scenario to THIS app — its schema and its two
  * port registries — and to the fakes `test/AppPorts.scala` declares for them. Running it stands up
  * a real, throwaway, in-process instance: the real command pipeline (args validation → access rule
  * → `validate` → handler → writer), the real projection, the real jobs, a movable clock, and a
  * fake in place of every declared port. A scenario is what proves a use case works end to end; the
  * other test layers prove the pieces.
  *
  * The spec below is what an app with no domain yet can prove. As soon as the app has entities and
  * commands, write scenarios in this shape — read the `tests` skill for the full doctrine. A
  * scenario is a `def`, never a `val`: an `.expect` closure calls the suite's own `assertEquals`,
  * and `-Wsafe-init` refuses that capture from a field initializer.
  *
  * {{{
  * private def booking = Scenario
  *   .of(AppMain, AppPorts.fakes)
  *   .startingAt(t0)                                        // optional; omitted, time starts at
  *                                                          // Scenario.DefaultStart
  *   .register("dono@example.com", as = "owner")            // "owner" is now bound to a User ref
  *   .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
  *   // one binding per created row; `creates = "slots".asAllOf[Slot]` binds ALL of them
  *   .command("owner", OpenWeekCommand(ref("ana"), 1), creates = "slot".as[Slot])
  *   .command("owner", BookSlotCommand(ref("slot"), "cliente@example.com"))
  *   .commandExpecting(                                     // a refusal that is the point
  *     "owner",
  *     BookSlotCommand(ref("slot"), "cliente@example.com"),
  *     expecting = ExpectedOutcome.RejectedWith(RuleErrors.SlotTaken)
  *   )
  *   // Only when the APP computed the value: the payload is built when the step RUNS, so it
  *   // can carry the code the app generated. Unlike every other step that feeds the run,
  *   // its payload is a closure, not data — keep `ref` + plain values everywhere they suffice.
  *   .commandWith("owner")(world =>
  *     CancelBookingCommand(world.value("slot"), world.entityFor("slot").confirmationCode)
  *   )
  *   // A server query is a STEP: it runs over the wire as that actor, so its access rule runs
  *   // for real, and `as = "..."` binds the answer for `world.value` to read back typed.
  *   .query("cliente", GetOpenSlotsQuery(ref("ana")), as = "grid")
  *   // The deny side of the same query, naming the code the app promises:
  *   .queryExpecting(
  *     Anonymous,
  *     GetOpenSlotsQuery(ref("ana")),
  *     expecting = ExpectedOutcome.RejectedWith(marcel.core.FrameworkErrors.RequiresLogin)
  *   )
  *   // Read anything off the world NOW and name it, to compare an after-state against:
  *   .capture("bookedBefore")(world => world.db.slots.count(_.bookedEmail.isDefined))
  *   .advance(23.hours)                                     // move time; timers become due
  *   .advanceTo(Instant.parse("2026-01-02T09:00:00Z"))       // or move it to a named instant
  *   .fireDue(creates = "reminder".as[Reminder])            // run what time made due
  *   .drainEffects()                                        // deliver the effects already asked for
  *   .expect("the slot is booked for the client")(world =>
  *     // `world` is omniscient — no read rule filters it.
  *     assertEquals(world.entityFor("slot").bookedEmail, Some("cliente@example.com"))
  *     // `world.db` is the APP's own Db over the same state: the read for rows no
  *     // scenario name points at.
  *     assertEquals(world.db.slots.count(_.bookedEmail.isDefined), 1)
  *     // `world.value("name")` is the ONE reader: a ref from `creates`, a query's result from
  *     // `as = "..."`, whatever a `.capture` lambda returned.
  *     assertEquals(world.db.slots.count(_.bookedEmail.isDefined), world.value("bookedBefore") + 1)
  *     assert(!world.value("grid").map(_.slotId).contains(world.value("slot")))
  *     // `world.ports.<port>` is the FAKE this run used, typed as the fake: what a message
  *     // actually went out through, not what the test guessed.
  *     assertEquals(world.ports.emailSender.sent.map(_.to.value), List("cliente@example.com"))
  *     // `world.viewedBy(actor)` reads the app the way a CLIENT does: through the app's own
  *     // read routes, signed in as that actor, so AppReadPolicy decides every row.
  *     // Assert every read rule in BOTH directions — one viewer who may, one who may not:
  *     assert(world.viewedBy("cliente").canSee("slot"))
  *     assert(!world.viewedBy("owner").canSee("slot"))
  *     assertEquals(world.viewedBy(Anonymous).db.slots.all, Nil)
  *   )
  *
  * test("booking a slot reminds the client the day before"):
  *   booking.run().map { trace =>
  *     assertEquals(trace.requestedEffects.map(_.effectType), List("SlotReminderRequested"))
  *     assertEquals(trace.createdRefs[Reminder].size, 1)
  *   }
  * }}}
  *
  * A scenario asserts that an effect executed, what it wrote to the DB, and what the port it went
  * through received (`world.ports.<port>`). What a message SAYS is handler logic: unit-test it by
  * calling the handler directly with a fake port (see the `tests` skill, "the scenario/unit
  * split").
  */
class ScenarioSpec extends CatsEffectSuite:

  private val t0: Instant = Instant.parse("2026-01-01T09:00:00Z")

  private def firstUser = Scenario
    .of(AppMain, AppPorts.fakes)
    .startingAt(t0)
    .register("ana@example.com", as = "ana")
    .advance(1.hour)
    .fireDue()
    .drainEffects()
    .expect("the registered person is readable with the email they signed up with")(world =>
      assertEquals(world.entityFor("ana").email.value, "ana@example.com")
      // `world.db` is the app's own Db over the whole projection, read with the same
      // `.all` / `.where(...)` / `.find(ref)` handlers and pages use — and it needs no type
      // argument, because the scenario knows the app. `.view[E]` reaches an entity outside the
      // app's Schema, like the framework's User.
      assertEquals(world.db.view[User].all.map(_.email.value), List("ana@example.com"))
      // `world.value("ana")` is what the name is bound to — here the ref `.register` minted.
      assertEquals(world.db.view[User].all.map(_.id), List(world.value("ana")))
      // `viewedBy` reads through the app's own read routes, so `AppReadPolicy` filters it. The
      // user table is a framework system entity and is never readable over the wire by anyone —
      // app data goes in an app-declared entity, which is where a read rule belongs.
      assertEquals(world.viewedBy("ana").db.view[User].all, Nil)
      assertEquals(world.viewedBy(Anonymous).db.view[User].all, Nil)
      // `world.ports.<port>` is the FAKE this run used, typed as the fake — `clock` is the
      // simulator's own `MovableClock`, so the hour the scenario advanced is readable here.
      assertEquals(world.ports.clock.currentInstant, t0.plusSeconds(3600))
    )

  test("the app boots, registers a person, and settles with nothing pending"):
    firstUser.run().map { trace =>
      assertEquals(trace.createdRefs[User].size, 1)
      assertEquals(trace.rejections, Nil)
      assertEquals(trace.requestedEffects, Nil)
    }

  test("a scenario that names no start instant runs from Scenario.DefaultStart"):
    Scenario
      .of(AppMain, AppPorts.fakes)
      .expect("the app's clock reads the default start")(world =>
        assertEquals(world.ports.clock.currentInstant, Scenario.DefaultStart)
      )
      .run()
      .map(trace => assertEquals(trace.rejections, Nil))
