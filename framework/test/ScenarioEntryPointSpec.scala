package marcel.simulator

import marcel.effects.MovableClock

import java.time.Instant
import java.time.temporal.ChronoUnit
import scala.concurrent.duration.DurationInt

/** The parts of the v2 entry point that are not about one port: what `Scenario.of` fixes, what
  * `withPort` overrides, and what `advanceTo` refuses.
  */
class ScenarioEntryPointSpec extends SalonScenarioSuite:

  test("a scenario reads the fakes its own run used, not an instance the test kept"):
    SalonApp.scenario
      .pipe(seedSalon)
      .command("owner", RequestReminderCommand(ref("slot"), "vip@x.com"))
      .drainEffects(creates = "reminder".as[Reminder])
      .expect("the email went out through this run's own fake")(world =>
        assertEquals(world.ports.emailSender.sent.map(_.to.value), List("vip@x.com"))
      )
      .run()
      .void

  test("running the same scenario twice gives each execution its own fakes"):
    val scenario = SalonApp.scenario
      .pipe(seedSalon)
      .command("owner", RequestReminderCommand(ref("slot"), "vip@x.com"))
      .drainEffects(creates = "reminder".as[Reminder])
      .expect("exactly one email, whichever execution this is")(world =>
        assertEquals(world.ports.emailSender.sent.size, 1)
      )
    scenario.run() *> scenario.run().void

  test("withPort lays a scenario's own fake over the app-level one"):
    // `.pipe` before `.withPort`: a fragment typed through the app's `SalonScenario` alias pins
    // the fakes record, and an override changes it — see the `tests` skill's fragment section.
    SalonApp.scenario
      .pipe(seedSalon)
      .withPort[SalonNotifier](new RecordingSalonNotifier)
      .command("owner", RequestNotificationCommand(ref("slot"), "+5511999990000"))
      .drainEffects(creates = "notification".as[Notification])
      .expect("the scenario's own fake is the one the run used")(world =>
        assertEquals(world.ports.notifier.recorded, List("+5511999990000"))
      )
      .run()
      .void

  test("advanceTo moves the clock to the instant it names"):
    SalonApp.scenario
      .startingAt(t0)
      .advanceTo(t0.plusSeconds(7200))
      .expect("the clock landed where the step said")(world =>
        assertEquals(world.ports.clock.currentInstant, t0.plusSeconds(7200))
      )
      .run()
      .map(trace =>
        assertEquals(
          trace.steps.collect { case moved: StepRecord.ClockMovedTo => moved.landedAt },
          List(t0.plusSeconds(7200))
        )
      )

  test("advanceTo an instant the clock has passed is refused before the run boots"):
    SalonApp.scenario
      .startingAt(t0)
      .advance(3.hours)
      .advanceTo(t0.plusSeconds(60))
      .runOutcome()
      .map {
        case Left(SimulatorError.AdvanceIntoPast(steps)) =>
          assertEquals(
            steps.toList,
            List(
              BackwardsClockStep.ToInstant(1, t0.plusSeconds(60), t0.plusSeconds(3.hours.toSeconds))
            )
          )
        case other => fail(s"expected a backwards-clock refusal, got $other")
      }

  test("an advanceTo four centuries out RUNS, where subtracting the instants would overflow"):
    SalonApp.scenario
      .startingAt(t0)
      .advanceTo(ScenarioEntryPointSpec.fourCenturiesOut)
      .expect("the clock landed four centuries out")(world =>
        assertEquals(world.ports.clock.currentInstant, ScenarioEntryPointSpec.fourCenturiesOut)
      )
      .run()
      .map(trace =>
        assertEquals(
          trace.steps.collect { case moved: StepRecord.ClockMovedTo => moved.landedAt },
          List(ScenarioEntryPointSpec.fourCenturiesOut)
        )
      )

  test("the longest advance there is, then an advanceTo behind it, is refused before boot"):
    val behind = t0.plus(100000L, ChronoUnit.DAYS)
    SalonApp.scenario
      .startingAt(t0)
      .advance(106751.days)
      .advanceTo(behind)
      .runOutcome()
      .map {
        case Left(SimulatorError.AdvanceIntoPast(steps)) =>
          assertEquals(
            steps.toList,
            List(BackwardsClockStep.ToInstant(1, behind, t0.plus(106751L, ChronoUnit.DAYS)))
          )
        case other => fail(s"expected a backwards-clock refusal, got $other")
      }

  test("the longest advance there is, then an advanceTo beyond it, runs"):
    SalonApp.scenario
      .startingAt(t0)
      .advance(106751.days)
      .advanceTo(ScenarioEntryPointSpec.fourCenturiesOut)
      .expect("the clock landed on the later instant")(world =>
        assertEquals(world.ports.clock.currentInstant, ScenarioEntryPointSpec.fourCenturiesOut)
      )
      .run()
      .void

object ScenarioEntryPointSpec:

  val fourCenturiesOut: Instant =
    Instant.parse("2026-01-01T09:00:00Z").plus(400L * 365L, ChronoUnit.DAYS)

/** A second fake for the salon's own port, so a scenario can prove `withPort` beats the app-level
  * fakes value it started from.
  */
final class RecordingSalonNotifier
    extends LiveSalonNotifier(marcel.boot.Secret("SALON_NOTIFIER_KEY", "test")):

  private val log: java.util.concurrent.ConcurrentLinkedQueue[String] =
    new java.util.concurrent.ConcurrentLinkedQueue[String]()

  override def sendText_!(to: String, body: String)(using
      marcel.effects.NonIdempotentWriteEffect
  ): Either[marcel.effects.PortFailure[NotifierError], String] =
    log.add(to)
    Right("recorded")

  def recorded: List[String] =
    import scala.jdk.CollectionConverters.*
    log.iterator.asScala.toList
