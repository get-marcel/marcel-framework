package marcel.effects

import cats.data.NonEmptyList
import marcel.core.Effect
import marcel.effects.TestOnlyEffectCapabilities.given

import java.time.Instant

/** The pure surface of the port mechanism: what the derivation finds in a registry, what
  * `PortFakes` hands back, and how a missing fake is reported. The end-to-end behavior — a scenario
  * running the real handler against installed fakes — lives in the simulator suites.
  */

// --- registries the derivation is exercised against -------------------------

trait Pager:
  def page_!(who: String)(using NonIdempotentWriteEffect): Either[PortFailure[Nothing], String]

class LivePager extends Pager derives Effect:
  def page_!(who: String)(using NonIdempotentWriteEffect): Either[PortFailure[Nothing], String] =
    throw new AssertionError(s"the live pager was called for $who")

final class FakePager extends LivePager:
  override def page_!(who: String)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[Nothing], String] =
    Right(s"paged:$who")

trait Ledger:
  def record_!(cents: Long)(using IdempotentWriteEffect): Either[PortFailure[Nothing], Unit]

class LiveLedger extends Ledger derives Effect:
  def record_!(cents: Long)(using IdempotentWriteEffect): Either[PortFailure[Nothing], Unit] =
    throw new AssertionError(s"the live ledger was called for $cents")

final class FakeLedger extends LiveLedger:
  override def record_!(cents: Long)(using
      IdempotentWriteEffect
  ): Either[PortFailure[Nothing], Unit] =
    Right(())

/** Three ports of different shapes. Every field of a ports registry must be one — a bang-less field
  * fails the derivation, which is what `PortSubstitutionRefusalSpec` documents.
  */
final case class SampleRegistry(
    clock: Clock = SystemClock,
    pager: Pager = new LivePager,
    ledger: Ledger = new LiveLedger
)

final case class ClocklessRegistry(pager: Pager = new LivePager)

/** The only registry that legitimately holds no port: one that holds nothing at all. */
final case class PortlessRegistry()

class PortSubstitutionSpec extends munit.FunSuite:

  private val substitution: PortSubstitution[SampleRegistry] = PortSubstitution.derived

  private def pagerIn(fakes: Map[String, Any]): Pager =
    fakes("marcel.effects.Pager").asInstanceOf[Pager]

  test("derivation finds every field whose declared type has public `_!` methods, in order"):
    assertEquals(
      substitution.ports.map(port => (port.fieldName, port.fieldIndex)),
      List(("clock", 0), ("pager", 1), ("ledger", 2))
    )

  test("a port's key is its DECLARED type, not the value's class"):
    assertEquals(
      substitution.ports.map(_.portTypeName),
      List(
        "marcel.effects.Clock",
        "marcel.effects.Pager",
        "marcel.effects.Ledger"
      )
    )

  test("a registry with no FIELDS derives to the no-op, reporting and rebuilding nothing"):
    val portless: PortSubstitution[PortlessRegistry] = PortSubstitution.derived
    assertEquals(portless.ports, Nil)
    val registry = PortlessRegistry()
    assert(portless.withFakes(registry, Map.empty) eq registry)

  test("Unit — the effect-less app's registry — derives to the no-op"):
    val unitRegistry: PortSubstitution[Unit] = PortSubstitution.derived
    assertEquals(unitRegistry.ports, Nil)

  test("withFakes replaces the named fields and leaves every other port at its own value"):
    val fake = new FakePager
    val original = SampleRegistry()
    val rebuilt = substitution.withFakes(original, Map(1 -> fake))
    assert(rebuilt.pager eq fake)
    assert(rebuilt.clock eq SystemClock, "an unreplaced port kept its value")
    assert(rebuilt.ledger eq original.ledger, "an unreplaced port kept its own instance")

  test("fromParts hands back the ports it was given and delegates withFakes to the rebuild"):
    val registeredPorts = List(RegisteredPort("pager", "marcel.effects.Pager", 0))
    val fromParts = PortSubstitution.fromParts[List[String]](
      registeredPorts,
      (registry, fakeByFieldIndex) =>
        registry ++ fakeByFieldIndex.keys.toList.sorted.map(_.toString)
    )
    assertEquals(fromParts.ports, registeredPorts)
    assertEquals(
      fromParts.withFakes(List("kept"), Map(0 -> "x", 2 -> "y")),
      List("kept", "0", "2")
    )

  test("portOf reads the port of one declared type with its field index"):
    val clock = FrozenClock.at(Instant.parse("2026-01-01T00:00:00Z"))
    val registry = SampleRegistry(clock = clock)
    assertEquals(substitution.portOf[Clock](registry), Some(0 -> clock))
    assertEquals(substitution.portOf[Random](registry), None)

  test("derivation refuses a Random port declared as a narrower type"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      case class NarrowedRandomRegistry(random: SecureRandomPort = SecureRandomPort)

      summon[PortSubstitution[NarrowedRandomRegistry]]
    """)
    val message = errors.map(_.message).mkString("\n")
    assert(message.contains("declared as `Random` exactly"), message)
    assert(message.contains("random: Random = SecureRandomPort"), message)

  // --- substitute: the refusal decision --------------------------------------

  test("substitute swaps every port when each has a fake"):
    val clock = FrozenClock.at(Instant.parse("2026-01-01T00:00:00Z"))
    val pager = new FakePager
    val ledger = new FakeLedger
    val fakes = PortFakes
      .forApp(SampleRegistry())
      .withPort[Clock](clock)
      .withPort[Pager](pager)
      .withPort[Ledger](ledger)
      .materialize
    PortSubstitution.substitute(substitution, SampleRegistry(), fakes) match
      case Left(missing) => fail(s"unexpected refusal: ${missing.toList}")
      case Right(rebuilt) =>
        assert(rebuilt.clock eq clock)
        assert(rebuilt.pager eq pager)
        assert(rebuilt.ledger eq ledger)

  test("substitute refuses, naming EVERY port without a fake — never passing the Live through"):
    val fakes = PortFakes.forApp(SampleRegistry()).withPort[Clock](SystemClock).materialize
    PortSubstitution.substitute(substitution, SampleRegistry(), fakes) match
      case Right(_) => fail("a registry with unfaked ports was accepted")
      case Left(missing) =>
        assertEquals(missing.toList.map(_.fieldName), List("pager", "ledger"))

  test("substitute on a portless registry always succeeds, with no fakes at all"):
    val portless: PortSubstitution[PortlessRegistry] = PortSubstitution.derived
    assertEquals(
      PortSubstitution.substitute(portless, PortlessRegistry(), Map.empty),
      Right(PortlessRegistry())
    )

  test("the no-op substitution reports no ports and so is never refused"):
    val registry = SampleRegistry()
    assertEquals(
      PortSubstitution.substitute(PortSubstitution.noop[SampleRegistry], registry, Map.empty),
      Right(registry)
    )

  // --- PortFakes ------------------------------------------------------------

  test("withPort keys by the port trait the type argument names"):
    assertEquals(
      PortFakes.forApp(SampleRegistry()).withPort[Pager](new FakePager).materialize.keySet,
      Set("marcel.effects.Pager")
    )

  test("materialize builds an inline fake afresh, so two executions never share one"):
    val fakes = PortFakes.forApp(SampleRegistry()).withPort[Pager](new FakePager)
    assert(!(pagerIn(fakes.materialize) eq pagerIn(fakes.materialize)), "one fake was shared")

  test("a fake the caller holds stays that instance, so a test can read it afterwards"):
    val held = new FakePager
    val fakes = PortFakes.forApp(SampleRegistry()).withPort[Pager](held)
    assert(pagerIn(fakes.materialize) eq held)
    assert(pagerIn(fakes.materialize) eq held)

  test("one materialization gives one instance per port, shared by both registries"):
    val fakes = PortFakes.forApp(SampleRegistry()).withPort[Pager](new FakePager).materialize
    assert(pagerIn(fakes) eq pagerIn(fakes))

  test("`over` lets a bound fake replace one from the layer beneath"):
    val beneath = PortFakes.forApp(SampleRegistry()).withPort[Pager](new FakePager)
    val mine = new FakePager
    assert(
      pagerIn(
        PortFakes.forApp(SampleRegistry()).withPort[Pager](mine).over(beneath).materialize
      ) eq mine
    )

  test("`over` keeps the entries the layer beneath has and the layer above does not"):
    val beneath = PortFakes.forApp(SampleRegistry()).withPort[Clock](SystemClock)
    val merged =
      PortFakes.forApp(SampleRegistry()).withPort[Pager](new FakePager).over(beneath).materialize
    assertEquals(merged.keySet, Set("marcel.effects.Clock", "marcel.effects.Pager"))

  test("a constructor call is a new fake per execution, and a val is the same one every time"):
    def pagerOf(fakes: PortFakes[SampleRegistry]): FakePager =
      fakes.materialize("marcel.effects.Pager") match
        case pager: FakePager => pager
        case other => fail(s"expected a FakePager, got $other")
    val fresh = PortFakes.forApp(SampleRegistry()).withPort[Pager](new FakePager)
    assert(
      pagerOf(fresh) ne pagerOf(fresh),
      "withPort takes its argument by name: `new FakePager` is rebuilt per run"
    )
    val shared = new FakePager
    val reused = PortFakes.forApp(SampleRegistry()).withPort[Pager](shared)
    assert(
      pagerOf(reused) eq shared,
      "a fake bound from a val is the same instance every run, calls and all"
    )

  test("an installed fake really answers in place of the Live adapter, which would throw"):
    val rebuilt = PortSubstitution
      .substitute(
        substitution,
        SampleRegistry(),
        PortFakes
          .forApp(SampleRegistry())
          .withPort[Clock](SystemClock)
          .withPort[Pager](new FakePager)
          .withPort[Ledger](new FakeLedger)
          .materialize
      )
      .fold(missing => fail(s"unexpected refusal: ${missing.toList}"), identity)
    assertEquals(rebuilt.pager.page_!("ana"), Right("paged:ana"))

class RegisteredPortSpec extends munit.FunSuite:

  test("a refusal renders every missing port and shows how to bind one"):
    val error = marcel.simulator.SimulatorError.PortsWithoutFakes(
      NonEmptyList.of(
        RegisteredPort("pager", "marcel.effects.Pager", 1),
        RegisteredPort("ledger", "marcel.effects.Ledger", 2)
      )
    )
    assert(error.message.contains("pager: marcel.effects.Pager"), error.message)
    assert(error.message.contains("ledger: marcel.effects.Ledger"), error.message)
    assert(error.message.contains(".withPort[Pager]"), error.message)
    assert(error.message.contains("PortFakes.forApp(AppMain.ports)"), error.message)

  test("the refusal sends a coder to the TEST-scope fakes, never to the composition root"):
    // Fakes are test scope by design; a hint naming `jvm/AppMain.scala` would undo that.
    val error = marcel.simulator.SimulatorError.PortsWithoutFakes(
      NonEmptyList.of(RegisteredPort("pager", "marcel.effects.Pager", 1))
    )
    assert(error.message.contains("test/AppPorts.scala"), error.message)
    assert(error.message.contains("object AppPorts:"), error.message)
    assert(!error.message.contains("jvm/AppMain.scala"), error.message)

  test("the binding hint spells a nested port trait the way source does, not the JVM"):
    // `runtimeClass.getName` separates nesting with `$`; `.withPort[Ports$Notifier]` does not parse.
    assertEquals(
      marcel.simulator.SimulatorError.PortsWithoutFakes
        .sourceName(RegisteredPort("notifier", "app.ports.Ports$Notifier", 0)),
      "Ports.Notifier"
    )

  test("a top-level port trait keeps its plain name"):
    assertEquals(
      marcel.simulator.SimulatorError.PortsWithoutFakes
        .sourceName(RegisteredPort("pager", "marcel.effects.Pager", 0)),
      "Pager"
    )
