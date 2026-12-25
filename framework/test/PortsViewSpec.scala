package marcel.simulator

import marcel.effects.{
  Clock,
  EmailSender,
  FakeEmailSender,
  FrameworkEffectPorts,
  MovableClock,
  PlatformEmailSender,
  PortFakes,
  Random,
  SecureRandomPort,
  SystemClock
}
import marcel.test.{ProbeSender, RecordingProbeSender}
import java.time.Instant

class PortsViewSpec extends munit.FunSuite:

  private val everyFake = PortsViewSpec.everyFake
  private val noFakes = PortsViewSpec.noFakes

  test("a port with a framework-shipped fake reads at the fake's own type"):
    // The ascriptions are the assertion: each would not compile if the macro answered the
    // declared trait instead of the installed fake.
    val emailSender: FakeEmailSender = everyFake.emailSender
    val clock: MovableClock = everyFake.clock
    assertEquals(emailSender.sent, Nil)
    assertEquals(clock.currentInstant, PortsViewSpec.t0)

  test("a port with an app-supplied fake reads at that fake's type"):
    val notifier: FakeSalonNotifier = everyFake.notifier
    assertEquals(notifier.sent, Nil)

  test("a port with no fake reads at its DECLARED type, not at whatever value it holds"):
    val notifier: SalonNotifier = noFakes.notifier
    assert(!notifier.isInstanceOf[FakeSalonNotifier])

  test("a field only the command registry declares is still reachable"):
    val random: Random = noFakes.random
    assertEquals(random, SecureRandomPort)

  test("a framework port is reachable when the app declares no such port"):
    val emailSender: FakeEmailSender = PortsViewSpec.appWithoutEmail.emailSender
    assertEquals(emailSender.sent, Nil)
    assert(emailSender eq PortsViewSpec.frameworkEmailFake)

  test("a framework port with no fake reads at its DECLARED type"):
    val emailSender: EmailSender = PortsViewSpec.appWithoutEmailOrFakes.emailSender
    assert(emailSender eq PlatformEmailSender.Unconfigured)

  test("a name neither registry declares is a compile error naming the ports that exist"):
    val errors = compileErrors("PortsViewSpec.noFakes.pager")
    assert(errors.contains("'pager' is not a port of this app"), errors)
    assert(errors.contains("notifier"), errors)

  test("one name declared in both registries under different types is a compile error"):
    val errors = compileErrors("PortsViewSpec.colliding.notifier")
    assert(
      errors.contains("'notifier' is declared in both port registries under different types"),
      errors
    )
    assert(errors.contains("One name is one port"), errors)

  test("a label only the framework registry declares reads at its fake's type"):
    val probeSender: RecordingProbeSender = PortsViewSpec.withFrameworkPorts.probeSender
    assert(probeSender eq PortsViewSpec.frameworkProbeSender)

  test("a label the app and the framework declare at one type reads the app's field"):
    val emailSender: FakeEmailSender = PortsViewSpec.withFrameworkPorts.emailSender
    assert(emailSender eq PortsViewSpec.appEmailSender)

  test("a label the app and the framework declare at different types is a compile error"):
    val errors = compileErrors("PortsViewSpec.withFrameworkPorts.notifier")
    assert(errors.contains("'notifier' is an app port of type"), errors)
    assert(errors.contains("a framework port of type"), errors)

object PortsViewSpec:

  val t0: Instant = Instant.parse("2026-01-01T09:00:00Z")

  /** One name, two ports: `notifier` is a `SalonNotifier` on the worker side and a `Clock` on the
    * command side, which is precisely what `world.ports.notifier` cannot resolve.
    */
  final case class CollidingCommandPorts(notifier: Clock = SystemClock)

  final case class CollidingPorts(
      notifier: SalonNotifier = LiveSalonNotifier(marcel.boot.Secret("SALON_NOTIFIER_KEY", "k"))
  )

  val colliding
      : PortsView[CollidingCommandPorts, CollidingPorts, FrameworkEffectPorts, EmptyTuple] =
    new PortsView(
      ScenarioPortRegistries(
        CollidingCommandPorts(),
        CollidingPorts(),
        FrameworkEffectPorts.unconfigured
      )
    )

  val everyFake: PortsView[
    SalonCommandPorts,
    SalonPorts,
    FrameworkEffectPorts,
    (SalonNotifier, FakeSalonNotifier) *: PortFakes.FrameworkFakes
  ] =
    new PortsView(
      ScenarioPortRegistries(
        SalonCommandPorts(clock = new MovableClock(t0)),
        SalonPorts(
          clock = new MovableClock(t0),
          emailSender = new FakeEmailSender,
          notifier = new FakeSalonNotifier
        ),
        FrameworkEffectPorts.unconfigured
      )
    )

  final case class BareCommandPorts(clock: Clock = SystemClock)
  final case class BarePorts(clock: Clock = SystemClock)

  val frameworkEmailFake: FakeEmailSender = new FakeEmailSender

  val appWithoutEmail: PortsView[
    BareCommandPorts,
    BarePorts,
    FrameworkEffectPorts,
    PortFakes.FrameworkFakes
  ] =
    new PortsView(
      ScenarioPortRegistries(
        BareCommandPorts(),
        BarePorts(),
        FrameworkEffectPorts(frameworkEmailFake)
      )
    )

  val appWithoutEmailOrFakes
      : PortsView[BareCommandPorts, BarePorts, FrameworkEffectPorts, EmptyTuple] =
    new PortsView(
      ScenarioPortRegistries(BareCommandPorts(), BarePorts(), FrameworkEffectPorts.unconfigured)
    )

  val noFakes: PortsView[SalonCommandPorts, SalonPorts, FrameworkEffectPorts, EmptyTuple] =
    new PortsView(
      ScenarioPortRegistries(SalonCommandPorts(), SalonPorts(), FrameworkEffectPorts.unconfigured)
    )

  final case class ProbeFrameworkPorts(
      probeSender: ProbeSender,
      emailSender: EmailSender,
      notifier: Clock = SystemClock
  )

  val frameworkProbeSender: RecordingProbeSender = new RecordingProbeSender
  val appEmailSender: FakeEmailSender = new FakeEmailSender

  val withFrameworkPorts: PortsView[
    SalonCommandPorts,
    SalonPorts,
    ProbeFrameworkPorts,
    (ProbeSender, RecordingProbeSender) *: PortFakes.FrameworkFakes
  ] =
    new PortsView(
      ScenarioPortRegistries(
        SalonCommandPorts(),
        SalonPorts(emailSender = appEmailSender),
        ProbeFrameworkPorts(probeSender = frameworkProbeSender, emailSender = new FakeEmailSender)
      )
    )
