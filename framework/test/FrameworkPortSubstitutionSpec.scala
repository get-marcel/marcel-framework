package marcel.simulator

import cats.effect.IO
import io.circe.Encoder
import marcel.effects.{
  CommandPortRegistry,
  EmailSender,
  FakeEmailSender,
  FrameworkEffectPorts,
  FrameworkEffects,
  MovableClock,
  PortFakes,
  PortSubstitution
}
import marcel.test.{
  MarcelProbeHandler,
  ProbePorts,
  ProbeSender,
  RecordingProbeSender,
  RequestProbeCommand,
  RequestProbeSystemHandler
}
import marcel.boot.RuntimeOptions
import marcel.core.ClientReqId
import marcel.policy.ReadPolicy
import marcel.runtime.{Runtime, WallClock}
import marcel.server.AppPublicUrl
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

class FrameworkPortSubstitutionSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private def optionsWith(
      sender: ProbeSender
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = JFiles.createTempFile("framework-port-substitution-spec-", ".db"),
      entities = Nil,
      commandPorts = CommandPortRegistry(()),
      ports = (),
      frameworkEffects = FrameworkEffects.of(List(new MarcelProbeHandler), ProbePorts(sender)),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      startJobWorker = false
    )

  private def substitutedWith(
      options: RuntimeOptions[Unit, Unit, Unit],
      fakes: PortFakes[?]
  ): Either[SimulatorError, RuntimeOptions[Unit, Unit, Unit]] =
    MarcelSimulator.substituted(
      options,
      PortSubstitution.noop[Unit],
      fakes.materialize
    )

  test("a framework port with no fake refuses the run, naming the port"):
    substitutedWith(optionsWith(new RecordingProbeSender), PortFakes.forApp(())) match
      case Left(SimulatorError.PortsWithoutFakes(ports)) =>
        assertEquals(ports.toList.map(_.fieldName), List("probeSender"))
      case other => fail(s"expected a missing-fake refusal, got $other")

  test("every production framework port has a framework-shipped fake"):
    val startedAt = Scenario.DefaultStart
    val shippedFakes =
      MarcelSimulator.frameworkShippedFakes(new MovableClock(startedAt), startedAt).materialize
    assert(
      FrameworkEffects
        .production(
          FrameworkEffectPorts.unconfigured,
          marcel.test.AppAccessFixtures.invitationLinks
        )
        .substitute(shippedFakes)
        .isRight
    )

  test("a fake replaces the framework port and the framework effect reaches it"):
    val live = new RecordingProbeSender
    val fake = new RecordingProbeSender
    val substituted = substitutedWith(
      optionsWith(live),
      PortFakes.forApp(()).withPort[ProbeSender](fake)
    ).fold(error => fail(error.message), identity)
    for _ <- Runtime.create(substituted).use { runtime =>
        val workers = Runtime.handDrivenWorkers(runtime, substituted, WallClock.now)
        runtime.invoke(
          RequestProbeSystemHandler,
          RequestProbeCommand("simulated"),
          clientReqId = ClientReqId("simulated")
        ) *> workers.effectsOnly.tick
      }
    yield
      assertEquals(fake.deliveredMessages, List("simulated"))
      assertEquals(live.calls, 0)

  test("a scenario run hands the framework fake to the ports view"):
    val fake = new RecordingProbeSender
    val options = SalonApp.options.copy(
      frameworkEffects =
        FrameworkEffects.of(List(new MarcelProbeHandler), ProbePorts(new RecordingProbeSender))
    )
    val observeFrameworkFake = ScenarioStep.Expect(
      "the framework fake is observable",
      observation =>
        val view = new PortsView[
          SalonCommandPorts,
          SalonPorts,
          ProbePorts,
          (ProbeSender, RecordingProbeSender) *: EmptyTuple
        ](observation.portRegistries)
        val observed: RecordingProbeSender = view.probeSender
        assert(observed eq fake)
    )
    Scenario
      .ofOptions[SalonSchema](options, SalonApp.portFakes.withPort[ProbeSender](fake))
      .withSteps(Vector(observeFrameworkFake))
      .runOutcome()
      .map(outcome => assert(outcome.isRight, outcome.toString))

  private def optionsWithProductionFrameworkEffects: RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      dbPath = JFiles.createTempFile("framework-email-substitution-spec-", ".db"),
      appPublicUrl = AppPublicUrl.forScenarios,
      entities = Nil,
      commandPorts = CommandPortRegistry(()),
      ports = (),
      frameworkEffects = FrameworkEffects.production(
        FrameworkEffectPorts.unconfigured,
        marcel.test.AppAccessFixtures.invitationLinks
      ),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      startJobWorker = false
    )

  test("the framework email port takes the same fake as the app's email port"):
    val fake = new FakeEmailSender
    val substituted = substitutedWith(
      optionsWithProductionFrameworkEffects,
      PortFakes.forApp(()).withPort[EmailSender](fake)
    ).fold(error => fail(error.message), identity)
    assert(
      substituted.frameworkEffects.portsValue.asInstanceOf[FrameworkEffectPorts].emailSender eq fake
    )

  test("a scenario without an email fake is refused for the framework email port"):
    substitutedWith(optionsWithProductionFrameworkEffects, PortFakes.forApp(())) match
      case Left(SimulatorError.PortsWithoutFakes(ports)) =>
        assertEquals(ports.toList.map(_.fieldName), List("emailSender"))
      case other => fail(s"expected a missing-fake refusal, got $other")

  test("a substituted email fake makes platform email available at the scenario URL"):
    val options = optionsWithProductionFrameworkEffects
    val substituted =
      substitutedWith(options, PortFakes.forApp(()).withPort[EmailSender](new FakeEmailSender))
        .fold(error => fail(error.message), identity)
    assert(!options.frameworkEffects.isPlatformEmailAvailable)
    assert(substituted.frameworkEffects.isPlatformEmailAvailable)
    assertEquals(substituted.appPublicUrl, AppPublicUrl.forScenarios)
