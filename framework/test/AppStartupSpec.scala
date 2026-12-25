package marcel.test

import cats.effect.IO
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.appaccess.DeclaredAccess
import marcel.effects.{Clock, PortFakes, SystemClock}
import marcel.simulator.{Scenario, SimulatorError, SimulatorFailure}
import munit.{CatsEffectSuite, FunSuite}

import java.nio.file.{Path, Paths}

class AppStartupSpec extends CatsEffectSuite:

  private def assertNamesTheCause(failure: AppStartupFailure, cause: String): Unit =
    assert(
      failure.getMessage.contains(cause),
      s"the message must name '$cause': ${failure.getMessage}"
    )

  test(
    "an app whose initialiser throws is a startup failure on the first touch and every later one"
  ):
    IO(AppStartup.options(DirectlyTouchedThrowingApp)).flatMap { firstTouch =>
      IO(AppStartup.options(DirectlyTouchedThrowingApp)).map { laterTouch =>
        (firstTouch, laterTouch) match
          case (Left(firstFailure), Left(laterFailure)) =>
            assert(firstFailure.initialisationFailure.isInstanceOf[ExceptionInInitializerError])
            assert(laterFailure.initialisationFailure.isInstanceOf[NoClassDefFoundError])
            assertNamesTheCause(firstFailure, AppStartupSpec.initialiserRefusal)
            assertNamesTheCause(laterFailure, AppStartupSpec.initialiserRefusal)
          case other => fail(s"expected two startup failures, got $other")
      }
    }

  test("a scenario over an app whose initialiser throws is refused on every run, naming the cause"):
    val scenario = Scenario.of(
      ScenarioTouchedThrowingApp,
      PortFakes.forApp(ScenarioTouchedThrowingApp.ports)
    )
    for
      firstRun <- scenario.runOutcome()
      laterRun <- scenario.runOutcome()
      raisedRun <- scenario.run().attempt
    yield
      List(firstRun, laterRun).foreach:
        case Left(SimulatorError.AppFailedToStart(failure)) =>
          assertNamesTheCause(failure, AppStartupSpec.initialiserRefusal)
        case other => fail(s"expected an app startup refusal, got $other")
      raisedRun match
        case Left(raised: SimulatorFailure) =>
          assert(raised.getMessage.contains(AppStartupSpec.initialiserRefusal))
          assert(raised.getCause.isInstanceOf[AppStartupFailure])
        case other => fail(s"expected a SimulatorFailure, got $other")

  test("a policy registry that does not match the schema leaves the app object initialisable"):
    assertEquals(MismatchedRegistryApp.name, "startup-probe")
    List(AppStartup.options(MismatchedRegistryApp), AppStartup.options(MismatchedRegistryApp))
      .foreach:
        case Left(failure) =>
          assert(failure.initialisationFailure.isInstanceOf[IllegalArgumentException])
          assertNamesTheCause(failure, "record policies for unknown entities: ghost")
        case Right(_) => fail("expected the registry mismatch to refuse the app")

  test("an app that initialises yields its runtime options"):
    AppStartup.options(InitialisableProbeApp) match
      case Right(appOptions) => assertEquals(appOptions.dbPath, AppStartupSpec.probeDbPath)
      case Left(failure) => fail(s"expected the app to start, got $failure")

  test("PortFakes.forApp never evaluates the registry it is typed by"):
    val fakes = PortFakes.forApp[StartupProbePorts](throw new IllegalStateException("evaluated"))
    assertEquals(fakes.boundPortTypeNames, Set.empty[String])

  test("rootCause follows the cause chain to its innermost throwable"):
    val innermost = new IllegalArgumentException("innermost")
    val wrapped = new RuntimeException("outer", new IllegalStateException("middle", innermost))
    assert(AppStartupFailure.rootCause(wrapped) eq innermost)

  test("rootCause of a throwable without a cause is the throwable itself"):
    val alone = new IllegalArgumentException("alone")
    assert(AppStartupFailure.rootCause(alone) eq alone)

  test("rootCause stops on a cyclic cause chain"):
    val first = new RuntimeException("first")
    val second = new RuntimeException("second", first)
    val _ = first.initCause(second)
    assert(Set[Throwable](first, second).contains(AppStartupFailure.rootCause(first)))

  test("testOutputMessage names the innermost cause and points at a throwing initialiser"):
    val message = AppStartupFailure.testOutputMessage(
      new ExceptionInInitializerError(new IllegalArgumentException("unknown entities: bet"))
    )
    assert(message.contains("java.lang.IllegalArgumentException: unknown entities: bet"), message)
    assert(message.contains("AppMain's initialiser"), message)

  test("testOutputMessage gives no initialiser advice when no initialiser threw"):
    val message = AppStartupFailure.testOutputMessage(
      new IllegalArgumentException("record policies for unknown entities: ghost")
    )
    assert(message.contains("record policies for unknown entities: ghost"), message)
    assert(!message.contains("initialiser"), message)

  test("optionsIO raises the startup failure of an app whose initialiser throws"):
    AppStartup
      .optionsIO(OptionsIOTouchedThrowingApp)
      .attempt
      .map:
        case Left(failure: AppStartupFailure) =>
          assert(failure.initialisationFailure.isInstanceOf[ExceptionInInitializerError])
          assertNamesTheCause(failure, AppStartupSpec.initialiserRefusal)
        case other => fail(s"expected an AppStartupFailure, got $other")

  test("optionsIO yields the runtime options of an app that initialises"):
    AppStartup
      .optionsIO(InitialisableProbeApp)
      .map(appOptions => assertEquals(appOptions.dbPath, AppStartupSpec.probeDbPath))

  test("only a simulator error that wraps a throwable carries a cause"):
    assertEquals(SimulatorError.ClockNotThreaded.cause, None)
    assert(new SimulatorFailure(SimulatorError.ClockNotThreaded).getCause == null)

class AppStartupSynchronousSpec extends FunSuite:

  test("options returns the startup failure synchronously, off the cats-effect runtime"):
    AppStartup.options(SynchronouslyTouchedThrowingApp) match
      case Left(failure) =>
        assert(failure.initialisationFailure.isInstanceOf[ExceptionInInitializerError])
      case Right(_) => fail("expected the throwing initialiser to refuse the app")

object AppStartupSpec:
  val initialiserRefusal: String = "the probe app refuses to initialise"
  val probeDbPath: Path = Paths.get("target", "app-startup-probe", "app.db")

final case class StartupProbePorts(clock: Clock = SystemClock)

object StartupProbeAccess:
  given DeclaredAccess = DeclaredAccess.inviteOnly

import StartupProbeAccess.given

case class StartupProbeSchema()

object StartupProbeReadPolicy extends ReadPolicy[StartupProbeSchema]:
  type AuthContext = Unit
  def buildAuthContext(@annotation.unused actor: Option[User])(using
      db: TypedDb[StartupProbeSchema]
  ): Unit = ()
  def rules: ReadRules[StartupProbeSchema, Unit] = ReadRules.exhaustive[StartupProbeSchema, Unit]()

abstract class StartupProbeApp(using SchemaEntities[StartupProbeSchema])
    extends MarcelApp[StartupProbeSchema, Unit, StartupProbePorts, StartupProbePorts, EmptyTuple]:
  val name: String = "startup-probe"
  val dbPath: Path = AppStartupSpec.probeDbPath
  val commandPorts: StartupProbePorts = StartupProbePorts()
  val ports: StartupProbePorts = StartupProbePorts()
  val handlers: EmptyTuple = EmptyTuple
  override val readPolicy: ReadPolicy.Aux[StartupProbeSchema, Unit] = StartupProbeReadPolicy
  override val writePolicy: WriteRules[StartupProbeSchema, Unit] =
    WriteRules.exhaustive[StartupProbeSchema, Unit]()
  override val invariants: InvariantSet = Invariants.exhaustive[StartupProbeSchema]()

object InitialisableProbeApp extends StartupProbeApp

object DirectlyTouchedThrowingApp extends StartupProbeApp:
  val initialisedValue: Int = throw new IllegalArgumentException(AppStartupSpec.initialiserRefusal)

object ScenarioTouchedThrowingApp extends StartupProbeApp:
  val initialisedValue: Int = throw new IllegalArgumentException(AppStartupSpec.initialiserRefusal)

object OptionsIOTouchedThrowingApp extends StartupProbeApp:
  val initialisedValue: Int = throw new IllegalArgumentException(AppStartupSpec.initialiserRefusal)

object SynchronouslyTouchedThrowingApp extends StartupProbeApp:
  val initialisedValue: Int = throw new IllegalArgumentException(AppStartupSpec.initialiserRefusal)

object MismatchedRegistryApp
    extends StartupProbeApp(using
      SchemaEntities.derived[StartupProbeSchema](using
        EntityPolicyRegistry.of(EntityRecordPolicy.currentState(EntityName("ghost")))
      )
    )
