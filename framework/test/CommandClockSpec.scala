package marcel.test

import cats.effect.IO
import io.circe.{Codec, Json}
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.effects.{Clock, CommandPortRegistry, FrozenClock, ReadEffect, SystemClock}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.time.Instant
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.Semaphore as JSemaphore
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class CommandClockSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val counterName = EntityName("counter")
  private val counterDef = EntityDef[Json](
    name = counterName,
    fields = Map("value" -> FieldDef.Num(required = true, kind = NumberKind.Decimal))
  )

  final case class ClockFx(clock: Clock)

  final case class CounterArgs(ref: String) derives Codec.AsObject

  private def recordingSpec(observed: ObservedInstants): CommandSpec[Any, Unit, CounterArgs, Unit] =
    new CommandSpec[Any, Unit, CounterArgs, Unit]:
      override val name: CommandName = CommandName("bump_counter")
      def access: AccessRule[Any, Unit, CounterArgs, Unit] = AccessRule.public[Any, CounterArgs]
      def validate(args: CounterArgs, db: TypedDb[Any], clock: Clock): List[OperationError] =
        observed.instantsSeenByValidate.add(clock.now_!())
        Nil
      def optimisticHint(args: CounterArgs, db: TypedDb[Any]) = Nil

  final class BumpCounterHandler(
      observed: ObservedInstants,
      roundStarted: Option[JSemaphore] = None,
      proceed: Option[JSemaphore] = None
  ) extends CommandHandler[Any, Unit, ClockFx, CounterArgs, Unit](recordingSpec(observed)):
    def handle(args: CounterArgs, proof: Unit, ports: ClockFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val currentValue = db.rawDb
        .get(counterName)
        .flatMap(_.get(Ref(args.ref)))
        .flatMap(_.get("value"))
        .flatMap(_.asNumber)
        .flatMap(_.toInt)
        .getOrElse(0)
      observed.instantsSeenByHandle.add(ports.clock.now_!())
      roundStarted.foreach(_.release())
      proceed.foreach(_.acquire())
      observed.instantsSeenByHandle.add(ports.clock.now_!())
      Right(
        List(
          EventDraft.FieldUpdated(
            counterName,
            Ref(args.ref),
            Map("value" -> Json.fromInt(currentValue + 1)),
            None
          )
        )
      )

  private def freshOpts(
      handler: BumpCounterHandler
  ): IO[RuntimeOptions[Unit, ClockFx, Unit]] =
    IO(JFiles.createTempDirectory("command-clock-spec-").resolve("app.db")).map { dbPath =>
      RuntimeOptions[Unit, ClockFx, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts =
          CommandPortRegistry(ClockFx(new TickingClock(Instant.parse("2026-03-01T15:00:00Z")))),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = dbPath,
        entities = List(counterDef),
        ports = (),
        handlers = List(handler)
      )
    }

  private def createCounter(runtime: Runtime[IO, Unit, ClockFx, Unit]): IO[Ref] =
    runtime.append(EventDraft.EntityCreated(counterName, Map("value" -> Json.fromInt(0)))).map {
      case created: Event.EntityCreated => created.ref
      case other => fail(s"expected EntityCreated, got $other")
    }

  test("validate and every clock read in handle see one instant"):
    val observed = new ObservedInstants
    val handler = new BumpCounterHandler(observed)
    for
      opts <- freshOpts(handler)
      _ <- Runtime.create(opts).use { runtime =>
        createCounter(runtime).flatMap(ref =>
          runtime.invoke(handler, CounterArgs(ref.value), clientReqId = ClientReqId("one"))
        )
      }
    yield assertOneInstant(observed)

  test("a conflict re-run keeps validate and handle on one instant"):
    val observed = new ObservedInstants
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val handler = new BumpCounterHandler(observed, Some(roundStarted), Some(proceed))
    for
      opts <- freshOpts(handler)
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createCounter(runtime)
          invocation <- runtime
            .invoke(handler, CounterArgs(ref.value), clientReqId = ClientReqId("conflict"))
            .start
          _ <- IO.blocking(roundStarted.acquire())
          _ <- runtime.appendBatch(
            List(EventDraft.FieldUpdated(counterName, ref, Map("value" -> Json.fromInt(5)), None))
          )
          _ <- IO(proceed.release())
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- invocation.joinWithNever
        yield ()
      }
    yield
      val instantsSeenByValidate = observed.instantsSeenByValidate.asScala.toList
      assertEquals(instantsSeenByValidate.size, 2, "the conflict must re-run validate")
      assertEquals(
        observed.instantsSeenByHandle.asScala.toList,
        instantsSeenByValidate.flatMap(List.fill(2)(_))
      )

  test("the command clock reads the millisecond the log stores"):
    val observed = new ObservedInstants
    val handler = new BumpCounterHandler(observed)
    val subMillisecond = Instant.parse("2026-03-01T15:00:00.123456789Z")
    for
      opts <- freshOpts(handler)
      events <- Runtime
        .create(
          opts.copy(commandPorts = CommandPortRegistry(ClockFx(FrozenClock.at(subMillisecond))))
        )
        .use { runtime =>
          createCounter(runtime).flatMap(ref =>
            runtime.invoke(handler, CounterArgs(ref.value), clientReqId = ClientReqId("ms"))
          )
        }
    yield
      val stored = Instant.parse("2026-03-01T15:00:00.123Z")
      assertEquals(observed.instantsSeenByHandle.asScala.toList, List(stored, stored))
      assertEquals(events.map(_.envelope.t).distinct, List(stored))

  test("an app-supplied runAt commits at millisecond precision"):
    val handler = new BumpCounterHandler(new ObservedInstants)
    for
      opts <- freshOpts(handler)
      event <- Runtime.create(opts).use { runtime =>
        runtime.append(
          EventDraft.emitAt(
            EventDraft.EntityCreated(counterName, Map("value" -> Json.fromInt(0))),
            Instant.parse("2030-01-01T00:00:00.000999Z")
          )
        )
      }
    yield event match
      case requested: Event.JobRequested =>
        assertEquals(requested.runAt, Instant.parse("2030-01-01T00:00:00Z"))
      case other => fail(s"expected JobRequested, got $other")

  test("a MarcelApp gives validate and handle one instant from its Clock port"):
    val observed = ClockApp.observed
    for
      dbPath <- IO(JFiles.createTempDirectory("command-clock-app-").resolve("app.db"))
      opts = ClockApp.opts.copy(
        dbPath = dbPath,
        commandPorts = CommandPortRegistry(
          ClockAppPorts(new TickingClock(Instant.parse("2026-03-01T15:00:00Z")))
        )
      )
      _ <- Runtime
        .create(opts)
        .use(runtime =>
          runtime.invoke(StampClockHandler, StampClockCommand(), clientReqId = ClientReqId("app"))
        )
    yield assertOneInstant(observed)

  private def assertOneInstant(observed: ObservedInstants): Unit =
    val instantsSeenByValidate = observed.instantsSeenByValidate.asScala.toList
    assertEquals(instantsSeenByValidate.size, 1)
    assertEquals(
      observed.instantsSeenByHandle.asScala.toList,
      List.fill(2)(instantsSeenByValidate.head)
    )

final class TickingClock(start: Instant) extends SystemClock:
  private val readCount = new AtomicLong(0)
  override def now_!()(using ReadEffect): Instant =
    start.plusSeconds(readCount.getAndIncrement())

final class ObservedInstants:
  val instantsSeenByValidate = new ConcurrentLinkedQueue[Instant]()
  val instantsSeenByHandle = new ConcurrentLinkedQueue[Instant]()

case class ClockAppSchema()

final case class ClockAppPorts(clock: Clock = SystemClock)

final case class StampClockCommand() derives MarcelCodec

object StampClockCommand extends CommandSpec[ClockAppSchema, Unit, StampClockCommand, Unit]:
  def access: AccessRule[ClockAppSchema, Unit, StampClockCommand, Unit] =
    AccessRule.public[ClockAppSchema, StampClockCommand]
  def validate(
      args: StampClockCommand,
      db: TypedDb[ClockAppSchema],
      clock: Clock
  ): List[OperationError] =
    val _ = ClockApp.observed.instantsSeenByValidate.add(clock.now_!())
    Nil
  def optimisticHint(args: StampClockCommand, db: TypedDb[ClockAppSchema]): List[EventDraft] = Nil

object StampClockHandler
    extends CommandHandler[ClockAppSchema, Unit, ClockAppPorts, StampClockCommand, Unit](
      StampClockCommand
    ):
  def handle(args: StampClockCommand, proof: Unit, ports: ClockAppPorts)(using
      db: TypedDb[ClockAppSchema]
  ): Either[OperationError, List[EventDraft]] =
    val _ = ClockApp.observed.instantsSeenByHandle.add(ports.clock.now_!())
    val _ = ClockApp.observed.instantsSeenByHandle.add(ports.clock.now_!())
    Right(Nil)

object ClockAppReadPolicy extends ReadPolicy[ClockAppSchema]:
  type AuthContext = Unit
  def buildAuthContext(@annotation.unused actor: Option[User])(using
      db: TypedDb[ClockAppSchema]
  ): Unit = ()
  def rules: ReadRules[ClockAppSchema, Unit] = ReadRules.exhaustive[ClockAppSchema, Unit]()

object ClockAppAccess:
  given DeclaredAccess = DeclaredAccess.inviteOnly

import ClockAppAccess.given

object ClockApp
    extends MarcelApp[ClockAppSchema, Unit, ClockAppPorts, ClockAppPorts, Tuple1[
      StampClockHandler.type
    ]]:
  val observed: ObservedInstants = new ObservedInstants
  val name: String = "command-clock"
  val dbPath: java.nio.file.Path = java.nio.file.Paths.get("target", "command-clock", "app.db")
  val commandPorts: ClockAppPorts = ClockAppPorts()
  val ports: ClockAppPorts = ClockAppPorts()
  val handlers: Tuple1[StampClockHandler.type] = Tuple1(StampClockHandler)
  override val readPolicy: ReadPolicy.Aux[ClockAppSchema, Unit] = ClockAppReadPolicy
  override val writePolicy: WriteRules[ClockAppSchema, Unit] =
    WriteRules.exhaustive[ClockAppSchema, Unit]()
  override val invariants: InvariantSet = Invariants.exhaustive[ClockAppSchema]()
