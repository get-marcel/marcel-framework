package marcel.test

import cats.effect.IO
import cats.effect.kernel.Ref
import cats.effect.std.{AtomicCell, Dispatcher, Queue}
import cats.effect.unsafe.implicits.global
import marcel.interop.{PortName, RequestPort, SubscriptionPort}
import munit.FunSuite
import tyrian.Sub
import tyrian.runtime.TyrianRuntime

import scala.concurrent.duration.DurationInt

enum EchoCommand:
  case Ping(payload: String)

enum EchoReply:
  case Pong(payload: String)

enum EchoMsg:
  case Answered(reply: EchoReply)

object EchoPort extends RequestPort[EchoCommand, EchoReply]:
  protected def handle(command: EchoCommand): IO[EchoReply] =
    IO(command match
      case EchoCommand.Ping(payload) => EchoReply.Pong(payload))

object EagerPort extends RequestPort[Unit, Int]:
  private val calls = java.util.concurrent.atomic.AtomicInteger(0)

  def callCount: Int = calls.get()

  protected def handle(command: Unit): IO[Int] = IO.pure(calls.incrementAndGet())

object TrackedSource extends SubscriptionPort[Int]:
  val lifetimeSignals: Ref[IO, List[String]] = Ref.unsafe[IO, List[String]](Nil)

  protected def start(emit: Int => Unit): IO[IO[Unit]] =
    lifetimeSignals.update(_ :+ "started") *> IO(emit(42))
      .as(lifetimeSignals.update(_ :+ "released"))

class PortSpec extends FunSuite:
  private given scala.concurrent.ExecutionContext = munitExecutionContext

  private def awaitLifetime(expected: List[String]): IO[Unit] =
    TrackedSource.lifetimeSignals.get
      .flatMap:
        case signals if signals == expected => IO.unit
        case _ => IO.sleep(10.millis) *> awaitLifetime(expected)
      .timeout(2.seconds)

  test("building the Cmd does not run handle, so an eager browser call stays out of update"):
    val cmd = EagerPort.request(())(identity)
    assertEquals(EagerPort.callCount, 0)
    cmd match
      case tyrian.Cmd.Run(task, _) =>
        task.unsafeToFuture().map(_ => assertEquals(EagerPort.callCount, 1))
      case other => fail(s"expected a Cmd.Run, got $other")

  test("request runs handle and turns its reply into the caller's own message"):
    EchoPort.request(EchoCommand.Ping("one"))(EchoMsg.Answered(_)) match
      case tyrian.Cmd.Run(task, toMessage) =>
        task
          .unsafeToFuture()
          .map(reply => assertEquals(toMessage(reply), EchoMsg.Answered(EchoReply.Pong("one"))))
      case other => fail(s"expected a Cmd.Run, got $other")

  test("a subscription port is one Sub under an identity derived from the object name"):
    assertEquals(TrackedSource.portName.value, "port/tracked-source")
    TrackedSource.subscribe match
      case Sub.Observe(id, _, _) => assertEquals(id, "port/tracked-source")
      case other => fail(s"expected a single observable subscription, got $other")

  test("subscribing starts the port and dropping the subscription releases it"):
    val result: IO[Unit] = Dispatcher
      .sequential[IO]
      .use: dispatcher =>
        for
          current <- AtomicCell[IO].of(List.empty[(String, IO[Unit])])
          messages <- Queue.unbounded[IO, Int]
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(
            TrackedSource.subscribe
          )
          _ <- awaitLifetime(List("started"))
          delivered <- messages.take.timeout(2.seconds)
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(Sub.None)
          _ <- awaitLifetime(List("started", "released"))
        yield assertEquals(delivered, 42)

    result.unsafeToFuture()

  test("port identities are derived from the declaration, not the enclosing package"):
    assertEquals(
      PortName.fromObjectClassName("app.GeolocationPort$").value,
      "port/geolocation-port"
    )
    assertEquals(PortName.fromObjectClassName("app.Outer$Inner$").value, "port/outer-inner")
    assertEquals(PortName.Prefix, "port/")
