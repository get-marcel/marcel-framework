package marcel.server

import marcel.auth.{AuthMiddleware, JwtCodec}
import marcel.runtime.{MarcelLog, OtherMachine}
import marcel.runtime.store.MachineAddress

import cats.effect.std.Supervisor
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import fs2.concurrent.{Signal, SignallingRef}
import io.circe.parser.decode
import org.http4s.*
import org.http4s.headers.{`Content-Length`, Authorization}
import org.typelevel.ci.CIString

import scala.concurrent.duration.*

/** Hands the app over to its next machine without refusing a request. This machine stops writing
  * and goes on with reads. A write waits until the next machine serves, and from then on the Fly
  * proxy sends it every request again (`fly-replay`).
  */
private[marcel] final class WriterHandoff private (
    appName: Option[String],
    writer: WriterHandoff.Writer,
    secret: Array[Byte],
    state: SignallingRef[IO, WriterHandoff.State],
    supervisor: Supervisor[IO],
    leaseLookEvery: FiniteDuration
):
  import WriterHandoff.*

  /** True once the next machine serves, so that open connections move there too. */
  def isHandedOver: Signal[IO, Boolean] = state.map {
    case State.HandedOver(_) => true
    case State.Here | State.HandingOver(_) => false
  }

  def apply(app: HttpApp[IO]): HttpApp[IO] = HttpApp { request =>
    if request.method == Method.POST && request.uri.path.renderString == OtherMachine.HandoffPath
    then start(request)
    else
      state.get.flatMap {
        case State.Here =>
          app.run(request).flatMap(whenRefused(request, _)(refusal => IO.pure(refusal)))
        case State.HandedOver(next) => IO.pure(replayTo(next, request))
        case State.HandingOver(_) if request.isChunked || isTooLargeToReplay(request) =>
          app.run(request)
        case State.HandingOver(_) =>
          // The body is read twice if the refused write runs here after all.
          request.toStrict(Some(MaxReplayedBytes)).flatMap { kept =>
            app.run(kept).flatMap(whenRefused(kept, _)(_ => app.run(kept)))
          }
      }
  }

  /** A refused write was not applied, so it can run again, here or on the next machine. */
  private def whenRefused(request: Request[IO], response: Response[IO])(
      runHere: Response[IO] => IO[Response[IO]]
  ): IO[Response[IO]] =
    if !WriteRefusal.isIn(response) then IO.pure(response)
    else
      val settled = state.discrete.collectFirst {
        case State.Here => runHere(response)
        case State.HandedOver(next) => IO.pure(replayTo(next, request))
      }
      settled.compile.lastOrError.flatten.timeoutTo(MaxWait, IO.pure(response))

  private def isTooLargeToReplay(request: Request[IO]): Boolean =
    request.headers.get[`Content-Length`].exists(_.length > MaxReplayedBytes)

  private def replayTo(next: MachineAddress, request: Request[IO]): Response[IO] =
    if isTooLargeToReplay(request) then WriteRefusal.reloading
    else
      Response[IO](Status.Ok)
        .putHeaders(Header.Raw(CIString("fly-replay"), s"instance=${next.flyMachineId}"))

  private def start(request: Request[IO]): IO[Response[IO]] =
    if !isFromOtherMachine(request) then IO.pure(Response[IO](Status.Unauthorized))
    else
      request.as[String].map(decode[MachineAddress](_)).flatMap {
        case Left(_) => IO.pure(Response[IO](Status.BadRequest))
        case Right(machine) =>
          state
            .modify {
              case State.Here =>
                (State.HandingOver(machine), supervisor.supervise(handOver).void)
              case State.HandingOver(_) => (State.HandingOver(machine), IO.unit)
              case handedOver: State.HandedOver => (handedOver, IO.unit)
            }
            .flatten
            .as(Response[IO](Status.Accepted))
      }

  private def isFromOtherMachine(request: Request[IO]): Boolean =
    request.headers
      .get[Authorization]
      .collect { case Authorization(Credentials.Token(AuthScheme.Bearer, token)) => token }
      .flatMap(JwtCodec.verify(secret, _).toOption)
      .exists(claims => AuthMiddleware.supervisorProof(claims.userId).isDefined)

  private def handOver: IO[Unit] =
    line("handoff: the next machine is ready; writes wait for it") *>
      writer.quiesce.handleErrorWith(error => line(s"handoff: could not stop writing: $error")) *>
      awaitNext

  private def nextMachine: IO[Option[MachineAddress]] = state.get.map {
    case State.HandingOver(next) => Some(next)
    case State.Here | State.HandedOver(_) => None
  }

  private def awaitNext: IO[Unit] =
    def awaitWriter: IO[MachineAddress] =
      nextMachine
        .flatMap(_.filterA(writer.isOtherWriter))
        .flatMap(_.fold(IO.sleep(PollEvery) *> awaitWriter)(IO.pure))
    // The next machine takes the lease at once and renews it while it lives.
    def awaitFreeLease: IO[Unit] =
      IO.sleep(leaseLookEvery) *> writer.isLeaseFree
        .handleError(_ => false)
        .ifM(IO.unit, awaitFreeLease)
    awaitWriter.race(awaitFreeLease).flatMap {
      case Left(machine) =>
        state.set(State.HandedOver(machine)) *> line("handoff: the next machine serves the app")
      case Right(()) =>
        line("handoff: the next machine is gone; taking the app back") *>
          writer.unquiesce
            .handleErrorWith(error => line(s"handoff: could not take it back: $error").as(false))
            .ifM(state.set(State.Here), awaitNext)
    }

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)

private[marcel] object WriterHandoff:
  /** Where the app is written. */
  private enum State:
    case Here
    case HandingOver(next: MachineAddress)
    case HandedOver(next: MachineAddress)

  /** What the handoff does with this machine's runtime, and asks of the next machine. */
  final case class Writer(
      quiesce: IO[Unit],
      unquiesce: IO[Boolean],
      isLeaseFree: IO[Boolean],
      isOtherWriter: MachineAddress => IO[Boolean]
  )

  private val PollEvery = 50.millis
  private val LeaseLookEvery = 5.seconds

  // The Fly proxy closes a request that is idle for 60 seconds.
  private val MaxWait = 45.seconds

  // The Fly proxy does not send a larger request again.
  private val MaxReplayedBytes = 1_000_000L

  def create(
      appName: Option[String],
      writer: Writer,
      secret: Array[Byte],
      leaseLookEvery: FiniteDuration = LeaseLookEvery
  ): Resource[IO, WriterHandoff] =
    for
      supervisor <- Supervisor[IO](await = false)
      state <- Resource.eval(SignallingRef.of[IO, State](State.Here))
    yield WriterHandoff(appName, writer, secret, state, supervisor, leaseLookEvery)
