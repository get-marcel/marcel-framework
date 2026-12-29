package marcel.server

import marcel.auth.{AuthMiddleware, JwtCodec}
import marcel.contracts.{AppServedContract, SupervisorControlContract}
import marcel.runtime.{MarcelLog, WriterResumption}
import marcel.runtime.store.{LeaseBody, MachineAddress}

import cats.effect.std.Supervisor
import cats.effect.{IO, Resource}
import fs2.concurrent.{Signal, SignallingRef}
import org.http4s.*
import org.http4s.headers.`Content-Length`
import org.typelevel.ci.CIString

import scala.concurrent.duration.*

/** Hands the app over to its next machine without refusing a request. This machine stops writing
  * and goes on with reads. A write waits until the next machine serves, and from then on the Fly
  * proxy sends it every request again (`fly-replay`). While another machine has the app, this one
  * watches the lease: when nobody holds it, this machine writes the app again, or ends if only a
  * new boot can do that.
  */
private[marcel] final class WriterHandoff private (
    appName: Option[String],
    self: MachineAddress,
    writer: WriterHandoff.Writer,
    secret: Array[Byte],
    timing: WriterHandoff.Timing,
    state: SignallingRef[IO, WriterHandoff.State],
    supervisor: Supervisor[IO]
):
  import WriterHandoff.*

  /** True while this machine does not serve the app, so that open connections move. */
  def isHandedOver: Signal[IO, Boolean] = state.map {
    case _: State.HandedOver | State.Ending => true
    case State.Here | State.Asked | State.HandingOver => false
  }

  def apply(app: HttpApp[IO]): HttpApp[IO] =
    HttpApp(request => handoffRoute(request).getOrElseF(answer(app, request)))

  private def answer(app: HttpApp[IO], request: Request[IO]): IO[Response[IO]] =
    state.get.flatMap {
      case State.Here | State.Asked | State.Ending =>
        // The app has read the body, so a refused write cannot run here again.
        app
          .run(request)
          .flatMap(refusal =>
            whenRefused(refusal)(IO.pure(refusal), canReplay = isKnownToFit(request))
          )
      case State.HandingOver | _: State.HandedOver =>
        inMemory(request).flatMap {
          case None => IO.pure(WriteRefusal.reloading)
          case Some(kept) =>
            state.get.flatMap {
              case State.HandedOver(next) => IO.pure(replayTo(next))
              case _ => app.run(kept).flatMap(whenRefused(_)(app.run(kept), canReplay = true))
            }
        }
    }

  // A refused write was not applied, so it can run again.
  private def whenRefused(
      response: Response[IO]
  )(runHere: IO[Response[IO]], canReplay: Boolean): IO[Response[IO]] =
    if !WriteRefusal.isIn(response) then IO.pure(response)
    else
      settled.flatMap {
        case State.Here | State.Asked => runHere
        case State.HandedOver(next) if canReplay => IO.pure(replayTo(next))
        case _ => IO.pure(response)
      }

  private def settled: IO[State] =
    state.discrete
      .filter(_ != State.HandingOver)
      .head
      .compile
      .lastOrError
      .timeoutTo(MaxWait, state.get)

  private def isKnownToFit(request: Request[IO]): Boolean =
    !request.isChunked &&
      request.headers.get[`Content-Length`].forall(_.length <= MaxReplayedBytes)

  /** `None` for a body that the proxy cannot send again. */
  private def inMemory(request: Request[IO]): IO[Option[Request[IO]]] =
    request.body.take(MaxReplayedBytes + 1).compile.to(fs2.Chunk).map { body =>
      Option.when(body.size <= MaxReplayedBytes)(request.withBodyStream(fs2.Stream.chunk(body)))
    }

  private def replayTo(next: MachineAddress): Response[IO] =
    Response[IO](Status.Ok)
      .putHeaders(Header.Raw(CIString("fly-replay"), s"instance=${next.flyMachineId}"))

  private val handoffRoute: HttpRoutes[IO] =
    AppServedContract.routes(
      List(
        SupervisorControlContract.handoff
          .serverSecurityLogicPure(token => Either.cond(isFromOtherMachine(token), (), ()))
          .serverLogicSuccess(_ => _ => start)
      )
    )

  private def isFromOtherMachine(token: String): Boolean =
    JwtCodec
      .verify(secret, token)
      .toOption
      .exists(claims => AuthMiddleware.supervisorProof(claims.userId).isDefined)

  private def start: IO[Unit] =
    state.modify {
      case State.Here => (State.Asked, supervisor.supervise(handOver).void)
      case other => (other, IO.unit)
    }.flatten

  private def handOver: IO[Unit] =
    line("handoff: the next machine is ready; running jobs finish first") *>
      writer
        .pauseJobs(timing.maxJobWait)
        .use {
          case false => IO.pure(false)
          case true =>
            line("handoff: writes wait for the next machine") *>
              state.set(State.HandingOver) *>
              writer.quiesce
                .handleErrorWith(error => line(s"handoff: could not stop writing: $error"))
                .as(true)
        }
        .ifM(
          followLease(),
          // Jobs that wait get as much time as the hold took from them.
          line("handoff: a job still runs, so the app stays here for now") *>
            IO.sleep(timing.maxJobWait) *> state.set(State.Here)
        )

  /** Ends once this machine writes the app again, or never can. */
  private def followLease(freeLooks: Int = 0): IO[Unit] =
    val lookAgain = IO.sleep(timing.leaseLookEvery)
    writer.liveLease.attempt.flatMap {
      case Left(error) =>
        line(s"handoff: could not read the lease: $error") *> lookAgain *> followLease()
      case Right(None) if freeLooks < MaxFreeLooks => lookAgain *> followLease(freeLooks + 1)
      case Right(None) => takeBack
      case Right(Some(lease)) =>
        lease.machine match
          case Some(holder) if holder == self => takeBack
          case Some(holder) => moveTo(holder) *> followLease()
          case None => lookAgain *> followLease()
    }

  /** Returns when `next` serves, or when it is time to look at the lease. */
  private def moveTo(next: MachineAddress): IO[Unit] =
    def awaitService(until: FiniteDuration): IO[Boolean] =
      writer
        .isServedBy(next)
        .ifM(
          IO.pure(true),
          IO.monotonic.flatMap(now =>
            if now >= until then IO.pure(false)
            else IO.sleep(PollEvery) *> awaitService(until)
          )
        )
    state.get.flatMap {
      case State.HandedOver(`next`) => IO.sleep(timing.leaseLookEvery)
      case _ =>
        IO.monotonic
          .flatMap(now => awaitService(until = now + timing.leaseLookEvery))
          .ifM(
            state.set(State.HandedOver(next)) *>
              line(s"handoff: machine ${next.flyMachineId} serves the app"),
            IO.unit
          )
    }

  private def takeBack: IO[Unit] =
    line("handoff: no other machine has the app; taking it back") *>
      writer.takeBack
        .handleErrorWith(error =>
          line(s"handoff: could not take it back: $error").as(WriterResumption.NotYet)
        )
        .flatMap {
          case WriterResumption.Resumed => state.set(State.Here)
          case WriterResumption.NotYet => IO.sleep(timing.leaseLookEvery) *> followLease()
          case WriterResumption.LogMovedOn =>
            val reason = "another machine wrote the app and is gone; this process ends, and the " +
              "next boot reads what it wrote"
            line(s"handoff: $reason") *> state.set(State.Ending) *>
              writer.endProcess(IllegalStateException(reason))
        }

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)

private[marcel] object WriterHandoff:
  private enum State:
    case Here

    /** The next machine is ready; this one writes until its jobs finish. */
    case Asked

    /** Nobody serves writes. */
    case HandingOver
    case HandedOver(next: MachineAddress)

    /** Only a new boot can write the app again. */
    case Ending

  /** What the handoff does with this machine's runtime, and asks of the next machine. */
  final case class Writer(
      pauseJobs: FiniteDuration => Resource[IO, Boolean],
      quiesce: IO[Unit],
      takeBack: IO[WriterResumption],
      liveLease: IO[Option[LeaseBody]],
      isServedBy: MachineAddress => IO[Boolean],
      endProcess: Throwable => IO[Unit]
  )

  final case class Timing(
      leaseLookEvery: FiniteDuration = 1.second,
      maxJobWait: FiniteDuration = 1.minute
  )

  private val PollEvery = 50.millis

  // The next machine needs a moment to see that the lease is free.
  private val MaxFreeLooks = 5

  // The Fly proxy closes a request that is idle for 60 seconds.
  private val MaxWait = 45.seconds

  // The Fly proxy does not send a larger request again.
  private val MaxReplayedBytes = 1_000_000L

  def create(
      appName: Option[String],
      self: MachineAddress,
      writer: Writer,
      secret: Array[Byte],
      timing: Timing = Timing()
  ): Resource[IO, WriterHandoff] =
    for
      supervisor <- Supervisor[IO](await = false)
      state <- Resource.eval(SignallingRef.of[IO, State](State.Here))
    yield WriterHandoff(appName, self, writer, secret, timing, state, supervisor)
