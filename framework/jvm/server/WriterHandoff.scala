package marcel.server

import marcel.auth.{AuthMiddleware, JwtCodec}
import marcel.contracts.{AppServedContract, HandoffStatus, SupervisorControlContract}
import marcel.runtime.{HandoffTiming, MarcelLog, WriterResumption}
import marcel.runtime.store.{LeaseBody, MachineAddress}
import marcel.write.InteractiveWrite

import cats.effect.std.{Semaphore, Supervisor}
import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import fs2.concurrent.{Signal, SignallingRef}
import fs2.{Chunk, Stream}
import org.http4s.*
import org.http4s.headers.`Content-Length`
import org.typelevel.ci.CIString

import scala.concurrent.duration.*

/** Hands the app over to its next machine; writes wait meanwhile. */
private[marcel] final class WriterHandoff private (
    appName: Option[String],
    self: MachineAddress,
    writer: WriterHandoff.Writer,
    secret: Array[Byte],
    timing: WriterHandoff.Timing,
    state: SignallingRef[IO, WriterHandoff.State],
    hasProxyRequests: Ref[IO, Boolean],
    lastStatusFailure: Ref[IO, Option[String]],
    roomForBodies: Semaphore[IO],
    supervisor: Supervisor[IO]
):
  import WriterHandoff.*

  /** True while open screens must connect again, through the Fly proxy. */
  def shouldScreensReconnect: Signal[IO, Boolean] = state.map {
    case _: State.AllMoved | State.Ending => true
    case State.WritesMoved(_, _, areScreensLeaving) => areScreensLeaving
    case State.Here | State.Asked | State.HandingOver => false
  }

  /** `logged` logs the requests, except the frequent ones between machines. */
  def apply(app: HttpApp[IO], logged: HttpApp[IO] => HttpApp[IO]): HttpApp[IO] =
    val answered = logged(HttpApp(answer(app, _)))
    ConnectionReuse(
      HttpApp(request =>
        IO.whenA(isFromProxy(request))(hasProxyRequests.set(true)) *>
          handoffRoutes(request).getOrElseF(answered(request))
      )
    )

  private def answer(app: HttpApp[IO], request: Request[IO]): IO[Response[IO]] =
    IO.monotonic.map(_ + MaxHold).flatMap { holdUntil =>
      def run(incoming: Request[IO], repeatable: IO[Option[Request[IO]]]): IO[Response[IO]] =
        app.run(incoming).flatMap { response =>
          if WriteRefusal.isIn(response) then
            (stateAfterHandover(holdUntil), repeatable).flatMapN {
              case (State.Here | State.Asked, Some(again)) => app.run(again)
              case (Moved(next), again) if again.isDefined || isKnownToFit(request) =>
                IO.pure(replayTo(next, request))
              case _ => IO.pure(response)
            }
          else IO.pure(response)
        }
      state.get.flatMap {
        case State.Asked if !isRead(request) =>
          hasRoomFor(request).use {
            case true => KeptBody.of(request).flatMap(kept => run(kept.request, kept.repeatable))
            case false => run(request, IO.pure(None))
          }
        case State.HandingOver | _: State.WritesMoved if !isRead(request) =>
          hasRoomFor(request).use {
            case false => IO.pure(WriteRefusal.reloading)
            case true =>
              whole(request).flatMap {
                case None => IO.pure(WriteRefusal.reloading)
                case Some(again) =>
                  state.get.flatMap {
                    case Moved(next) => IO.pure(replayTo(next, request))
                    case _ => run(again, IO.pure(Some(again)))
                  }
              }
          }
        case State.AllMoved(next) if !isRead(request) || isFromProxy(request) =>
          whole(request).map(_.fold(WriteRefusal.reloading)(_ => replayTo(next, request)))
        case _ => run(request, IO.pure(Option.when(isRead(request))(request)))
      }
    }

  private def hasRoomFor(request: Request[IO]): Resource[IO, Boolean] =
    val most = MaxReplayedBytes + 1L
    val bytes = if request.isChunked then most else request.contentLength.fold(0L)(_.min(most))
    Resource.make(roomForBodies.tryAcquireN(bytes))(IO.whenA(_)(roomForBodies.releaseN(bytes)))

  private def stateAfterHandover(until: FiniteDuration): IO[State] =
    IO.monotonic.flatMap(now =>
      state.discrete
        .filter(_ != State.HandingOver)
        .head
        .compile
        .lastOrError
        .timeoutTo((until - now).max(Duration.Zero), state.get)
    )

  private val handoffRoutes: HttpRoutes[IO] =
    def authorize(token: String): Either[Unit, Unit] =
      Either.cond(isFromOtherMachine(token), (), ())
    AppServedContract.routes(
      List(
        SupervisorControlContract.handoff
          .serverSecurityLogicPure(authorize)
          .serverLogicSuccess(_ => _ => start),
        SupervisorControlContract.handoffStatus
          .serverSecurityLogicPure(authorize)
          .serverLogicSuccess(_ =>
            _ => (writer.isWriter, hasProxyRequests.get).mapN(HandoffStatus(_, _))
          )
      )
    )

  private def isFromOtherMachine(token: String): Boolean =
    JwtCodec
      .verify(secret, token)
      .toOption
      .exists(claims => AuthMiddleware.supervisorProof(claims.userId).isDefined)

  private def start: IO[Unit] =
    state
      .modify {
        case State.Here => (State.Asked, supervisor.supervise(handOver).void)
        case other => (other, IO.unit)
      }
      .flatten
      .uncancelable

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
      case Right(None) if freeLooks < HandoffTiming.MaxFreeLooks =>
        serveReadsAgain *> lookAgain *> followLease(freeLooks + 1)
      case Right(None) => takeBack
      case Right(Some(lease)) =>
        lease.machine match
          case Some(holder) if holder.isSameMachine(self) => takeBack
          case Some(holder) => moveTo(holder) *> followLease()
          case None => serveReadsAgain *> lookAgain *> followLease()
    }

  private def moveTo(next: MachineAddress): IO[Unit] =
    def pollUntil(end: FiniteDuration): IO[Unit] =
      moveFurther(next) *> IO.sleep(PollEvery) *>
        IO.monotonic.flatMap(now => IO.whenA(now < end)(pollUntil(end)))
    state.get.flatMap {
      case State.AllMoved(`next`) => IO.sleep(timing.leaseLookEvery) *> comeBackIfGone(next)
      case _ => IO.monotonic.flatMap(now => pollUntil(end = now + timing.leaseLookEvery))
    }

  private def moveFurther(next: MachineAddress): IO[Unit] =
    val id = next.flyMachineId.value
    (statusOf(next), state.get, IO.monotonic).flatMapN {
      case (Some(HandoffStatus(true, true)), State.WritesMoved(`next`, _, _), _) =>
        state.set(State.AllMoved(next)) *> line(s"handoff: machine $id answers every request")
      case (Some(HandoffStatus(true, false)), State.WritesMoved(`next`, since, isLeaving), now) =>
        if isLeaving then state.set(State.WritesMoved(next, since = now))
        else
          IO.whenA(now - since >= timing.maxScreensHere)(
            state.set(State.WritesMoved(next, since, areScreensLeaving = true)) *>
              line(s"handoff: the proxy has not reached machine $id; open screens connect again")
          )
      case (Some(HandoffStatus(true, _)), State.HandingOver, now) =>
        state.set(State.WritesMoved(next, since = now)) *>
          line(s"handoff: machine $id writes the app")
      case (_, Moved(`next`), _) => comeBackIfGone(next)
      case _ => serveReadsAgain
    }

  private def statusOf(next: MachineAddress): IO[Option[HandoffStatus]] =
    writer
      .statusOf(next)
      .flatTap { status =>
        val failure = status.left.toOption.map(_.toString)
        lastStatusFailure
          .getAndSet(failure)
          .flatMap(last =>
            failure
              .filterNot(last.contains)
              .traverse_(reason =>
                line(s"handoff: machine ${next.flyMachineId.value} does not say its state: $reason")
              )
          )
      }
      .map(_.toOption)

  private def comeBackIfGone(next: MachineAddress): IO[Unit] =
    val isGone = statusOf(next).map(!_.exists(_.isWriter))
    val isStillGone = IO.sleep(timing.leaseLookEvery) *> isGone
    isGone.ifM(isStillGone, IO.pure(false)).ifM(serveReadsAgain, IO.unit)

  private def serveReadsAgain: IO[Unit] =
    state.modify {
      case Moved(next) =>
        val reason = s"machine ${next.flyMachineId.value} does not serve the app"
        (State.HandingOver, line(s"handoff: $reason; reads are answered here, and writes wait"))
      case other => (other, IO.unit)
    }.flatten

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

    case HandingOver

    /** `next` writes, and reads stay here until the Fly proxy reaches it. */
    case WritesMoved(
        next: MachineAddress,
        since: FiniteDuration,
        areScreensLeaving: Boolean = false
    )
    case AllMoved(next: MachineAddress)

    /** Only a new boot can write the app again. */
    case Ending

  private object Moved:
    def unapply(state: State): Option[MachineAddress] = state match
      case State.WritesMoved(next, _, _) => Some(next)
      case State.AllMoved(next) => Some(next)
      case State.Here | State.Asked | State.HandingOver | State.Ending => None

  final case class Writer(
      isWriter: IO[Boolean],
      pauseJobs: FiniteDuration => Resource[IO, Boolean],
      quiesce: IO[Unit],
      takeBack: IO[WriterResumption],
      liveLease: IO[Option[LeaseBody]],
      statusOf: MachineAddress => IO[Either[Throwable, HandoffStatus]],
      endProcess: Throwable => IO[Unit]
  )

  final case class Timing(
      leaseLookEvery: FiniteDuration = HandoffTiming.LeaseLookEvery,
      // A command can wait for the effect of a job that is held.
      maxJobWait: FiniteDuration = 20.seconds,
      maxScreensHere: FiniteDuration = 1.minute
  )

  private val PollEvery = 100.millis

  // The refusal must reach the browser while it still sends the write again.
  private val MaxHold = InteractiveWrite.Deadline - 5.seconds

  // The Fly proxy does not send a larger request again.
  private val MaxReplayedBytes = 1_000_000

  private val MaxHeldBytes = 32L * (MaxReplayedBytes + 1L)

  // Fly's health checks and the app's machines do not send it.
  private val ProxyHeader = CIString("Fly-Forwarded-Port")

  private def isRead(request: Request[IO]): Boolean =
    request.method == Method.GET || request.method == Method.HEAD

  private def isFromProxy(request: Request[IO]): Boolean =
    request.headers.get(ProxyHeader).isDefined

  private def isKnownToFit(request: Request[IO]): Boolean =
    !request.isChunked &&
      request.headers.get[`Content-Length`].forall(_.length <= MaxReplayedBytes)

  /** The request with its body in memory, unless the proxy cannot replay it. */
  private def whole(request: Request[IO]): IO[Option[Request[IO]]] =
    request.body.take(MaxReplayedBytes + 1L).compile.to(Chunk).map { body =>
      Option.when(body.size <= MaxReplayedBytes)(request.withBodyStream(Stream.chunk(body)))
    }

  private def replayTo(next: MachineAddress, request: Request[IO]): Response[IO] =
    // A caller that does not pass the proxy must not take it for a done write.
    val answer =
      if isRead(request) && isFromProxy(request) then Response[IO](Status.Ok)
      else WriteRefusal.reloading
    answer.putHeaders(
      Header.Raw(CIString("fly-replay"), s"instance=${next.flyMachineId.value}")
    )

  /** `repeatable` has the body again, once it was read and if it fits. */
  private final case class KeptBody(request: Request[IO], repeatable: IO[Option[Request[IO]]])

  private object KeptBody:
    def of(request: Request[IO]): IO[KeptBody] =
      (Ref.of[IO, Chunk[Byte]](Chunk.empty), Ref.of[IO, Boolean](false)).mapN { (kept, isRead) =>
        val body = request.body.chunks
          .evalTap(chunk =>
            kept.update(read => if read.size > MaxReplayedBytes then read else read ++ chunk)
          )
          .unchunks ++ Stream.exec(isRead.set(true))
        KeptBody(
          request.withBodyStream(body),
          (kept.get, isRead.get).mapN((read, isWhole) =>
            Option.when(isWhole && read.size <= MaxReplayedBytes)(
              request.withBodyStream(Stream.chunk(read))
            )
          )
        )
      }

  /** Completes `fatalSignal`, and runs `halt` if the process outlives it. */
  def endProcess(fatalSignal: Option[Deferred[IO, Throwable]], halt: IO[Unit])(
      cause: Throwable
  ): IO[Unit] =
    // A detached fiber, since the end of the process cancels the others.
    (IO.sleep(HandoffTiming.MaxProcessEnd) *> halt).start *>
      fatalSignal.traverse_(_.complete(cause))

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
      hasProxyRequests <- Resource.eval(Ref.of[IO, Boolean](false))
      lastStatusFailure <- Resource.eval(Ref.of[IO, Option[String]](None))
      roomForBodies <- Resource.eval(Semaphore[IO](MaxHeldBytes))
    yield WriterHandoff(
      appName,
      self,
      writer,
      secret,
      timing,
      state,
      hasProxyRequests,
      lastStatusFailure,
      roomForBodies,
      supervisor
    )
