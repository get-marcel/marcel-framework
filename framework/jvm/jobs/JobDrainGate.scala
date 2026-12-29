package marcel.jobs

import java.time.Instant

import cats.effect.{Deferred, IO, Ref as CatsRef, Resource}
import cats.syntax.all.*
import marcel.runtime.WallClock

import scala.math.Ordering.Implicits.infixOrderingOps

/** Disposable process-local admission gate for automatic stop/reload handshakes.
  *
  * A lane enters before it selects work and leaves only after dispatch finishes. Temporary drains
  * reject new entries/claims while the supervisor waits for existing lanes; permanent closure is
  * used by the one-way reload quiesce. Durable job state and lease fences remain authoritative.
  */
final class JobDrainGate private (
    state: CatsRef[IO, JobDrainGate.State],
    wakeWorker: CatsRef[IO, IO[Unit]],
    clock: IO[Instant]
):
  import JobDrainGate.*

  /** Register the worker's coalesced wake signal. Releasing/expiring a temporary drain must wake a
    * coordinator that may otherwise be sleeping with already-ready rows and no index deadline.
    */
  def registerWake(wake: IO[Unit]): Resource[IO, Unit] =
    Resource.make(wakeWorker.getAndSet(wake))(wakeWorker.set).void

  /** Enter a job lane. `false` means a hold or reload quiesce owns admission. Expired temporary
    * holds reopen lazily and notify the coordinator.
    */
  def tryEnter: IO[Boolean] = tryEnter(Work.Job).map(_ == Admission.Accepted)

  /** Enter an external durable-write operation, which a hold of the jobs alone admits. */
  private[marcel] def tryEnterWrite: IO[Admission] = tryEnter(Work.Write)

  private def tryEnter(work: Work): IO[Admission] =
    clock.flatMap { now =>
      state
        .modify { current =>
          val (live, reopened) = reopenExpired(current, now)
          live.mode match
            case Mode.Open => (live.entered(work), (Admission.Accepted, reopened))
            case hold: Mode.Temporary if work == Work.Write && hold.admitsWrites =>
              (live.entered(work), (Admission.Accepted, reopened))
            case _: Mode.Temporary => (live, (Admission.TemporarilyClosed, reopened))
            case Mode.Permanent => (live, (Admission.PermanentlyClosed, reopened))
        }
        .flatTap { case (_, reopened) => if reopened then signalWorker else IO.unit }
        .map(_._1)
    }

  /** Release exactly one admitted job lane. A waiter completes when the work it waits for is done.
    */
  def leave: IO[Unit] = leave(Work.Job)

  /** Release exactly one admitted write. */
  private[marcel] def leaveWrite: IO[Unit] = leave(Work.Write)

  private def leave(work: Work): IO[Unit] =
    state
      .modify { current =>
        if current.countOf(work) <= 0 then
          (current, Left(new IllegalStateException("job drain work count underflow")))
        else
          val left = current.left(work)
          val (done, waiting) = left.waiters.partition((_, waiter) => left.isDone(waiter.awaited))
          (left.copy(waiters = waiting), Right(done.values.map(_.empty).toList))
      }
      .flatMap {
        case Left(error) => IO.raiseError(error)
        case Right(signals) => signals.traverse_(_.complete(()).void)
      }

  /** Install a bounded stop hold. The runtime calls this while holding the durable writer
    * semaphore, establishing a total order with every conditional `JobAttempted` append. With
    * `admitsWrites` it holds and awaits the jobs alone.
    */
  def beginTemporary(holdUntil: Instant, admitsWrites: Boolean = false): IO[Option[Ticket]] =
    val awaited = if admitsWrites then Set(Work.Job) else Work.values.toSet
    clock.flatMap { now =>
      Deferred[IO, Unit].flatMap { empty =>
        state
          .modify { current =>
            val (live, _) = reopenExpired(current, now)
            live.mode match
              // Do not extend a live hold on repeated idle-monitor attempts. A failed scheduler or
              // no-op stop must get a real reopen window rather than returning STOPPING forever.
              case Mode.Permanent | _: Mode.Temporary =>
                (live, Option.empty[(Ticket, Boolean)])
              case Mode.Open =>
                val id = live.generation + 1L
                val ticket = Ticket(id, holdUntil, empty)
                val waiters =
                  if live.isDone(awaited) then live.waiters
                  else live.waiters.updated(id, Waiter(empty, awaited))
                val next = live.copy(
                  mode = Mode.Temporary(id, holdUntil, admitsWrites),
                  generation = id,
                  waiters = waiters
                )
                (next, Some(ticket -> live.isDone(awaited)))
          }
          .flatMap {
            case None => IO.pure(None)
            case Some((ticket, alreadyEmpty)) =>
              (if alreadyEmpty then ticket.empty.complete(()).void else IO.unit).as(Some(ticket))
          }
      }
    }

  /** Reopen only when `ticket` still owns the temporary drain. Stale timeout/cancellation cleanup
    * cannot undo a newer drain or a permanent reload quiesce.
    */
  def releaseTemporary(ticket: Ticket): IO[Unit] =
    state
      .modify { current =>
        current.mode match
          case Mode.Temporary(id, _, _) if id == ticket.id =>
            (
              current.copy(mode = Mode.Open, waiters = current.waiters - id),
              true
            )
          case _ => (current.copy(waiters = current.waiters - ticket.id), false)
      }
      .flatMap(reopened => if reopened then signalWorker else IO.unit)

  /** One-way closure for reload handoff. Returns a signal completed after all previously admitted
    * lanes/writes leave; no new operation can enter.
    */
  def closePermanently: IO[Deferred[IO, Unit]] =
    Deferred[IO, Unit].flatMap { empty =>
      state
        .modify { current =>
          val id = current.generation + 1L
          val waiters =
            if current.activeWork == 0 then current.waiters
            else current.waiters.updated(id, Waiter(empty, Work.values.toSet))
          (
            current.copy(mode = Mode.Permanent, generation = id, waiters = waiters),
            current.activeWork == 0
          )
        }
        .flatTap(alreadyEmpty => if alreadyEmpty then empty.complete(()).void else IO.unit)
        .as(empty)
    }

  /** Claim-time fence. Called from the condition already running under the runtime writer lock.
    */
  def claimsAllowed(now: Instant): IO[Boolean] =
    state
      .modify { current =>
        val (live, reopened) = reopenExpired(current, now)
        (live, (live.mode == Mode.Open, reopened))
      }
      .flatTap { case (_, reopened) => if reopened then signalWorker else IO.unit }
      .map(_._1)

  /** Earliest instant a temporarily-drained coordinator should retry admission. `None` means open
    * or permanently closed; normal index/wake signals cover the open case.
    */
  def nextAdmissionAt: IO[Option[Instant]] =
    clock.flatMap { now =>
      state
        .modify { current =>
          val (live, reopened) = reopenExpired(current, now)
          val deadline = live.mode match
            case Mode.Temporary(_, until, _) => Some(until)
            case _ => None
          (live, (deadline, reopened))
        }
        .flatTap { case (_, reopened) => if reopened then signalWorker else IO.unit }
        .map(_._1)
    }

  def activeWorkCount: IO[Int] = state.get.map(_.activeWork)

  def ownsTemporary(ticket: Ticket): IO[Boolean] = state.get.map { current =>
    current.mode match
      case Mode.Temporary(id, _, _) => id == ticket.id
      case _ => false
  }

  /** Drops a temporary hold that a microVM restore revived; a permanent quiesce stays closed. */
  def resetTemporaryAfterWake: IO[Boolean] =
    state
      .modify { current =>
        current.mode match
          case Mode.Temporary(id, _, _) =>
            (current.copy(mode = Mode.Open, waiters = current.waiters - id), true)
          case _ => (current, false)
      }
      .flatTap(reset => if reset then signalWorker else IO.unit)

  /** Reopen reload admission only after the failed replacement has been confirmed dead and the old
    * runtime has recovered its writer lease. Runtime orders this transition with the `quiesced`
    * flag under the writer semaphore, so new claims cannot observe a half-resumed writer.
    */
  def reopenPermanentAfterReloadFailure: IO[Unit] =
    state
      .modify { current =>
        current.mode match
          case Mode.Permanent if current.activeWork == 0 =>
            (current.copy(mode = Mode.Open), Right(true))
          case Mode.Permanent =>
            (
              current,
              Left(new IllegalStateException("cannot reopen reload gate with active work"))
            )
          case _ =>
            (current, Left(new IllegalStateException("reload gate is not permanently closed")))
      }
      .flatMap {
        case Left(error) => IO.raiseError(error)
        case Right(reopened) => if reopened then signalWorker else IO.unit
      }

  private def signalWorker: IO[Unit] = wakeWorker.get.flatten

  private def reopenExpired(current: State, now: Instant): (State, Boolean) = current.mode match
    case Mode.Temporary(id, until, _) if until <= now =>
      (current.copy(mode = Mode.Open, waiters = current.waiters - id), true)
    case _ => (current, false)

object JobDrainGate:
  private[marcel] enum Admission:
    case Accepted
    case TemporarilyClosed
    case PermanentlyClosed

  private enum Work:
    case Job, Write

  private enum Mode:
    case Open
    case Temporary(id: Long, holdUntil: Instant, admitsWrites: Boolean)
    case Permanent

  private final case class Waiter(empty: Deferred[IO, Unit], awaited: Set[Work])

  private final case class State(
      mode: Mode,
      active: Map[Work, Int],
      generation: Long,
      waiters: Map[Long, Waiter]
  ):
    def countOf(work: Work): Int = active.getOrElse(work, 0)
    def activeWork: Int = active.values.sum
    def isDone(awaited: Set[Work]): Boolean = awaited.forall(countOf(_) == 0)
    def entered(work: Work): State = copy(active = active.updated(work, countOf(work) + 1))
    def left(work: Work): State = copy(active = active.updated(work, countOf(work) - 1))

  private object State:
    val initial: State = State(Mode.Open, Map.empty, 0L, Map.empty)

  final case class Ticket(id: Long, holdUntil: Instant, empty: Deferred[IO, Unit])

  private[marcel] def create(clock: IO[Instant] = WallClock.now): IO[JobDrainGate] =
    for
      state <- CatsRef.of[IO, State](State.initial)
      wake <- CatsRef.of[IO, IO[Unit]](IO.unit)
    yield new JobDrainGate(state, wake, clock)

  private[marcel] def unsafe(clock: IO[Instant] = WallClock.now): JobDrainGate =
    new JobDrainGate(
      CatsRef.unsafe[IO, State](State.initial),
      CatsRef.unsafe[IO, IO[Unit]](IO.unit),
      clock
    )
