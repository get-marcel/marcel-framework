package marcel.sync

import marcel.core.*
import marcel.sync.ClientSync.SocketAttempt
import marcel.i18n.{CopyText, FrameworkCopy}

import java.time.{Duration, Instant}

/** The browser's link to its app server: at most one WebSocket attempt at a time, and whether the
  * server is reachable. The shell passes the wall-clock time with every event, performs the
  * returned effects, and schedules `timers`. `H` is the shell's socket handle.
  */
private[marcel] object ServerLink:
  private val Grace = Duration.ofSeconds(20)
  private val ConnectDeadline = Duration.ofSeconds(35)
  private val PingInterval = Duration.ofSeconds(10)
  private val PongDeadline = Duration.ofSeconds(5)
  private val Backoff = Vector(0L, 1L, 2L, 4L, 8L).map(Duration.ofSeconds)

  /** Why the server is unreachable, with the banner it shows and the error that refuses a save. */
  enum Cause(val banner: CopyText[EmptyTuple], val refusal: OperationError):
    case BrowserOffline extends Cause(FrameworkCopy.offline, OperationError.offline)
    case ServerUnreachable
        extends Cause(FrameworkCopy.serverUnavailable, OperationError.serverUnavailable)

  enum Reachability:
    case Reached

    /** No server answer since `since`; writes continue until the grace ends. */
    case Outage(since: Instant)
    case Unreachable(cause: Cause)

  enum Heartbeat:
    case AwaitingPong(sentAt: Instant)
    case Answered(at: Instant)

  /** `failures` counts sockets failed or retired since the last pong, restart or reconnect after
    * going offline; it sets the backoff.
    */
  final case class Attempt(number: SocketAttempt, startedAt: Instant, failures: Int)

  enum Socket[+H]:
    /** No socket and none scheduled: the browser is offline or the shell stopped. */
    case Idle(next: SocketAttempt)
    case Opening(attempt: Attempt, handle: Option[H])
    case Open(attempt: Attempt, handle: H, heartbeat: Heartbeat)
    case BackingOff(next: SocketAttempt, failures: Int, retryAt: Instant, reason: BackoffReason)

  /** Why the socket backs off: only after `Failed` does the retry also recover over HTTP. */
  enum BackoffReason:
    case Failed, Retired

  final case class State[+H](socket: Socket[H], reachability: Reachability):
    def handle: Option[H] = socket match
      case Socket.Opening(_, handle) => handle
      case Socket.Open(_, handle, _) => Some(handle)
      case Socket.Idle(_) | Socket.BackingOff(_, _, _, _) => None

    /** The attempt whose socket events are current; without a socket, the next one. */
    def attempt: SocketAttempt = socket match
      case Socket.Opening(attempt, _) => attempt.number
      case Socket.Open(attempt, _, _) => attempt.number
      case Socket.Idle(next) => next
      case Socket.BackingOff(next, _, _, _) => next

    def isOpen: Boolean = socket match
      case Socket.Open(_, _, _) => true
      case Socket.Idle(_) | Socket.Opening(_, _) | Socket.BackingOff(_, _, _, _) => false

  type Event[+H] = SocketEvent[H] | Evidence | Instruction | TimerFired

  enum SocketEvent[+H]:
    case Allocated[H](attempt: SocketAttempt, handle: H) extends SocketEvent[H]
    case AllocationFailed(attempt: SocketAttempt)
    case Opened(attempt: SocketAttempt)

    /** The browser reported a close or an error. */
    case Closed(attempt: SocketAttempt)
    case Ponged(attempt: SocketAttempt)

  /** What the browser and HTTP requests say about reaching the server. */
  enum Evidence:
    case BrowserWentOffline

    /** The browser reported `online`; outside an offline period it counts as `Woke`. */
    case BrowserWentOnline

    /** The tab became visible, was restored, or resumed: its timers may have been frozen and it may
      * have missed `online` or `offline`, so it carries the browser's current state.
      */
    case Woke(isBrowserOnline: Boolean)
    case HttpReached
    case HttpFailed

  /** What data sync and the session lifecycle ask of the socket. */
  enum Instruction:
    /** Data sync no longer uses this socket: close it and open another on the backoff. */
    case Retire(attempt: SocketAttempt)

    /** A new session: close any socket and open a fresh attempt unless offline. */
    case Restart
    case Stop

  final case class TimerFired(timer: Timer)

  enum Effect[+H]:
    case Connect(attempt: SocketAttempt)
    case Disconnect[H](handle: H) extends Effect[H]
    case Ping[H](handle: H) extends Effect[H]

    /** The socket opened: start data sync over it. */
    case Established[H](attempt: SocketAttempt, handle: H) extends Effect[H]

    /** An established socket is gone: data sync must stop using it. */
    case Lost(attempt: SocketAttempt)
    case RecoverOverHttp

    /** The server answers again: unanswered commands may be re-sent now. */
    case ServerAnswering

  enum Purpose:
    case ConnectDeadline(attempt: SocketAttempt)
    case Retry(attempt: SocketAttempt)
    case Ping(attempt: SocketAttempt)
    case PongDeadline(attempt: SocketAttempt)
    case GraceEnd

  final case class Timer(purpose: Purpose, due: Instant)

  final case class Result[+H](state: State[H], effects: List[Effect[H]])

  enum Status:
    case Loading, Live, Reconnecting
    case Unreachable(cause: Cause)

    /** The error a command or query gets instead of being sent. */
    def refusal: Option[OperationError] = this match
      case Unreachable(cause) => Some(cause.refusal)
      case Loading | Live | Reconnecting => None

  def start[H](isBrowserOnline: Boolean, now: Instant): Result[H] =
    if isBrowserOnline then
      open(SocketAttempt.initial, failures = 0, Reachability.Reached, now, Nil)
    else
      Result(
        State(Socket.Idle(SocketAttempt.initial), Reachability.Unreachable(Cause.BrowserOffline)),
        Nil
      )

  /** Events of a superseded attempt and timers no longer scheduled leave the state unchanged. */
  def transition[H](state: State[H], event: Event[H], now: Instant): Result[H] =
    event match
      case socketEvent: SocketEvent[H] => onSocket(state, socketEvent, now)
      case evidence: Evidence => onEvidence(state, evidence, now)
      case instruction: Instruction => onInstruction(state, instruction, now)
      case TimerFired(timer) =>
        if timers(state).contains(timer) && !now.isBefore(timer.due) then fire(state, timer, now)
        else Result(state, Nil)

  /** The timers the shell must keep scheduled; each fires as `TimerFired` once due. */
  def timers(state: State[?]): List[Timer] =
    val socket = state.socket match
      case Socket.Idle(_) => Nil
      case Socket.Opening(attempt, _) =>
        List(
          Timer(Purpose.ConnectDeadline(attempt.number), attempt.startedAt.plus(ConnectDeadline))
        )
      case Socket.BackingOff(next, _, retryAt, _) => List(Timer(Purpose.Retry(next), retryAt))
      case Socket.Open(attempt, _, Heartbeat.Answered(at)) =>
        List(Timer(Purpose.Ping(attempt.number), at.plus(PingInterval)))
      case Socket.Open(attempt, _, Heartbeat.AwaitingPong(sentAt)) =>
        List(Timer(Purpose.PongDeadline(attempt.number), sentAt.plus(PongDeadline)))
    val grace = state.reachability match
      case Reachability.Outage(since) => List(Timer(Purpose.GraceEnd, since.plus(Grace)))
      case Reachability.Reached | Reachability.Unreachable(_) => Nil
    socket ++ grace

  /** `Live` needs the open socket to carry the sync's current view. */
  def status(state: State[?], sync: ClientSync.State[?]): Status =
    state.reachability match
      case Reachability.Unreachable(cause) => Status.Unreachable(cause)
      case Reachability.Reached | Reachability.Outage(_) =>
        if sync.confirmed.isEmpty then Status.Loading
        else
          val isStreaming = state.socket match
            case Socket.Open(attempt, _, _) =>
              sync.socket.exists {
                case ClientSync.ActiveSocket.Connected(number, _, _, _) => number == attempt.number
                case ClientSync.ActiveSocket.AwaitingBootstrap(_, _, _) => false
              }
            case Socket.Idle(_) | Socket.Opening(_, _) | Socket.BackingOff(_, _, _, _) => false
          if isStreaming then Status.Live else Status.Reconnecting

  private def onSocket[H](state: State[H], event: SocketEvent[H], now: Instant): Result[H] =
    event match
      case SocketEvent.Allocated(number, handle) =>
        state.socket match
          case Socket.Opening(attempt, None) if attempt.number == number =>
            Result(state.copy(socket = Socket.Opening(attempt, Some(handle))), Nil)
          case _ => Result(state, List(Effect.Disconnect(handle)))
      case SocketEvent.AllocationFailed(number) =>
        state.socket match
          case Socket.Opening(attempt, None) if attempt.number == number =>
            fail(state, attempt, None, isEstablished = false, now)
          case _ => Result(state, Nil)
      case SocketEvent.Opened(number) =>
        state.socket match
          case Socket.Opening(attempt, Some(handle)) if attempt.number == number =>
            Result(
              state.copy(socket = Socket.Open(attempt, handle, Heartbeat.AwaitingPong(now))),
              List(Effect.Established(number, handle), Effect.Ping(handle))
            )
          case _ => Result(state, Nil)
      case SocketEvent.Closed(number) => failCurrent(state, number, now)
      case SocketEvent.Ponged(number) =>
        state.socket match
          case Socket.Open(attempt, handle, _) if attempt.number == number =>
            Result(
              State(
                Socket.Open(attempt.copy(failures = 0), handle, Heartbeat.Answered(now)),
                Reachability.Reached
              ),
              answeringAgain(state)
            )
          case _ => Result(state, Nil)

  private def onEvidence[H](state: State[H], evidence: Evidence, now: Instant): Result[H] =
    evidence match
      case Evidence.BrowserWentOffline =>
        val (next, closing) = close(state)
        val lost = state.socket match
          case Socket.Open(attempt, _, _) => List(Effect.Lost(attempt.number))
          case Socket.Idle(_) | Socket.Opening(_, _) | Socket.BackingOff(_, _, _, _) => Nil
        Result(
          State(Socket.Idle(next), Reachability.Unreachable(Cause.BrowserOffline)),
          closing ++ lost
        )
      case Evidence.BrowserWentOnline =>
        state.reachability match
          case Reachability.Unreachable(Cause.BrowserOffline) =>
            val (next, closing) = close(state)
            open(
              next,
              failures = 0,
              Reachability.Outage(now),
              now,
              closing :+ Effect.RecoverOverHttp
            )
          case _ => wake(state, now)
      case Evidence.Woke(isBrowserOnline) =>
        val connectivity =
          if isBrowserOnline then Evidence.BrowserWentOnline else Evidence.BrowserWentOffline
        onEvidence(state, connectivity, now)
      case Evidence.HttpReached =>
        state.reachability match
          case Reachability.Unreachable(Cause.BrowserOffline) => Result(state, Nil)
          case _ => Result(state.copy(reachability = Reachability.Reached), answeringAgain(state))
      case Evidence.HttpFailed => Result(state.copy(reachability = outage(state, now)), Nil)

  private def wake[H](state: State[H], now: Instant): Result[H] =
    state.reachability match
      case Reachability.Unreachable(Cause.BrowserOffline) => Result(state, Nil)
      case reachability =>
        val graced = reachability match
          case Reachability.Outage(since) if now.isBefore(since.plus(Grace)) => reachability
          case Reachability.Reached => Reachability.Reached
          case Reachability.Outage(_) | Reachability.Unreachable(_) => Reachability.Outage(now)
        state.socket match
          case Socket.Open(_, _, Heartbeat.AwaitingPong(sentAt))
              if now.isBefore(sentAt.plus(PongDeadline)) =>
            Result(state.copy(reachability = graced), Nil)
          case Socket.Open(attempt, handle, _) =>
            Result(
              State(Socket.Open(attempt, handle, Heartbeat.AwaitingPong(now)), graced),
              List(Effect.Ping(handle))
            )
          case Socket.BackingOff(next, failures, _, _) =>
            open(next, failures, graced, now, List(Effect.RecoverOverHttp))
          case Socket.Opening(_, _) =>
            Result(state.copy(reachability = graced), List(Effect.RecoverOverHttp))
          case Socket.Idle(_) => Result(state, Nil)

  private def onInstruction[H](
      state: State[H],
      instruction: Instruction,
      now: Instant
  ): Result[H] =
    instruction match
      case Instruction.Retire(number) =>
        state.socket match
          case Socket.Opening(attempt, handle) if attempt.number == number =>
            val closing = disconnect(handle)
            replace(attempt, state.reachability, BackoffReason.Retired, now)(closing, closing)
          case Socket.Open(attempt, handle, _) if attempt.number == number =>
            val closing = List(Effect.Disconnect(handle), Effect.Lost(number))
            replace(attempt, state.reachability, BackoffReason.Retired, now)(closing, closing)
          case _ => Result(state, Nil)
      case Instruction.Restart =>
        val (next, closing) = close(state)
        state.reachability match
          case Reachability.Unreachable(Cause.BrowserOffline) =>
            Result(state.copy(socket = Socket.Idle(next)), closing)
          case reachability => open(next, failures = 0, reachability, now, closing)
      case Instruction.Stop =>
        val (next, closing) = close(state)
        Result(state.copy(socket = Socket.Idle(next)), closing)

  private def fire[H](state: State[H], timer: Timer, now: Instant): Result[H] =
    (timer.purpose, state.socket) match
      case (Purpose.ConnectDeadline(number), _) => failCurrent(state, number, now)
      case (Purpose.PongDeadline(number), _) => failCurrent(state, number, now)
      case (Purpose.Retry(_), Socket.BackingOff(next, failures, _, reason)) =>
        val recovery = reason match
          case BackoffReason.Failed => List(Effect.RecoverOverHttp)
          case BackoffReason.Retired => Nil
        open(next, failures, state.reachability, now, recovery)
      case (Purpose.Ping(_), Socket.Open(attempt, handle, _)) =>
        Result(
          state.copy(socket = Socket.Open(attempt, handle, Heartbeat.AwaitingPong(now))),
          List(Effect.Ping(handle))
        )
      case (Purpose.GraceEnd, _) =>
        Result(
          state.copy(reachability = Reachability.Unreachable(Cause.ServerUnreachable)),
          Nil
        )
      case (Purpose.Retry(_) | Purpose.Ping(_), _) => Result(state, Nil)

  private def failCurrent[H](state: State[H], number: SocketAttempt, now: Instant): Result[H] =
    state.socket match
      case Socket.Opening(attempt, handle) if attempt.number == number =>
        fail(state, attempt, handle, isEstablished = false, now)
      case Socket.Open(attempt, handle, _) if attempt.number == number =>
        fail(state, attempt, Some(handle), isEstablished = true, now)
      case _ => Result(state, Nil)

  private def fail[H](
      state: State[H],
      attempt: Attempt,
      handle: Option[H],
      isEstablished: Boolean,
      now: Instant
  ): Result[H] =
    val closing = disconnect(handle) ++ Option.when(isEstablished)(Effect.Lost(attempt.number))
    val recovering = closing :+ Effect.RecoverOverHttp
    replace(attempt, outage(state, now), BackoffReason.Failed, now)(
      reopening = recovering,
      backingOff = if isEstablished then recovering else closing
    )

  private def replace[H](
      attempt: Attempt,
      reachability: Reachability,
      reason: BackoffReason,
      now: Instant
  )(reopening: List[Effect[H]], backingOff: List[Effect[H]]): Result[H] =
    val failures = attempt.failures + 1
    val retryAt = attempt.startedAt.plus(Backoff(math.min(failures, Backoff.size) - 1))
    val next = attempt.number.next
    if retryAt.isAfter(now) then
      Result(State(Socket.BackingOff(next, failures, retryAt, reason), reachability), backingOff)
    else open(next, failures, reachability, now, reopening)

  private def open[H](
      number: SocketAttempt,
      failures: Int,
      reachability: Reachability,
      now: Instant,
      preceding: List[Effect[H]]
  ): Result[H] =
    Result(
      State(Socket.Opening(Attempt(number, now, failures), None), reachability),
      preceding :+ Effect.Connect(number)
    )

  private def close[H](state: State[H]): (SocketAttempt, List[Effect[H]]) =
    state.socket match
      case Socket.Idle(next) => (next, Nil)
      case Socket.BackingOff(next, _, _, _) => (next, Nil)
      case Socket.Opening(attempt, handle) => (attempt.number.next, disconnect(handle))
      case Socket.Open(attempt, handle, _) => (attempt.number.next, List(Effect.Disconnect(handle)))

  private def answeringAgain(state: State[?]): List[Effect[Nothing]] =
    Option.when(state.reachability != Reachability.Reached)(Effect.ServerAnswering).toList

  private def disconnect[H](handle: Option[H]): List[Effect[H]] =
    handle.map(Effect.Disconnect(_)).toList

  private def outage(state: State[?], now: Instant): Reachability =
    state.reachability match
      case Reachability.Reached => Reachability.Outage(now)
      case other => other
