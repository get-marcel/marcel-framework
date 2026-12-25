package marcel.test

import java.time.Instant

import marcel.core.{EventId, OperationError}
import marcel.read.CoverState
import marcel.sync.{
  AuthorizedViewer,
  ClientSync,
  HeldSnapshot,
  PublishedPosition,
  PublishedRevision,
  ServerLink,
  SyncIdentity
}
import marcel.sync.ClientSync.SocketAttempt
import marcel.sync.ServerLink.*
import munit.FunSuite

class ServerLinkSpec extends FunSuite:
  private def at(seconds: Double): Instant = Instant.ofEpochMilli(math.round(seconds * 1000))
  private def attempt(number: Int): SocketAttempt = SocketAttempt(number)
  private def socket(number: Int): String = s"ws-$number"

  private val noView = ClientSync.State.empty[Unit](SyncIdentity.of(None))
  private val view = noView.copy(confirmed =
    Some(
      HeldSnapshot(
        PublishedPosition("runtime", PublishedRevision.zero),
        EventId("cursor"),
        Map.empty,
        AuthorizedViewer.Anonymous(()),
        CoverState.empty
      )
    )
  )
  private def streaming(number: Int): ClientSync.State[Unit] =
    view.copy(socket =
      Some(
        ClientSync.ActiveSocket.Connected(attempt(number), CoverState.empty, Set.empty, Set.empty)
      )
    )

  private final case class Script(
      state: State[String],
      now: Instant,
      effects: List[(Instant, Effect[String])]
  ):
    def send(event: Event[String]): Script =
      val result = ServerLink.transition(state, event, now)
      copy(state = result.state, effects = effects ++ result.effects.map(now -> _))

    def until(seconds: Double): Script =
      ServerLink.timers(state).filterNot(_.due.isAfter(at(seconds))).minByOption(_.due) match
        case Some(timer) => copy(now = timer.due).send(TimerFired(timer)).until(seconds)
        case None => copy(now = at(seconds))

    def frozenUntil(seconds: Double): Script = copy(now = at(seconds))

    def allocate: Script = send(SocketEvent.Allocated(state.attempt, socket(state.attempt.value)))
    def open: Script = allocate.send(SocketEvent.Opened(state.attempt))
    def live: Script = open.send(SocketEvent.Ponged(state.attempt))
    def connects: List[(Instant, SocketAttempt)] =
      effects.collect { case (time, Effect.Connect(number)) => time -> number }
    def disconnects: List[(Instant, String)] =
      effects.collect { case (time, Effect.Disconnect(handle)) => time -> handle }
    def status(sync: ClientSync.State[Unit]): Status = ServerLink.status(state, sync)
    def since(seconds: Double): List[Effect[String]] =
      effects.collect { case (time, effect) if !time.isBefore(at(seconds)) => effect }

  private object Script:
    def online: Script =
      val started = ServerLink.start[String](isBrowserOnline = true, at(0))
      Script(started.state, at(0), started.effects.map(at(0) -> _))

  private val live = Script.online.live

  private def seconds(instant: Instant): Double = instant.toEpochMilli / 1000d

  private def refusingSockets(script: Script, end: Double, isHttpAnswering: Boolean): Script =
    val answered =
      if isHttpAnswering && script.since(seconds(script.now)).contains(Effect.RecoverOverHttp)
      then script.send(Evidence.HttpReached)
      else script
    answered.state.socket match
      case Socket.Opening(current, _) if seconds(current.startedAt) + 0.01 <= end =>
        val refused = answered
          .until(seconds(current.startedAt) + 0.01)
          .send(SocketEvent.Closed(current.number))
        refusingSockets(refused, end, isHttpAnswering)
      case Socket.BackingOff(_, _, retryAt, _) if seconds(retryAt) <= end =>
        refusingSockets(answered.until(seconds(retryAt)), end, isHttpAnswering)
      case _ => answered.until(end)

  test("start opens the first attempt online and stays idle offline"):
    assertEquals(
      ServerLink.start[String](isBrowserOnline = true, at(3)),
      Result(
        State(
          Socket.Opening(Attempt(attempt(0), at(3), failures = 0), None),
          Reachability.Reached
        ),
        List(Effect.Connect(attempt(0)))
      )
    )
    assertEquals(
      ServerLink.start[String](isBrowserOnline = false, at(3)),
      Result(
        State(Socket.Idle(attempt(0)), Reachability.Unreachable(Cause.BrowserOffline)),
        Nil
      )
    )

  test("an opened socket establishes sync, pings, and answers on pong"):
    val opened = Script.online.allocate.until(1).send(SocketEvent.Opened(attempt(0)))
    assertEquals(
      opened.state.socket,
      Socket.Open(Attempt(attempt(0), at(0), 0), socket(0), Heartbeat.AwaitingPong(at(1)))
    )
    assertEquals(
      opened.since(1),
      List(Effect.Established(attempt(0), socket(0)), Effect.Ping(socket(0)))
    )
    val answered = opened.until(1.2).send(SocketEvent.Ponged(attempt(0)))
    assertEquals(
      answered.state.socket,
      Socket.Open(Attempt(attempt(0), at(0), 0), socket(0), Heartbeat.Answered(at(1.2)))
    )

  test("a deploy restart with a held socket and fetch comes back Live, never Unreachable"):
    val dropped = live.until(5).send(SocketEvent.Closed(attempt(0)))
    assertEquals(
      dropped.since(5),
      List(
        Effect.Disconnect(socket(0)),
        Effect.Lost(attempt(0)),
        Effect.RecoverOverHttp,
        Effect.Connect(attempt(1))
      )
    )
    val proxyFailed = dropped.until(5.1).send(Evidence.HttpFailed).allocate
    assertEquals(proxyFailed.state.reachability, Reachability.Outage(at(5)))
    assertEquals(
      (6 to 16).map(second => proxyFailed.until(second).status(view)).toSet,
      Set(Status.Reconnecting)
    )
    val back = proxyFailed.until(17).send(Evidence.HttpReached).send(SocketEvent.Opened(attempt(1)))
    assertEquals(back.status(streaming(1)), Status.Live)
    assertEquals(
      back.send(SocketEvent.Ponged(attempt(1))).until(26).status(streaming(1)),
      Status.Live
    )
    assertEquals(back.disconnects, List(at(5) -> socket(0)))
    assertEquals(back.connects.map(_._2), List(attempt(0), attempt(1)))

  test("an outage outlasting the grace is Unreachable exactly when the grace ends"):
    val dropped = live.until(10).send(SocketEvent.Closed(attempt(0))).allocate
    val lastMoment = dropped.until(29.999)
    assertEquals(lastMoment.state.reachability, Reachability.Outage(at(10)))
    assertEquals(lastMoment.status(view), Status.Reconnecting)
    val ended = dropped.until(30)
    assertEquals(ended.status(view), Status.Unreachable(Cause.ServerUnreachable))
    assertEquals(ended.status(view).refusal, Some(OperationError.serverUnavailable))
    assertEquals(ended.since(29.999), Nil)

  test("server evidence during the grace cancels it"):
    val dropped = live.until(10).send(SocketEvent.Closed(attempt(0))).allocate
    val recovered = dropped.until(15).send(Evidence.HttpReached).until(44)
    assertEquals(recovered.state.reachability, Reachability.Reached)

  test("an HTTP answer after an outage announces the server once"):
    val dropped = live.until(10).send(SocketEvent.Closed(attempt(0))).allocate
    val answered = dropped.until(15).send(Evidence.HttpReached)
    assertEquals(answered.since(15), List(Effect.ServerAnswering))
    assertEquals(answered.until(16).send(Evidence.HttpReached).since(16), Nil)

  test("silent socket reopenings and failed HTTP recovery preserve the original outage deadline"):
    val dropped = live.until(15)
    val silent = List(16, 23, 30).foldLeft(dropped) { (script, second) =>
      script.until(second).open.send(Evidence.HttpFailed)
    }
    assertEquals(
      silent.effects.collect { case (time, effect @ Effect.Established(_, _)) => time -> effect },
      List(
        at(0) -> Effect.Established(attempt(0), socket(0)),
        at(16) -> Effect.Established(attempt(1), socket(1)),
        at(23) -> Effect.Established(attempt(2), socket(2)),
        at(30) -> Effect.Established(attempt(3), socket(3))
      )
    )
    assertEquals(silent.until(34.999).status(view), Status.Reconnecting)
    val expired = silent.until(35)
    assertEquals(expired.status(view), Status.Unreachable(Cause.ServerUnreachable))
    val reopened = expired.until(36).open
    assertEquals(reopened.status(view).refusal, Some(OperationError.serverUnavailable))
    assertEquals(reopened.since(15).contains(Effect.ServerAnswering), false)
    val current = reopened.state.attempt
    assertEquals(
      reopened.since(36),
      List(Effect.Established(current, socket(current.value)), Effect.Ping(socket(current.value)))
    )
    val answered = reopened.until(37).send(SocketEvent.Ponged(current))
    assertEquals(answered.since(37), List(Effect.ServerAnswering))
    assertEquals(answered.status(view).refusal, None)

  test("a pong after an HTTP failure announces the server"):
    val failed = live.until(5).send(Evidence.HttpFailed)
    assertEquals(failed.state.reachability, Reachability.Outage(at(5)))
    val ponged = failed.until(5.5).send(SocketEvent.Ponged(attempt(0)))
    assertEquals(ponged.since(5.5), List(Effect.ServerAnswering))
    assertEquals(live.until(6).send(SocketEvent.Ponged(attempt(0))).since(6), Nil)

  test("browser offline then online reconnects without a server-unreachable status"):
    val offline = live.until(5).send(Evidence.BrowserWentOffline)
    assertEquals(
      offline.state,
      State(Socket.Idle(attempt(1)), Reachability.Unreachable(Cause.BrowserOffline))
    )
    assertEquals(offline.since(5), List(Effect.Disconnect(socket(0)), Effect.Lost(attempt(0))))
    assertEquals(offline.status(view), Status.Unreachable(Cause.BrowserOffline))
    assertEquals(ServerLink.timers(offline.state), Nil)
    val ignoresHttp = offline.until(8).send(Evidence.HttpReached)
    assertEquals(ignoresHttp.state, offline.state)
    val online = ignoresHttp.send(Evidence.BrowserWentOnline)
    assertEquals(online.since(8), List(Effect.RecoverOverHttp, Effect.Connect(attempt(1))))
    assertEquals(online.status(view), Status.Reconnecting)
    val back = online.until(8.3).open
    assertEquals(back.status(streaming(1)), Status.Live)
    assertEquals(online.send(Evidence.BrowserWentOnline).state, online.state)

  test("a hidden tab wakes into an immediate reconnect, a resync, and a fresh grace"):
    val backingOff =
      live.until(10).send(SocketEvent.Closed(attempt(0))).send(SocketEvent.Closed(attempt(1)))
    assertEquals(
      backingOff.state.socket,
      Socket.BackingOff(attempt(2), 2, at(11), BackoffReason.Failed)
    )
    val woke = backingOff.frozenUntil(200).send(Evidence.Woke(isBrowserOnline = true))
    assertEquals(woke.since(200), List(Effect.RecoverOverHttp, Effect.Connect(attempt(2))))
    assertEquals(woke.state.reachability, Reachability.Outage(at(200)))
    assertEquals(woke.status(view), Status.Reconnecting)
    assertEquals(woke.send(TimerFired(Timer(Purpose.GraceEnd, at(30)))).state, woke.state)
    assertEquals(woke.until(219.999).status(view), Status.Reconnecting)
    assertEquals(woke.until(220).status(view), Status.Unreachable(Cause.ServerUnreachable))

  test("waking an unreachable tab keeps its opening socket and restarts the grace"):
    val unreachable = live.until(10).send(SocketEvent.Closed(attempt(0))).allocate.until(30)
    assertEquals(unreachable.status(view), Status.Unreachable(Cause.ServerUnreachable))
    val woke = unreachable.frozenUntil(40).send(Evidence.Woke(isBrowserOnline = true))
    assertEquals(woke.since(40), List(Effect.RecoverOverHttp))
    assertEquals(woke.state.socket, unreachable.state.socket)
    assertEquals(woke.state.reachability, Reachability.Outage(at(40)))
    assertEquals(woke.status(view).refusal, None)

  test("waking a live tab pings at once and waits a full pong deadline"):
    val woke = live.frozenUntil(100).send(Evidence.Woke(isBrowserOnline = true))
    assertEquals(woke.since(100), List(Effect.Ping(socket(0))))
    assertEquals(woke.state.reachability, Reachability.Reached)
    assertEquals(
      ServerLink.timers(woke.state),
      List(Timer(Purpose.PongDeadline(attempt(0)), at(105)))
    )
    assertEquals(woke.send(TimerFired(Timer(Purpose.Ping(attempt(0)), at(10)))), woke)
    assertEquals(
      woke.until(102).send(SocketEvent.Ponged(attempt(0))).status(streaming(0)),
      Status.Live
    )
    assertEquals(live.frozenUntil(100).send(Evidence.BrowserWentOnline), woke)

  test("a wake applies a connectivity change the tab missed, and leaves a stopped tab idle"):
    val offline = live.until(3).send(Evidence.BrowserWentOffline)
    assertEquals(offline.send(Evidence.Woke(isBrowserOnline = false)), offline)
    val back = offline.send(Evidence.Woke(isBrowserOnline = true))
    assertEquals(back, offline.send(Evidence.BrowserWentOnline))
    assertEquals(
      back.since(3).takeRight(2),
      List(Effect.RecoverOverHttp, Effect.Connect(attempt(1)))
    )
    val missedOffline = live.until(3).send(Evidence.Woke(isBrowserOnline = false))
    assertEquals(missedOffline, offline)
    val stopped = live.send(Instruction.Stop)
    assertEquals(stopped.send(Evidence.Woke(isBrowserOnline = true)), stopped)

  test("repeated wakes restart neither a running grace nor a pending pong deadline"):
    val outage = live.until(10).send(SocketEvent.Closed(attempt(0))).allocate
    val wokeTwice = outage
      .frozenUntil(15)
      .send(Evidence.Woke(isBrowserOnline = true))
      .frozenUntil(25)
      .send(Evidence.Woke(isBrowserOnline = true))
    assertEquals(wokeTwice.state.reachability, Reachability.Outage(at(10)))
    assertEquals(wokeTwice.until(30).status(view), Status.Unreachable(Cause.ServerUnreachable))
    val pinged = live.frozenUntil(100).send(Evidence.Woke(isBrowserOnline = true))
    val again = pinged.frozenUntil(103).send(Evidence.Woke(isBrowserOnline = true))
    assertEquals(again.state, pinged.state)
    assertEquals(again.since(103), Nil)
    val overdue = pinged.frozenUntil(106).send(Evidence.Woke(isBrowserOnline = true))
    assertEquals(overdue.since(106), List(Effect.Ping(socket(0))))

  test("fast failures back off 0, 1, 2, 4, 8 s from each attempt's start"):
    val refused = (1 to 7).foldLeft(Script.online) { (script, _) =>
      val opening = script.state.socket match
        case Socket.BackingOff(_, _, retryAt, _) => script.until(retryAt.toEpochMilli / 1000d)
        case _ => script
      val started = opening.state.socket match
        case Socket.Opening(current, _) => current.startedAt
        case other => fail(s"expected an opening socket, got $other")
      opening
        .until(started.toEpochMilli / 1000d + 0.01)
        .send(SocketEvent.Closed(opening.state.attempt))
    }
    assertEquals(
      refused.until(100).connects.take(8).map(_._1),
      List(at(0), at(0.01), at(1.01), at(3.01), at(7.01), at(15.01), at(23.01), at(31.01))
    )
    assertEquals(
      refused.state.socket,
      Socket.BackingOff(attempt(7), failures = 7, retryAt = at(31.01), BackoffReason.Failed)
    )

  test("a slow failure retries at once and a pong resets the backoff"):
    val failedTwice = Script.online
      .until(0.1)
      .send(SocketEvent.Closed(attempt(0)))
      .until(0.2)
      .send(SocketEvent.Closed(attempt(1)))
    assertEquals(
      failedTwice.state.socket,
      Socket.BackingOff(attempt(2), 2, at(1.1), BackoffReason.Failed)
    )
    val heldThenRefused =
      failedTwice.until(1.1).allocate.until(31.1).send(SocketEvent.Closed(attempt(2)))
    assertEquals(heldThenRefused.connects.last, at(31.1) -> attempt(3))
    val healthy = heldThenRefused.live.until(40).send(SocketEvent.Closed(attempt(3)))
    assertEquals(healthy.connects.last, at(40) -> attempt(4))
    assertEquals(
      healthy.state.socket,
      Socket.Opening(Attempt(attempt(4), at(40), failures = 1), None)
    )

  test("an opening socket is abandoned only at the 35 s connect deadline"):
    val held = Script.online.allocate.until(34.999)
    assertEquals(held.disconnects, Nil)
    assertEquals(held.connects.map(_._2), List(attempt(0)))
    val abandoned = held.until(35)
    assertEquals(
      abandoned.since(35),
      List(Effect.Disconnect(socket(0)), Effect.RecoverOverHttp, Effect.Connect(attempt(1)))
    )
    assertEquals(abandoned.state.reachability, Reachability.Outage(at(35)))

  test("events of a superseded attempt leave the state unchanged"):
    val replaced = live.until(5).send(SocketEvent.Closed(attempt(0)))
    List(
      SocketEvent.Closed(attempt(0)),
      SocketEvent.Opened(attempt(0)),
      SocketEvent.Ponged(attempt(0)),
      SocketEvent.AllocationFailed(attempt(0)),
      Instruction.Retire(attempt(0))
    ).foreach(event => assertEquals(replaced.send(event), replaced, event))
    val stale = replaced.send(SocketEvent.Allocated(attempt(0), "late"))
    assertEquals(stale.state, replaced.state)
    assertEquals(stale.since(5).last, Effect.Disconnect("late"))

  test("a timer fires only while scheduled and once due"):
    val firstOutage = live.until(5).send(Evidence.HttpFailed)
    val firstGrace = Timer(Purpose.GraceEnd, at(25))
    assertEquals(ServerLink.timers(firstOutage.state).last, firstGrace)
    val secondOutage = firstOutage.send(Evidence.HttpReached).until(10).send(Evidence.HttpFailed)
    val late = secondOutage.frozenUntil(26).send(TimerFired(firstGrace))
    assertEquals(late.state, secondOutage.state)
    val early = secondOutage
      .frozenUntil(29)
      .send(
        TimerFired(Timer(Purpose.GraceEnd, at(30)))
      )
    assertEquals(early.state, secondOutage.state)

  test("the heartbeat pings 10 s after a pong and times out by wall-clock"):
    val answered = live.until(3)
    val pinged = answered.until(10)
    assertEquals(pinged.since(3), List(Effect.Ping(socket(0))))
    assertEquals(
      ServerLink.timers(pinged.state),
      List(Timer(Purpose.PongDeadline(attempt(0)), at(15)))
    )
    val early = pinged
      .frozenUntil(14.9)
      .send(
        TimerFired(Timer(Purpose.PongDeadline(attempt(0)), at(15)))
      )
    assertEquals(early.state, pinged.state)
    val timedOut = pinged.until(15)
    assertEquals(
      timedOut.since(15),
      List(
        Effect.Disconnect(socket(0)),
        Effect.Lost(attempt(0)),
        Effect.RecoverOverHttp,
        Effect.Connect(attempt(1))
      )
    )
    assertEquals(timedOut.state.reachability, Reachability.Outage(at(15)))

  test("timers list the socket timer and the grace end"):
    assertEquals(
      ServerLink.timers(Script.online.send(Evidence.HttpFailed).state),
      List(
        Timer(Purpose.ConnectDeadline(attempt(0)), at(35)),
        Timer(Purpose.GraceEnd, at(20))
      )
    )
    assertEquals(
      ServerLink.timers(
        State[String](
          Socket.BackingOff(attempt(4), 3, at(9), BackoffReason.Failed),
          Reachability.Reached
        )
      ),
      List(Timer(Purpose.Retry(attempt(4)), at(9)))
    )
    assertEquals(
      ServerLink.timers(
        State[String](Socket.Idle(attempt(2)), Reachability.Unreachable(Cause.ServerUnreachable))
      ),
      Nil
    )

  test("retiring a socket that answered a pong opens another at once, without an outage"):
    val retired = live.until(4).send(Instruction.Retire(attempt(0)))
    assertEquals(
      retired.since(4),
      List(Effect.Disconnect(socket(0)), Effect.Lost(attempt(0)), Effect.Connect(attempt(1)))
    )
    assertEquals(retired.state.reachability, Reachability.Reached)
    val retiredOpening = retired.allocate.send(Instruction.Retire(attempt(1)))
    assertEquals(retiredOpening.since(4).last, Effect.Disconnect(socket(1)))
    assertEquals(
      retiredOpening.state.socket,
      Socket.BackingOff(attempt(2), 2, at(5), BackoffReason.Retired)
    )

  test("sockets retired as soon as they open reopen on the backoff schedule"):
    val retired = (1 to 7).foldLeft(Script.online) { (script, _) =>
      val opening = script.state.socket match
        case Socket.BackingOff(_, _, retryAt, _) => script.until(seconds(retryAt))
        case _ => script
      opening.open.send(Instruction.Retire(opening.state.attempt))
    }
    assertEquals(
      retired.connects.map(_._1),
      List(0, 0, 1, 3, 7, 15, 23).map(second => at(second))
    )
    assertEquals(
      retired.state.socket,
      Socket.BackingOff(attempt(7), 7, at(31), BackoffReason.Retired)
    )
    assertEquals(retired.state.reachability, Reachability.Reached)
    assertEquals(retired.until(31).since(31), List(Effect.Connect(attempt(7))))
    assertEquals(retired.effects.collect { case (_, Effect.RecoverOverHttp) => () }, Nil)

  test("HTTP answers change neither the socket backoff nor the recoveries it owes"):
    val dropped = live.until(5).send(SocketEvent.Closed(attempt(0)))
    val unanswered = refusingSockets(dropped, 40, isHttpAnswering = false)
    val answeredEveryTwoSeconds = (0 to 17).foldLeft(dropped) { (script, tick) =>
      refusingSockets(script, 5.5 + 2 * tick, isHttpAnswering = false).send(Evidence.HttpReached)
    }
    val answered = refusingSockets(answeredEveryTwoSeconds, 40, isHttpAnswering = false)
    def recoveries(script: Script): List[Instant] =
      script.effects.collect { case (time, Effect.RecoverOverHttp) => time }
    assertEquals(answered.connects, unanswered.connects)
    assertEquals(recoveries(answered), recoveries(unanswered))
    assertEquals(answered.state.reachability, Reachability.Reached)
    assertEquals(live.send(Evidence.HttpReached), live)

  test("sockets that never open keep recovering over HTTP until an answer ends Unreachable"):
    val dropped = live.until(5).send(SocketEvent.Closed(attempt(0)))
    val unanswered = refusingSockets(dropped, 40, isHttpAnswering = false)
    assertEquals(
      unanswered.effects.collect { case (time, Effect.RecoverOverHttp) => time },
      List(5, 6, 8, 12, 20, 28, 36).map(second => at(second))
    )
    assertEquals(unanswered.status(view), Status.Unreachable(Cause.ServerUnreachable))
    val answered = unanswered.send(Evidence.HttpReached)
    assertEquals(answered.state.reachability, Reachability.Reached)
    assertEquals(answered.status(view), Status.Reconnecting)
    assertEquals(
      answered.state.socket,
      Socket.BackingOff(attempt(8), 8, at(44), BackoffReason.Failed)
    )

  test("HTTP answers to those recoveries keep a socketless tab Reconnecting"):
    val dropped = live.until(5).send(SocketEvent.Closed(attempt(0)))
    assertEquals(
      (6 to 120)
        .map(second => refusingSockets(dropped, second, isHttpAnswering = true).status(view))
        .toSet,
      Set(Status.Reconnecting)
    )

  test("restart opens a fresh attempt unless the browser is offline, and stop goes idle"):
    val restarted = live.until(2).send(Instruction.Restart)
    assertEquals(restarted.since(2), List(Effect.Disconnect(socket(0)), Effect.Connect(attempt(1))))
    assertEquals(
      restarted.state.socket,
      Socket.Opening(Attempt(attempt(1), at(2), failures = 0), None)
    )
    val offline = live.send(Evidence.BrowserWentOffline).send(Instruction.Restart)
    assertEquals(offline.state.socket, Socket.Idle(attempt(1)))
    val stopped = live.until(2).send(Instruction.Stop)
    assertEquals(stopped.state.socket, Socket.Idle(attempt(1)))
    assertEquals(stopped.since(2), List(Effect.Disconnect(socket(0))))
    assertEquals(ServerLink.timers(stopped.state), Nil)

  test("status is Loading before a view and Live only while the open socket streams it"):
    assertEquals(live.status(noView), Status.Loading)
    assertEquals(live.status(view), Status.Reconnecting)
    assertEquals(live.status(streaming(1)), Status.Reconnecting)
    assertEquals(live.status(streaming(0)), Status.Live)
    assertEquals(Script.online.status(streaming(0)), Status.Reconnecting)
    val unreachable = live.send(Evidence.BrowserWentOffline)
    assertEquals(unreachable.status(noView), Status.Unreachable(Cause.BrowserOffline))

  test("only an unreachable status refuses saves, naming its cause"):
    assertEquals(
      List(
        Status.Loading,
        Status.Live,
        Status.Reconnecting,
        Status.Unreachable(Cause.BrowserOffline),
        Status.Unreachable(Cause.ServerUnreachable)
      ).map(_.refusal),
      List(None, None, None, Some(OperationError.offline), Some(OperationError.serverUnavailable))
    )

  test("the state exposes the current handle, attempt, and openness"):
    val opening = Script.online.allocate.state
    val backingOff = State[String](
      Socket.BackingOff(attempt(3), 1, at(1), BackoffReason.Failed),
      Reachability.Reached
    )
    assertEquals(
      List(Script.online.state, opening, live.state, backingOff).map(state =>
        (state.handle, state.attempt, state.isOpen)
      ),
      List(
        (None, attempt(0), false),
        (Some(socket(0)), attempt(0), false),
        (Some(socket(0)), attempt(0), true),
        (None, attempt(3), false)
      )
    )
