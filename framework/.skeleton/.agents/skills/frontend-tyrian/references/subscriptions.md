# Subscriptions, timers and countdowns

Part of the `frontend-tyrian` skill.

## Subscriptions: declare the owner in `App.scala`

A page module owns the timer, browser event, or resource it uses
(`GamePage.subscriptions` is the countdown page below). `App.scala` only
dispatches and lifts its messages:

<!-- compile-check-skip: an override, which compiles only inside the App object -->
```scala
override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] = page match
  case Page.Game(model) => GamePage.subscriptions(model).map(PageMsg.Game(_))
  case _ => Sub.None
```

The shell starts a page subscription only after the data, locale, and auth gate
opens and the page is visible. It cancels the subscription on navigation, 404,
or loss of authorization. A WebSocket reconnect does not hide a working page,
so its subscriptions continue too. Every page identity is scoped to the current
navigation epoch: page A and page B may both call their timer `"countdown-clock"`,
and revisiting A creates a fresh timer.

A resource with a lifetime — camera stream, geolocation watch, observer, a
library widget drawing into an element — never lives in page code. It goes
behind one of the two escape hatches: a custom imperative widget in
`js/widgets/` when it owns DOM, a port in `js/ports/` when it does not. The
`js-integration` skill.

Use app-global state and subscriptions only for behavior that must survive page
navigation, such as a media player or app-wide stopwatch:

<!-- compile-check-skip: the whole App object; it needs every shell member -->
```scala
enum AppMsg:
  case Tick(now: Instant)

case class AppState(observedAt: Instant)

object App
    extends MarcelTyrianApp[
      App.Page,
      App.PageMsg,
      AppState,
      AppMsg,
      Schema,
      AuthContext
    ]:
  val initialAppState = AppState(Instant.EPOCH)

  override def appSubscriptions(appState: AppState): Sub[IO, AppMsg] =
    Sub.every[IO](1.second, "app-clock").map: date =>
      AppMsg.Tick(Instant.ofEpochMilli(date.getTime().toLong))

  override def updateApp(
      appState: AppState,
      msg: AppMsg
  ): (AppState, Cmd[IO, AppMsg]) = msg match
    case AppMsg.Tick(now) => (appState.copy(observedAt = now), Cmd.None)

  override def viewApp(
      appState: AppState,
      db: TypedDb[Schema],
      viewer: Viewer,
      authContext: AuthContext,
      currentUrl: Option[InternalUrl],
      pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
  ): Html[AppViewMsg[PageMsg, AppMsg]] =
    div(
      // NavLink(..., currentUrl); controls emit AppViewMsg.App(...)
      appHeader(appState, viewer, currentUrl),
      pageContent // already emits AppViewMsg.Page(PageMsg.X)
    )
```

App-global state is created once for the browser runtime. It survives page
navigation, reconnects, the framework 404, and authentication changes handled
without a reload. It resets on a full reload; `PageEffect.Logout` performs a full
navigation to login, so logout resets it too. App subscriptions wait for the
initial data, locale, and auth gate, then survive navigation and 404. An app
without global state uses `Unit` / `Nothing`, as the skeleton does.

### Subscription identity is a resource contract

Tyrian 0.14 reconciles subscriptions only by their string id. While an id stays
present, it retains the originally acquired observable AND its original `toMsg`
closure; rebuilding a `Sub` with the same id does not replace either. Therefore:

- Map timer notifications to the raw observed time. Read the current deadline
  and other current state in `update`, which always receives the latest model.
- Keep an id stable while the resource and message mapping are stable.
- If an event target, observable input, or captured mapping meaning changes,
  include that semantic key/generation in the local id, such as
  `s"room-events/${model.roomId.value}"`.
- IDs are local to their declared scope. The shell namespaces app IDs separately
  and adds the page epoch to page IDs; framework WebSocket/retry IDs are untouched.

### Countdown and progress bar: derive from a deadline

Never subtract one on each tick. Browsers throttle timers in background tabs and
busy frames arrive late, so decrementing drifts. Store an absolute deadline;
each tick samples the current time and derives the remainder:

<!-- compile-check-js -->
```scala
import cats.effect.IO
import java.time.Instant
import scala.concurrent.duration.*

object GamePage:
  enum Countdown:
    case Idle
    case Running(totalMillis: Long, deadline: Instant, observedAt: Instant)
    case Finished

  final case class Model(countdown: Countdown, isCelebrating: Boolean = false)

  enum Msg:
    case StartIntroClicked
    case StartRoundClicked
    case Started(total: FiniteDuration, now: Instant)
    case Tick(now: Instant)
    case CelebrationAnimationFinished

  def remainingMillis(deadline: Instant, observedAt: Instant): Long =
    math.max(0L, java.time.Duration.between(observedAt, deadline).toMillis)

  def secondsRemaining(deadline: Instant, observedAt: Instant): Long =
    (remainingMillis(deadline, observedAt) + 999L) / 1000L

  def progressPercent(totalMillis: Long, deadline: Instant, observedAt: Instant): Double =
    if totalMillis <= 0L then 0.0
    else
      math.min(
        100.0,
        remainingMillis(deadline, observedAt).toDouble * 100.0 / totalMillis.toDouble
      )

  def subscriptions(model: Model): Sub[IO, Msg] = model.countdown match
    case Countdown.Running(_, _, _) =>
      Sub.every[IO](100.millis, "countdown-clock").map: date =>
        Msg.Tick(Instant.ofEpochMilli(date.getTime().toLong))
    case _ => Sub.None

  def update(model: Model, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.StartIntroClicked =>
      (model, PageEffect.Run(Cmd.Run(IO(Instant.now()), Msg.Started(3.seconds, _))))
    case Msg.StartRoundClicked =>
      (model, PageEffect.Run(Cmd.Run(IO(Instant.now()), Msg.Started(30.seconds, _))))
    case Msg.Started(total, now) =>
      val deadline = now.plusMillis(total.toMillis)
      (model.copy(countdown = Countdown.Running(total.toMillis, deadline, now)), PageEffect.None)
    case Msg.Tick(now) =>
      val next = model.countdown match
        case Countdown.Running(totalMillis, deadline, _) =>
          if remainingMillis(deadline, now) == 0L then Countdown.Finished
          else Countdown.Running(totalMillis, deadline, now)
        case other => other
      (model.copy(countdown = next), PageEffect.None)
    case Msg.CelebrationAnimationFinished =>
      (model.copy(isCelebrating = false), PageEffect.None)

  def countdownView(totalMillis: Long, deadline: Instant, observedAt: Instant): Html[Msg] =
    div(
      p(text(secondsRemaining(deadline, observedAt).toString)),
      Progress(progressPercent(totalMillis, deadline, observedAt))
    )

  def celebrationView: Html[Msg] =
    div(
      _class := "animate-celebrate",
      onEvent[Tyrian.Event, Msg](
        "animationend",
        _ => Msg.CelebrationAnimationFinished
      ).noPreventDefault.noStopPropagation
    )()
```

The 3-second introduction uses a deadline sampled locally. For a shared 30-second
round, store the server-provided deadline in the page model: the browser displays
the derived remainder, while the server decides whether a submitted answer is on
time. The client timer is never authority.

A 100 ms tick makes the number and `Progress` responsive without updating the
whole page on every animation frame. CSS can smooth the bar between ticks.

Animation completion is suitable for visual cleanup, such as removing a
celebration. Tyrian 0.14 has no named `onAnimationEnd` helper; `celebrationView`
uses its typed generic event handler. Do not use animation completion to enforce a round deadline. Reduced-motion
styles or an interrupted animation must not stall domain behavior.
