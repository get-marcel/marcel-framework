package marcel.test

import cats.effect.IO
import marcel.page.*
import marcel.ui.*
import munit.FunSuite
import tyrian.*
import tyrian.Html.*

import java.time.Instant
import scala.concurrent.duration.*

/** Compile-checked source for the countdown and animation recipes in the frontend Tyrian skill. */
object SubscriptionExamples:

  enum Countdown:
    case Idle
    case Running(totalMillis: Long, deadline: Instant, observedAt: Instant)
    case Finished

  case class Model(countdown: Countdown, isCelebrating: Boolean = false)

  enum Msg:
    case StartIntroClicked
    case StartRoundClicked
    case Started(total: FiniteDuration, now: Instant)
    case Tick(now: Instant)
    case CelebrationAnimationFinished

  val init: Model = Model(Countdown.Idle)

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
      Sub
        .every[IO](100.millis, "countdown-clock")
        .map: date =>
          Msg.Tick(Instant.ofEpochMilli(date.getTime().toLong))
    case Countdown.Idle | Countdown.Finished => Sub.None

  def update(model: Model, msg: Msg): (Model, PageEffect[Msg, Any, Unit]) = msg match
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

  def view(model: Model): Html[Msg] = model.countdown match
    case Countdown.Running(totalMillis, deadline, observedAt) =>
      div(
        p(text(secondsRemaining(deadline, observedAt).toString)),
        Progress(progressPercent(totalMillis, deadline, observedAt)),
        if model.isCelebrating then
          div(
            _class := "animate-celebrate",
            onEvent[Tyrian.Event, Msg](
              "animationend",
              _ => Msg.CelebrationAnimationFinished
            ).noPreventDefault.noStopPropagation
          )()
        else Html.empty
      )
    case Countdown.Idle | Countdown.Finished => Html.empty

class SubscriptionExamplesSpec extends FunSuite:
  import SubscriptionExamples.*

  private val start = Instant.parse("2026-09-05T12:00:00Z")
  private val deadline = start.plusSeconds(30L)

  test("remainingMillis clamps delayed ticks at zero"):
    assertEquals(remainingMillis(deadline, start), 30000L)
    assertEquals(remainingMillis(deadline, start.plusMillis(12750L)), 17250L)
    assertEquals(remainingMillis(deadline, deadline.plusSeconds(8L)), 0L)

  test("secondsRemaining rounds up for the visible countdown"):
    assertEquals(secondsRemaining(deadline, start.plusMillis(27000L)), 3L)
    assertEquals(secondsRemaining(deadline, start.plusMillis(29001L)), 1L)
    assertEquals(secondsRemaining(deadline, deadline), 0L)

  test("progressPercent derives from elapsed wall time and stays within the progress range"):
    assertEquals(progressPercent(30000L, deadline, start), 100.0)
    assertEquals(progressPercent(30000L, deadline, start.plusSeconds(15L)), 50.0)
    assertEquals(progressPercent(30000L, deadline, deadline.plusSeconds(1L)), 0.0)
    assertEquals(progressPercent(0L, deadline, start), 0.0)
