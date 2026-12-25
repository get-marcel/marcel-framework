package marcel.effects

import marcel.core.Effect
import marcel.runtime.WallClock

import java.time.Instant
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.{Duration, FiniteDuration, SECONDS}

/** The live [[Clock]]: apps wire the `SystemClock` object into their `AppEffects`. Tests use
  * [[FrozenClock]], or subclass `SystemClock` and override `now_!`.
  */
class SystemClock extends Clock derives Effect:
  def now_!()(using ReadEffect): Instant = WallClock.unsafeNow()

object SystemClock extends SystemClock

/** Frozen-clock fake for tests: every call to `now_!` returns the same `at`. Extends `SystemClock`
  * so any future pure helpers added to the Live class are inherited and only the IO call is
  * replaced.
  *
  * Usage:
  * {{{
  *   val testEffects = AppMain.effects.copy(clock = FrozenClock(Instant.parse("2026-01-01T00:00:00Z")))
  * }}}
  */
final class FrozenClock(at: Instant) extends SystemClock:
  override def now_!()(using ReadEffect): Instant = at

object FrozenClock:
  def at(t: Instant): FrozenClock = new FrozenClock(t)

/** A `Clock` whose "now" the caller moves by hand — the general form of [[FrozenClock]].
  * `AtomicReference`, not `var`: the driver writes from the compute pool while the app's handlers
  * read from the blocking pool.
  */
final class MovableClock(startingAt: Instant) extends SystemClock:

  private val current: AtomicReference[Instant] = new AtomicReference(startingAt)

  def currentInstant: Instant = current.get()

  /** A backwards jump throws: event-log timestamps, job due-times and entity `createdAt` stamps all
    * assume time never runs backwards.
    */
  def moveTo(instant: Instant): Instant =
    current.updateAndGet { currentInstant =>
      if instant.isBefore(currentInstant) then
        throw new IllegalArgumentException(
          s"MovableClock.moveTo($instant) would move the clock backwards from $currentInstant; " +
            "time only moves forward in a scenario"
        )
      else instant
    }

  /** A negative duration throws for the same reason a backwards [[moveTo]] does. */
  def advanceBy(by: FiniteDuration): Instant =
    require(
      by >= Duration.Zero,
      s"MovableClock.advanceBy($by): a clock cannot move backwards"
    )
    current.updateAndGet(MovableClock.after(_, by))

  override def now_!()(using ReadEffect): Instant = current.get()

object MovableClock:

  /** Where a clock standing at `instant` lands after `by`. Scenario validation walks its own cursor
    * with this same function, so a pre-run refusal cannot disagree with where the run's clock goes.
    */
  def after(instant: Instant, by: FiniteDuration): Instant =
    val wholeSeconds = by.toSeconds
    val subSecondNanos = (by - FiniteDuration(wholeSeconds, SECONDS)).toNanos
    instant.plusSeconds(wholeSeconds).plusNanos(subSecondNanos)
