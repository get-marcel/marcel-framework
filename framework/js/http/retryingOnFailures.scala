package marcel.http

import cats.data.NonEmptyList
import cats.effect.IO

import scala.concurrent.duration.{Duration, FiniteDuration}

/** Runs `attempt` and repeats it while `isFailure` holds for its result. The first attempt always
  * runs. Waits follow `backoff`, then repeat its last delay. No retry starts at or after
  * `deadline`, counted from the start of the first attempt, even when a wait resumes late. Once the
  * next wait would reach the deadline, the last failure is returned without waiting. A deadline
  * that is not positive is refused.
  */
private[marcel] def retryingOnFailures[A](
    attempt: IO[A],
    backoff: NonEmptyList[FiniteDuration],
    deadline: FiniteDuration
)(isFailure: A => Boolean): IO[A] =
  require(deadline > Duration.Zero, s"retryingOnFailures needs a positive deadline, got $deadline")
  IO.monotonic.flatMap: startedAt =>
    val deadlineAt = startedAt + deadline

    def isPastDeadlineAfter(wait: FiniteDuration): IO[Boolean] =
      IO.monotonic.map(now => now + wait >= deadlineAt)

    def mayRetryAfter(wait: FiniteDuration): IO[Boolean] =
      isPastDeadlineAfter(wait).flatMap: wouldWaitPastDeadline =>
        if wouldWaitPastDeadline then IO.pure(false)
        else
          for
            _ <- IO.sleep(wait)
            hasResumedPastDeadline <- isPastDeadlineAfter(Duration.Zero)
          yield !hasResumedPastDeadline

    def retryFrom(delays: NonEmptyList[FiniteDuration]): IO[A] =
      val nextDelays = NonEmptyList.fromList(delays.tail).getOrElse(delays)
      for
        result <- attempt
        shouldRetry <- if isFailure(result) then mayRetryAfter(delays.head) else IO.pure(false)
        answer <- if shouldRetry then retryFrom(nextDelays) else IO.pure(result)
      yield answer

    retryFrom(backoff)
