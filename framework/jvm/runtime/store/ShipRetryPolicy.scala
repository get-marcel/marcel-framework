package marcel.runtime.store

import cats.effect.IO
import marcel.runtime.MarcelLog

import scala.concurrent.duration.*

/** A point on the monotonic clock that bounds a retried S3 operation. */
final case class RetryDeadline(at: FiniteDuration):
  /** The time a request starting at `now` may take, or `None` under the SDK timer's 1 ms unit. */
  def usableTimeAt(now: FiniteDuration): Option[FiniteDuration] =
    Some(at - now).filter(_ >= 1.millisecond)

/** The budget of a retried S3 operation and the waits between its tries. */
final case class ShipRetryPolicy(
    budget: FiniteDuration,
    firstDelay: FiniteDuration,
    maxDelay: FiniteDuration,
    attemptBound: FiniteDuration
):
  /** The wait before retry number `retry`, counting from 1. */
  def delayBefore(retry: Int): FiniteDuration =
    val doublings = math.min(math.max(retry - 1, 0), 30)
    (firstDelay * (1L << doublings)).min(maxDelay)

  def cappedAt(limit: FiniteDuration): ShipRetryPolicy = copy(budget = budget.min(limit))

  /** Repeats `attempt` until it returns `Right`, or until no more than `attemptBound` of the budget
    * is left, when the last `Left` is final. Each try gets the previous `Left` and the deadline of
    * its S3 calls.
    */
  def retrying[R, A](label: String)(
      attempt: (Option[R], RetryDeadline) => IO[Either[R, A]]
  ): IO[Either[R, A]] =
    IO.monotonic.flatMap { startedAt =>
      val deadline = RetryDeadline(startedAt + budget)
      def loop(retries: Int, previous: Option[R]): IO[Either[R, A]] =
        attempt(previous, deadline).flatMap {
          case Right(settled) => IO.pure(Right(settled))
          case Left(pending) =>
            IO.monotonic.flatMap { now =>
              val room = deadline.at - attemptBound - now
              if room <= Duration.Zero then IO.pure(Left(pending))
              else
                val delay = delayBefore(retries + 1).min(room)
                MarcelLog.line(None, s"$label: $pending; retrying in $delay") *>
                  IO.sleep(delay) *> loop(retries + 1, Some(pending))
            }
        }
      loop(0, None)
    }

object ShipRetryPolicy:
  val Default: ShipRetryPolicy =
    ShipRetryPolicy(5.minutes, 250.millis, 5.seconds, AwsS3Ops.BaseAttemptTimeout)
