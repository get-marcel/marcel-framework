package marcel.effects

import java.time.Instant
import java.util.concurrent.ThreadLocalRandom
import java.util.random.RandomGenerator

/** A handler's retry budget, defaulting to [[RetryPolicy.default]].
  *
  * When retryable attempt `n` fails and the policy permits another, the next attempt is scheduled
  * `baseDelayMs * 2^(n - 1)` later, capped at `maxDelayMs`; it may run later than scheduled. With
  * `jitter`, the delay is drawn uniformly between half of it, rounded down to a whole millisecond,
  * and all of it.
  *
  * Override `retryPolicy` on the handler when the product needs another budget:
  *   - `RetryPolicy.exponential(maxAttempts = 3)`: schedules at most a minute and a half of backoff
  *     in total.
  *   - `RetryPolicy.none`: boot recovery may still re-run an unfinished attempt, so this is not an
  *     at-most-once guarantee.
  */
final case class RetryPolicy(
    maxAttempts: Int,
    baseDelayMs: Long,
    maxDelayMs: Long,
    jitter: Boolean
):
  require(maxAttempts >= 1, s"maxAttempts must be >= 1, got $maxAttempts")
  require(baseDelayMs >= 0L, s"baseDelayMs must be >= 0, got $baseDelayMs")
  require(
    maxDelayMs >= baseDelayMs,
    s"maxDelayMs ($maxDelayMs) must be >= baseDelayMs ($baseDelayMs)"
  )

  /** The instant the next attempt becomes eligible to run after the 1-based attempt `attemptNumber`
    * failed at `now`, or `None` when `attemptNumber` is `maxAttempts` or later.
    */
  def nextRetryAt(attemptNumber: Int, now: Instant): Option[Instant] =
    nextRetryAt(attemptNumber, now, ThreadLocalRandom.current())

  private[marcel] def nextRetryAt(
      attemptNumber: Int,
      now: Instant,
      random: RandomGenerator
  ): Option[Instant] =
    if attemptNumber >= maxAttempts then None
    else
      val uncapped =
        (baseDelayMs.toDouble * math.pow(2.0, (attemptNumber - 1).toDouble)).toLong
      val delay = math.min(uncapped, maxDelayMs)
      val wait = if jitter && delay > 0L then random.nextLong(delay / 2, delay + 1L) else delay
      Some(now.plusMillis(wait))

object RetryPolicy:

  /** Scheduled waits add up to between about 30¾ and 61½ minutes. */
  val default: RetryPolicy = exponential(maxAttempts = 8)

  /** The curve of [[default]] with a caller-supplied attempt count. */
  def exponential(maxAttempts: Int): RetryPolicy =
    RetryPolicy(maxAttempts, baseDelayMs = 30_000L, maxDelayMs = 1_800_000L, jitter = true)

  /** The delay starts at `baseDelayMs` and stops growing at `maxDelayMs`, both applied before
    * jitter; throws when `maxDelayMs` is below `baseDelayMs`.
    */
  def exponential(
      maxAttempts: Int,
      baseDelayMs: Long,
      maxDelayMs: Long,
      jitter: Boolean = true
  ): RetryPolicy =
    RetryPolicy(maxAttempts, baseDelayMs, maxDelayMs, jitter)

  /** Constant delay between attempts. Useful when the destination has a known cadence (poll-job
    * integrations) or when exponential backoff would interact badly with rate limits.
    */
  def fixed(maxAttempts: Int, delayMs: Long): RetryPolicy =
    RetryPolicy(
      maxAttempts = maxAttempts,
      baseDelayMs = delayMs,
      maxDelayMs = delayMs,
      jitter = false
    )

  /** No retries. `maxAttempts = 1` means the first failure is terminal. */
  val none: RetryPolicy =
    RetryPolicy(maxAttempts = 1, baseDelayMs = 0L, maxDelayMs = 0L, jitter = false)
