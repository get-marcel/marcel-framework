package marcel.auth

import scala.concurrent.duration.{Duration, DurationInt, DurationLong, FiniteDuration}

enum PasswordLoginBudgetOverflow:
  case BackOffThenRefuse

  /** Delay, forever, and never refuse. The per-account login bucket: refusing would hand an account
    * lockout to anyone who knows a victim's email address.
    */
  case SlowDown(delay: FiniteDuration)

  case Congest(delay: FiniteDuration)

  case RefuseImmediately

/** What the boundary must do with an attempt.
  *
  * Ordered by severity so the layers' verdicts combine by taking the worst
  * ([[PasswordLoginBudgetDecision.worse]]).
  */
enum PasswordLoginBudgetDecision:
  case Proceed
  case Slow(delay: FiniteDuration)

  /** Wait, and take your turn: the boundary holds password login's single admission permit for
    * `delay`, so concurrent callers queue instead of proceeding in parallel.
    */
  case Congested(delay: FiniteDuration)
  case Refuse(retryAfter: FiniteDuration)

object PasswordLoginBudgetDecision:
  private def severity(decision: PasswordLoginBudgetDecision): (Int, FiniteDuration) =
    decision match
      case Proceed => (0, Duration.Zero)
      case Slow(delay) => (1, delay)
      case Congested(delay) => (2, delay)
      case Refuse(retryAfter) => (3, retryAfter)

  /** The stricter of two verdicts: a refusal beats a delay, and between two of a kind the longer
    * wait wins.
    */
  def worse(
      left: PasswordLoginBudgetDecision,
      right: PasswordLoginBudgetDecision
  ): PasswordLoginBudgetDecision =
    val (leftRank, leftWait) = severity(left)
    val (rightRank, rightWait) = severity(right)
    if leftRank > rightRank then left
    else if rightRank > leftRank then right
    else if leftWait >= rightWait then left
    else right

object PasswordLoginFailureBudget:
  /** Password-login failures one attributed client may make per minute before pushback starts. */
  val loginPerClientAllowance: Int = 10

  /** Password-login failures across the app per hour before attempts are serialized. */
  val loginGlobalAllowance: Int = 600

  /** Per-account budget on `POST /__marcel/auth/login`, in failures per window. Slowdown-only — see
    * [[PasswordLoginBudgetOverflow.SlowDown]] for why it may never refuse.
    */
  val loginPerAccountAllowance: Int = 5
  val loginPerAccountWindow: FiniteDuration = 15.minutes

  val resetRequestPerClientAllowance: Int = 5
  val resetRequestWindow: FiniteDuration = 1.hour

  /** First delay once a bucket is over its allowance; it doubles per further failure up to
    * [[maxDelay]].
    */
  val firstDelay: FiniteDuration = 1.second
  val maxDelay: FiniteDuration = 8.seconds

  /** How far over the allowance a refusable bucket goes before it starts answering 429. Four extra
    * failures means a client sees 1s, 2s, 4s and 8s of pushback before the first refusal — gentle
    * enough that a human mistyping a password never reaches it.
    */
  val refuseAfter: Int = 4

  /** The fixed slowdown applied to a login once the targeted ACCOUNT is over its allowance. */
  val perAccountSlowdown: FiniteDuration = 2.seconds

  /** The fixed slowdown applied when the caller's address could not be attributed to one client, so
    * the bucket covers everyone behind a proxy. Never a refusal — see
    * `PasswordLoginFailureBudgetLimiter.loginBuckets`.
    */
  val sharedClientSlowdown: FiniteDuration = 2.seconds

  /** The delay every login attempt waits once the APP-WIDE ceiling is exceeded — and, because that
    * layer congests rather than merely slows, also the period of the resulting throughput bound:
    * one attempt per `ceilingDelay` for the whole login endpoint, or ~43k a day.
    */
  val ceilingDelay: FiniteDuration = 2.seconds

  /** Drain `level` by the time that has passed. `allowance` failures leak away over one `window`.
    */
  def drained(
      level: Double,
      elapsed: FiniteDuration,
      allowance: Int,
      window: FiniteDuration
  ): Double =
    if elapsed <= Duration.Zero then level
    else
      val leaked = allowance.toDouble * (elapsed.toNanos.toDouble / window.toNanos.toDouble)
      math.max(0.0, level - leaked)

  def decide(
      level: Double,
      allowance: Int,
      window: FiniteDuration,
      overflow: PasswordLoginBudgetOverflow
  ): PasswordLoginBudgetDecision =
    // ceil, not floor: a leaked sliver must not hide an excess failure
    val over = math.ceil(level - allowance).toInt
    if over <= 0 then PasswordLoginBudgetDecision.Proceed
    else
      overflow match
        case PasswordLoginBudgetOverflow.BackOffThenRefuse =>
          if over > refuseAfter then
            PasswordLoginBudgetDecision.Refuse(drainTime(level, allowance, window))
          else PasswordLoginBudgetDecision.Slow(backoff(over))
        case PasswordLoginBudgetOverflow.SlowDown(delay) => PasswordLoginBudgetDecision.Slow(delay)
        case PasswordLoginBudgetOverflow.Congest(delay) =>
          PasswordLoginBudgetDecision.Congested(delay)
        case PasswordLoginBudgetOverflow.RefuseImmediately =>
          PasswordLoginBudgetDecision.Refuse(drainTime(level, allowance, window))

  /** `firstDelay` doubled once per failure past the allowance, capped at [[maxDelay]]. */
  def backoff(over: Int): FiniteDuration =
    val doublings = math.min(math.max(over - 1, 0), 16)
    val nanos = firstDelay.toNanos * (1L << doublings)
    if nanos >= maxDelay.toNanos then maxDelay else nanos.nanos

  /** How long until the bucket has drained back to its allowance — the `Retry-After` of a refusal.
    * Rounded up to a whole second, and never zero: a `Retry-After: 0` invites an immediate retry.
    */
  def drainTime(level: Double, allowance: Int, window: FiniteDuration): FiniteDuration =
    val excess = math.max(0.0, level - allowance)
    val nanos = excess / allowance.toDouble * window.toNanos.toDouble
    val seconds = math.max(1L, math.ceil(nanos / 1e9).toLong)
    seconds.seconds
