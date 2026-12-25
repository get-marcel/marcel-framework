package marcel.server

import marcel.auth.*
import marcel.core.*
import marcel.values.*

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import cats.effect.std.Semaphore
import marcel.i18n.{FrameworkCopy, Message, Messages}
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.headers.`Retry-After`
import org.http4s.{Response, Status}

import scala.concurrent.duration.{DurationInt, FiniteDuration}

private[marcel] enum PasswordLoginBucketKey:
  case Client(address: String)

  case ResetRequestClient(address: String)

  case Account(identity: String)

  case Global

  def isAttackerMintable: Boolean = this match
    case Global => false
    case _ => true

/** One counter plus the rule for reading it: how much it tolerates, how fast it drains, and what
  * exceeding it means. Built by [[PasswordLoginFailureBudgetLimiter.loginBuckets]] so the login
  * route cannot forget a layer.
  */
private[marcel] final case class PasswordLoginBucketSpec(
    key: PasswordLoginBucketKey,
    allowance: Int,
    window: FiniteDuration,
    overflow: PasswordLoginBudgetOverflow
)

/** In memory on purpose: failed guesses must not reach the event log. */
final class PasswordLoginFailureBudgetLimiter private (
    buckets: Ref[IO, Map[PasswordLoginBucketKey, PasswordLoginFailureBudgetLimiter.Bucket]],
    /** One single-permit admission gate, held only while a congested attempt serves its delay. That
      * is what turns the app-wide ceiling into a THROUGHPUT bound (one attempt per delay) instead
      * of a latency tax that N concurrent connections shrug off. The permit is released before the
      * attempt runs, so a slow handler never blocks the queue behind it.
      */
    admissionPermit: Semaphore[IO],
    monotonic: IO[FiniteDuration],
    maxBuckets: Int
):
  import PasswordLoginFailureBudgetLimiter.Bucket

  /** The verdict for an attempt about to be made: the strictest of every layer's.
    *
    * `NonEmptyList` rather than `List` so "throttled" cannot be spelled two ways. With a plain
    * list, `Some(Nil)` reads as gated at the call site while folding to `Proceed` and charging
    * nothing — an illegal state on a security control that no test would catch.
    */
  def admit(specs: NonEmptyList[PasswordLoginBucketSpec]): IO[PasswordLoginBudgetDecision] =
    for
      now <- monotonic
      current <- buckets.get
    yield specs.foldLeft(PasswordLoginBudgetDecision.Proceed: PasswordLoginBudgetDecision) {
      (verdict, spec) =>
        PasswordLoginBudgetDecision.worse(verdict, decisionFor(spec, current.get(spec.key), now))
    }

  def reserve(specs: NonEmptyList[PasswordLoginBucketSpec]): IO[PasswordLoginBudgetDecision] =
    monotonic.flatMap(now =>
      buckets.modify { current =>
        val charged = specs.foldLeft(current)(charge(now))
        val verdict =
          specs.foldLeft(PasswordLoginBudgetDecision.Proceed: PasswordLoginBudgetDecision) {
            (worstVerdict, spec) =>
              PasswordLoginBudgetDecision.worse(
                worstVerdict,
                decisionFor(spec, charged.get(spec.key), now)
              )
          }
        verdict match
          case PasswordLoginBudgetDecision.Refuse(_) => (current, verdict)
          case _ => (charged, verdict)
      }
    )

  /** Charge one failure to every layer. */
  def chargeFailure(specs: NonEmptyList[PasswordLoginBucketSpec]): IO[Unit] =
    monotonic.flatMap(now => buckets.update(current => specs.foldLeft(current)(charge(now))))

  /** A success clears the TARGETED account's budget — the owner just proved themselves, so the
    * failures accumulated against their address were noise, not an attack in progress.
    *
    * Neither the per-client bucket nor the app-wide ceiling is cleared, and that asymmetry is the
    * point. An attacker holding one valid account could otherwise interleave a success between
    * guesses and reset their own budget forever, which would defeat the per-client layer entirely.
    * Those two buckets drain by time only.
    */
  def recordSuccess(specs: NonEmptyList[PasswordLoginBucketSpec]): IO[Unit] =
    val accountScoped =
      specs.toList.map(_.key).collect { case key: PasswordLoginBucketKey.Account => key }
    if accountScoped.isEmpty then IO.unit else buckets.update(_ -- accountScoped)

  /** Serve a congested attempt's wait while holding the login gate's single admission permit, so
    * concurrent callers queue rather than all waiting in parallel and then proceeding together.
    */
  def congest(delay: FiniteDuration): IO[Unit] =
    admissionPermit.permit.use(_ => IO.sleep(delay))

  private def decisionFor(
      spec: PasswordLoginBucketSpec,
      bucket: Option[Bucket],
      now: FiniteDuration
  ): PasswordLoginBudgetDecision =
    bucket.fold(PasswordLoginBudgetDecision.Proceed) { held =>
      val level =
        PasswordLoginFailureBudget.drained(
          held.level,
          now - held.updatedAt,
          spec.allowance,
          spec.window
        )
      PasswordLoginFailureBudget.decide(level, spec.allowance, spec.window, spec.overflow)
    }

  private def charge(now: FiniteDuration)(
      current: Map[PasswordLoginBucketKey, Bucket],
      spec: PasswordLoginBucketSpec
  ): Map[PasswordLoginBucketKey, Bucket] =
    current.get(spec.key) match
      case Some(held) =>
        val level =
          PasswordLoginFailureBudget.drained(
            held.level,
            now - held.updatedAt,
            spec.allowance,
            spec.window
          )
        current.updated(spec.key, Bucket(level + 1.0, now, spec.allowance, spec.window))
      // The app-wide ceiling is always recorded. It is one fixed counter, so it cannot be the
      // thing that fills the map — and it is the layer everything else degrades ONTO, so dropping
      // it would turn the cap from "stop tracking new identities" into "stop limiting at all". An
      // attacker who floods the map (one IPv6 /48 mints 65k distinct /64 buckets) could otherwise
      // reach a saturated map before the login ceiling has recorded its first failure, which would
      // otherwise leave login unbounded.
      case None if !spec.key.isAttackerMintable =>
        current.updated(spec.key, Bucket(1.0, now, spec.allowance, spec.window))
      case None =>
        // Past the cap we stop tracking NEW attacker-mintable identities rather than growing
        // without bound: the per-client and per-account layers degrade to "not tracked" while the
        // ceiling above keeps bounding the total.
        val swept = if current.sizeIs >= maxBuckets then sweep(current, now) else current
        if swept.sizeIs >= maxBuckets then swept
        else swept.updated(spec.key, Bucket(1.0, now, spec.allowance, spec.window))

  /** Drop every bucket that has drained back to empty — they are indistinguishable from absent. */
  private def sweep(
      current: Map[PasswordLoginBucketKey, Bucket],
      now: FiniteDuration
  ): Map[PasswordLoginBucketKey, Bucket] =
    current.filter { (_, held) =>
      PasswordLoginFailureBudget.drained(
        held.level,
        now - held.updatedAt,
        held.allowance,
        held.window
      ) > 0.0
    }

object PasswordLoginFailureBudgetLimiter:
  /** How many attacker-mintable identities the process tracks at once. Past it the per-client and
    * per-account layers stop admitting new keys and the app-wide ceiling — which is never subject
    * to the cap — carries the load alone.
    */
  private[marcel] val MaxBuckets: Int = 100_000

  private[marcel] final case class Bucket(
      level: Double,
      updatedAt: FiniteDuration,
      allowance: Int,
      window: FiniteDuration
  )

  def create: IO[PasswordLoginFailureBudgetLimiter] = withClock(IO.monotonic)

  /** Test-clock integration point: drive the limiter from an explicit clock instead of the real
    * one, and from a cap small enough that saturation is reachable in a test rather than only in an
    * attack.
    */
  private[marcel] def withClock(
      monotonic: IO[FiniteDuration],
      maxBuckets: Int = MaxBuckets
  ): IO[PasswordLoginFailureBudgetLimiter] =
    for
      buckets <- Ref.of[IO, Map[PasswordLoginBucketKey, Bucket]](Map.empty)
      permit <- Semaphore[IO](1)
    yield new PasswordLoginFailureBudgetLimiter(buckets, permit, monotonic, maxBuckets)

  /** The layers a password login is charged to: this client, the account being targeted, and the
    * whole app. Only the client layer may end in a refusal.
    */
  def loginBuckets(
      client: ClientAddress,
      account: Email
  ): NonEmptyList[PasswordLoginBucketSpec] =
    NonEmptyList.of(
      clientBucket(client),
      PasswordLoginBucketSpec(
        PasswordLoginBucketKey.Account(account.value),
        allowance = PasswordLoginFailureBudget.loginPerAccountAllowance,
        window = PasswordLoginFailureBudget.loginPerAccountWindow,
        overflow =
          PasswordLoginBudgetOverflow.SlowDown(PasswordLoginFailureBudget.perAccountSlowdown)
      ),
      globalBucket
    )

  def resetRequestBuckets(client: ClientAddress): NonEmptyList[PasswordLoginBucketSpec] =
    NonEmptyList.one(
      PasswordLoginBucketSpec(
        PasswordLoginBucketKey.ResetRequestClient(client.key),
        allowance = PasswordLoginFailureBudget.resetRequestPerClientAllowance,
        window = PasswordLoginFailureBudget.resetRequestWindow,
        overflow =
          if client.isAttributed then PasswordLoginBudgetOverflow.RefuseImmediately
          else PasswordLoginBudgetOverflow.SlowDown(PasswordLoginFailureBudget.sharedClientSlowdown)
      )
    )

  private def clientBucket(client: ClientAddress): PasswordLoginBucketSpec =
    PasswordLoginBucketSpec(
      PasswordLoginBucketKey.Client(client.key),
      allowance = PasswordLoginFailureBudget.loginPerClientAllowance,
      window = 1.minute,
      // Refusing is only ever aimed at the caller who overspent. When the address could not be
      // attributed to one caller — no usable forwarded chain, so this bucket is the proxy and
      // therefore everybody — a refusal would be a denial of service against every legitimate
      // client, triggerable by whoever fills it. Same rule as the ceiling and the account budget:
      // a shared bucket slows, it does not close.
      overflow =
        if client.isAttributed then PasswordLoginBudgetOverflow.BackOffThenRefuse
        else PasswordLoginBudgetOverflow.SlowDown(PasswordLoginFailureBudget.sharedClientSlowdown)
    )

  private def globalBucket: PasswordLoginBucketSpec =
    PasswordLoginBucketSpec(
      PasswordLoginBucketKey.Global,
      allowance = PasswordLoginFailureBudget.loginGlobalAllowance,
      window = 1.hour,
      overflow = PasswordLoginBudgetOverflow.Congest(PasswordLoginFailureBudget.ceilingDelay)
    )

/** How an attempt ended, from the limiter's point of view. The route builds the response either
  * way; this only says whether the attempt should be charged to the budget.
  */
enum PasswordLoginAttempt:
  case Accepted(response: Response[IO])

  /** The submitted email/password pair was not accepted. */
  case Rejected(response: Response[IO])

/** The HTTP boundary of the password-login failure-budget limiter. */
object PasswordLoginGate:
  private val tooManyAttempts: OperationError =
    OperationError.Permission(
      "TOO_MANY_ATTEMPTS",
      Message(FrameworkCopy.tooManyAttempts)
    )

  def guard(
      limiter: PasswordLoginFailureBudgetLimiter,
      buckets: NonEmptyList[PasswordLoginBucketSpec],
      messages: Messages
  )(
      attempt: IO[PasswordLoginAttempt]
  ): IO[Response[IO]] =
    limiter
      .admit(buckets)
      .flatMap(verdict => serve(limiter, verdict, messages)(settle(limiter, buckets, attempt)))

  def guardCharged(
      limiter: PasswordLoginFailureBudgetLimiter,
      buckets: NonEmptyList[PasswordLoginBucketSpec],
      messages: Messages
  )(
      attempt: IO[Response[IO]]
  ): IO[Response[IO]] =
    limiter
      .reserve(buckets)
      .flatMap(verdict => serve(limiter, verdict, messages)(attempt))

  private def serve(
      limiter: PasswordLoginFailureBudgetLimiter,
      verdict: PasswordLoginBudgetDecision,
      messages: Messages
  )(proceed: IO[Response[IO]]): IO[Response[IO]] =
    verdict match
      case PasswordLoginBudgetDecision.Refuse(retryAfter) => IO.pure(refusal(retryAfter, messages))
      case PasswordLoginBudgetDecision.Congested(delay) =>
        limiter.congest(delay) *> proceed
      case PasswordLoginBudgetDecision.Slow(delay) => IO.sleep(delay) *> proceed
      case PasswordLoginBudgetDecision.Proceed => proceed

  /** The 429. Deliberately says nothing about which credential was wrong or whether the row it
    * named exists — an attacker learns only that they are being slowed down.
    *
    * The body goes through [[OperationRejectedBody]], the same builder every other refusal uses, so
    * a caller parses ONE shape: the locale-independent `message` plus the rendered `text`. Hand-
    * assembling it here is how the `text` went missing from this one refusal.
    */
  private def refusal(retryAfter: FiniteDuration, messages: Messages): Response[IO] =
    Response[IO](Status.TooManyRequests)
      .withEntity(OperationRejectedBody.of(List(tooManyAttempts), messages))
      .putHeaders(`Retry-After`.unsafeFromLong(math.max(1L, retryAfter.toSeconds)))

  private def settle(
      limiter: PasswordLoginFailureBudgetLimiter,
      specs: NonEmptyList[PasswordLoginBucketSpec],
      attempt: IO[PasswordLoginAttempt]
  ): IO[Response[IO]] =
    attempt.flatMap {
      case PasswordLoginAttempt.Accepted(response) => limiter.recordSuccess(specs).as(response)
      case PasswordLoginAttempt.Rejected(response) => limiter.chargeFailure(specs).as(response)
    }
