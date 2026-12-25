package marcel.test

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.parallel.*
import cats.syntax.traverse.*
import com.comcast.ip4s.IpAddress
import marcel.auth.*
import marcel.server.*
import marcel.values.*
import munit.CatsEffectSuite

import scala.concurrent.duration.{Duration, DurationInt, FiniteDuration}

/** Stateful password-login limiter behavior with a deterministic clock. */
class PasswordLoginFailureBudgetLimiterSpec extends CatsEffectSuite:

  private val guest =
    ClientAddress.Attributed(ClientAddress.bucketOf(IpAddress.fromString("203.0.113.7").get))
  private val other =
    ClientAddress.Attributed(ClientAddress.bucketOf(IpAddress.fromString("198.51.100.4").get))
  private val account = Email.unsafe("victim@example.com")
  private val otherAccount = Email.unsafe("other@example.com")

  private def limiterWithClock: IO[(PasswordLoginFailureBudgetLimiter, Ref[IO, FiniteDuration])] =
    for
      clock <- Ref.of[IO, FiniteDuration](Duration.Zero)
      limiter <- PasswordLoginFailureBudgetLimiter.withClock(clock.get)
    yield (limiter, clock)

  private def failTimes(
      limiter: PasswordLoginFailureBudgetLimiter,
      buckets: NonEmptyList[PasswordLoginBucketSpec],
      times: Int
  ): IO[Unit] =
    List.fill(times)(buckets).foldLeft(IO.unit)((acc, spec) => acc *> limiter.chargeFailure(spec))

  test("a fresh login proceeds"):
    for
      (limiter, _) <- limiterWithClock
      verdict <- limiter.admit(PasswordLoginFailureBudgetLimiter.loginBuckets(guest, account))
    yield assertEquals(verdict, PasswordLoginBudgetDecision.Proceed)

  test("an attributed client is slowed, refused, then recovers as its bucket drains"):
    val buckets = PasswordLoginFailureBudgetLimiter.loginBuckets(guest, account)
    for
      (limiter, clock) <- limiterWithClock
      // Spread failures across accounts so this test isolates the per-client layer.
      _ <- (1 to 15).toList.foldLeft(IO.unit)((acc, index) =>
        acc *> limiter.chargeFailure(
          PasswordLoginFailureBudgetLimiter.loginBuckets(
            guest,
            Email.unsafe(s"target-$index@example.com")
          )
        )
      )
      refused <- limiter.admit(buckets)
      _ <- clock.set(2.minutes)
      recovered <- limiter.admit(buckets)
    yield
      assert(refused.isInstanceOf[PasswordLoginBudgetDecision.Refuse])
      assertEquals(recovered, PasswordLoginBudgetDecision.Proceed)

  test("the per-account layer slows guesses spread across client addresses"):
    val addresses = (1 to 6).toList.map(index =>
      ClientAddress.Attributed(
        ClientAddress.bucketOf(IpAddress.fromString(s"198.51.100.$index").get)
      )
    )
    for
      (limiter, _) <- limiterWithClock
      _ <- addresses.foldLeft(IO.unit)((acc, address) =>
        acc *> limiter.chargeFailure(
          PasswordLoginFailureBudgetLimiter.loginBuckets(address, account)
        )
      )
      verdict <- limiter.admit(PasswordLoginFailureBudgetLimiter.loginBuckets(other, account))
    yield assertEquals(
      verdict,
      PasswordLoginBudgetDecision.Slow(PasswordLoginFailureBudget.perAccountSlowdown)
    )

  test("a successful login clears the account bucket but not the client bucket"):
    val victim = PasswordLoginFailureBudgetLimiter.loginBuckets(guest, account)
    val otherTarget = PasswordLoginFailureBudgetLimiter.loginBuckets(guest, otherAccount)
    for
      (limiter, _) <- limiterWithClock
      _ <- failTimes(limiter, victim, 12)
      _ <- limiter.recordSuccess(victim)
      sameClient <- limiter.admit(otherTarget)
      clearedAccount <- limiter.admit(
        PasswordLoginFailureBudgetLimiter.loginBuckets(other, account)
      )
    yield
      assertEquals(sameClient, PasswordLoginBudgetDecision.Slow(2.seconds))
      assertEquals(clearedAccount, PasswordLoginBudgetDecision.Proceed)

  test("the app-wide login ceiling congests a caller with no failures of its own"):
    val spread = (1 to PasswordLoginFailureBudget.loginGlobalAllowance + 1).toList
    for
      (limiter, _) <- limiterWithClock
      _ <- spread.foldLeft(IO.unit)((acc, index) =>
        val address = ClientAddress.Attributed(
          ClientAddress.bucketOf(
            IpAddress.fromString(s"198.51.${index / 250}.${index % 250 + 1}").get
          )
        )
        acc *> limiter.chargeFailure(
          PasswordLoginFailureBudgetLimiter.loginBuckets(
            address,
            Email.unsafe(s"account-$index@example.com")
          )
        )
      )
      verdict <- limiter.admit(PasswordLoginFailureBudgetLimiter.loginBuckets(other, otherAccount))
    yield assertEquals(
      verdict,
      PasswordLoginBudgetDecision.Congested(PasswordLoginFailureBudget.ceilingDelay)
    )

  test("a shared client bucket slows but never refuses"):
    val buckets = PasswordLoginFailureBudgetLimiter.loginBuckets(
      ClientAddress.Shared("127.0.0.1/32"),
      account
    )
    for
      (limiter, _) <- limiterWithClock
      _ <- failTimes(limiter, buckets, 200)
      verdict <- limiter.admit(buckets)
    yield assertEquals(
      verdict,
      PasswordLoginBudgetDecision.Slow(PasswordLoginFailureBudget.sharedClientSlowdown)
    )

  test("a saturated identity map still records the fixed app-wide login ceiling"):
    for
      clock <- Ref.of[IO, FiniteDuration](Duration.Zero)
      limiter <- PasswordLoginFailureBudgetLimiter.withClock(clock.get, maxBuckets = 4)
      _ <- (1 to PasswordLoginFailureBudget.loginGlobalAllowance + 1).toList.foldLeft(IO.unit)(
        (acc, index) =>
          val address = ClientAddress.Attributed(
            ClientAddress.bucketOf(
              IpAddress.fromString(s"198.51.${index / 250}.${index % 250 + 1}").get
            )
          )
          acc *> limiter.chargeFailure(
            PasswordLoginFailureBudgetLimiter.loginBuckets(
              address,
              Email.unsafe(s"flood-$index@example.com")
            )
          )
      )
      verdict <- limiter.admit(PasswordLoginFailureBudgetLimiter.loginBuckets(other, otherAccount))
    yield assertEquals(
      verdict,
      PasswordLoginBudgetDecision.Congested(PasswordLoginFailureBudget.ceilingDelay)
    )

  private def reserveTimes(
      limiter: PasswordLoginFailureBudgetLimiter,
      buckets: NonEmptyList[PasswordLoginBucketSpec],
      times: Int
  ): IO[List[PasswordLoginBudgetDecision]] =
    List.fill(times)(limiter.reserve(buckets)).sequence

  test("reservations admit exactly the allowance and refuse the next one"):
    val resetBuckets = PasswordLoginFailureBudgetLimiter.resetRequestBuckets(guest)
    val allowance = PasswordLoginFailureBudget.resetRequestPerClientAllowance
    for
      (limiter, _) <- limiterWithClock
      admitted <- reserveTimes(limiter, resetBuckets, allowance)
      refused <- limiter.reserve(resetBuckets)
    yield
      assertEquals(admitted, List.fill(allowance)(PasswordLoginBudgetDecision.Proceed))
      assert(refused.isInstanceOf[PasswordLoginBudgetDecision.Refuse], refused.toString)

  test("a refused reservation is not charged, so the bucket frees one slot per drain step"):
    val resetBuckets = PasswordLoginFailureBudgetLimiter.resetRequestBuckets(guest)
    val allowance = PasswordLoginFailureBudget.resetRequestPerClientAllowance
    val window = PasswordLoginFailureBudget.resetRequestWindow
    for
      (limiter, clock) <- limiterWithClock
      _ <- reserveTimes(limiter, resetBuckets, allowance + 10)
      _ <- clock.set(window / allowance.toLong + 1.second)
      oneFreed <- limiter.reserve(resetBuckets)
      thenFull <- limiter.reserve(resetBuckets)
    yield
      assertEquals(oneFreed, PasswordLoginBudgetDecision.Proceed)
      assert(thenFull.isInstanceOf[PasswordLoginBudgetDecision.Refuse], thenFull.toString)

  test("reservations for reset requests never spend the login budget or another client's"):
    val resetBuckets = PasswordLoginFailureBudgetLimiter.resetRequestBuckets(guest)
    val loginBuckets = PasswordLoginFailureBudgetLimiter.loginBuckets(guest, account)
    for
      (limiter, _) <- limiterWithClock
      _ <- reserveTimes(limiter, resetBuckets, 20)
      login <- limiter.admit(loginBuckets)
      otherClient <- limiter.reserve(PasswordLoginFailureBudgetLimiter.resetRequestBuckets(other))
    yield
      assertEquals(login, PasswordLoginBudgetDecision.Proceed)
      assertEquals(otherClient, PasswordLoginBudgetDecision.Proceed)

  test("a shared client address is slowed on reset-link requests, never refused"):
    val resetBuckets =
      PasswordLoginFailureBudgetLimiter.resetRequestBuckets(ClientAddress.Shared("127.0.0.1/32"))
    for
      (limiter, _) <- limiterWithClock
      verdicts <- reserveTimes(limiter, resetBuckets, 100)
    yield assertEquals(
      verdicts.last,
      PasswordLoginBudgetDecision.Slow(PasswordLoginFailureBudget.sharedClientSlowdown)
    )

  test("concurrent reservations released together still admit exactly the allowance"):
    val resetBuckets = PasswordLoginFailureBudgetLimiter.resetRequestBuckets(guest)
    val allowance = PasswordLoginFailureBudget.resetRequestPerClientAllowance
    for
      (limiter, _) <- limiterWithClock
      startGate <- Deferred[IO, Unit]
      verdicts <- List
        .fill(allowance * 5)(startGate.get *> limiter.reserve(resetBuckets))
        .parSequence
        .both(startGate.complete(()))
        .map(_._1)
    yield
      assertEquals(verdicts.count(_ == PasswordLoginBudgetDecision.Proceed), allowance)
      assertEquals(
        verdicts.count(_.isInstanceOf[PasswordLoginBudgetDecision.Refuse]),
        allowance * 4
      )
