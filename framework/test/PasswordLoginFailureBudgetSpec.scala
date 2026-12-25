package marcel.test

import marcel.auth.*
import munit.FunSuite

import scala.concurrent.duration.{Duration, DurationInt}

/** Pure password-login failure-budget arithmetic. */
class PasswordLoginFailureBudgetSpec extends FunSuite:

  private val minute = 1.minute

  test("a full allowance drains over one window and never below zero"):
    assertEquals(PasswordLoginFailureBudget.drained(10.0, minute, 10, minute), 0.0)
    assertEquals(PasswordLoginFailureBudget.drained(10.0, 30.seconds, 10, minute), 5.0)
    assertEquals(PasswordLoginFailureBudget.drained(2.0, 10.minutes, 10, minute), 0.0)
    assertEquals(PasswordLoginFailureBudget.drained(7.0, Duration.Zero, 10, minute), 7.0)

  test("the attributed-client delay doubles before a temporary refusal"):
    def verdict(level: Double): PasswordLoginBudgetDecision =
      PasswordLoginFailureBudget.decide(
        level,
        10,
        minute,
        PasswordLoginBudgetOverflow.BackOffThenRefuse
      )

    assertEquals(verdict(10.0), PasswordLoginBudgetDecision.Proceed)
    assertEquals(verdict(11.0), PasswordLoginBudgetDecision.Slow(1.second))
    assertEquals(verdict(12.0), PasswordLoginBudgetDecision.Slow(2.seconds))
    assertEquals(verdict(13.0), PasswordLoginBudgetDecision.Slow(4.seconds))
    assertEquals(
      verdict(14.0),
      PasswordLoginBudgetDecision.Slow(PasswordLoginFailureBudget.maxDelay)
    )
    assert(verdict(15.0).isInstanceOf[PasswordLoginBudgetDecision.Refuse])

  test("the account layer slows forever instead of creating an account lockout"):
    val verdict = PasswordLoginFailureBudget.decide(
      10_000.0,
      PasswordLoginFailureBudget.loginPerAccountAllowance,
      PasswordLoginFailureBudget.loginPerAccountWindow,
      PasswordLoginBudgetOverflow.SlowDown(PasswordLoginFailureBudget.perAccountSlowdown)
    )
    assertEquals(
      verdict,
      PasswordLoginBudgetDecision.Slow(PasswordLoginFailureBudget.perAccountSlowdown)
    )

  test("the app-wide login ceiling serializes attempts"):
    val verdict = PasswordLoginFailureBudget.decide(
      10_000.0,
      PasswordLoginFailureBudget.loginGlobalAllowance,
      1.hour,
      PasswordLoginBudgetOverflow.Congest(PasswordLoginFailureBudget.ceilingDelay)
    )
    assertEquals(
      verdict,
      PasswordLoginBudgetDecision.Congested(PasswordLoginFailureBudget.ceilingDelay)
    )

  test("retry-after is positive and the backoff is monotone and capped"):
    assertEquals(PasswordLoginFailureBudget.drainTime(11.0, 10, minute), 6.seconds)
    assertEquals(PasswordLoginFailureBudget.drainTime(10.0, 10, minute), 1.second)
    val ladder = (1 to 10).map(PasswordLoginFailureBudget.backoff)
    assert(ladder.zip(ladder.tail).forall((left, right) => right >= left))
    assertEquals(ladder.last, PasswordLoginFailureBudget.maxDelay)

  test("layer decisions combine by severity, then duration"):
    val refusal = PasswordLoginBudgetDecision.Refuse(30.seconds)
    val congestion = PasswordLoginBudgetDecision.Congested(2.seconds)
    val slowdown = PasswordLoginBudgetDecision.Slow(8.seconds)
    assertEquals(PasswordLoginBudgetDecision.worse(slowdown, congestion), congestion)
    assertEquals(PasswordLoginBudgetDecision.worse(congestion, refusal), refusal)
    assertEquals(
      PasswordLoginBudgetDecision.worse(PasswordLoginBudgetDecision.Proceed, slowdown),
      slowdown
    )
    assertEquals(
      PasswordLoginBudgetDecision.worse(
        PasswordLoginBudgetDecision.Slow(1.second),
        PasswordLoginBudgetDecision.Slow(4.seconds)
      ),
      PasswordLoginBudgetDecision.Slow(4.seconds)
    )

  test("a bucket that refuses immediately has no delay stage"):
    def verdict(level: Double): PasswordLoginBudgetDecision =
      PasswordLoginFailureBudget.decide(
        level,
        5,
        1.hour,
        PasswordLoginBudgetOverflow.RefuseImmediately
      )

    assertEquals(verdict(5.0), PasswordLoginBudgetDecision.Proceed)
    assert(verdict(6.0).isInstanceOf[PasswordLoginBudgetDecision.Refuse])
