package marcel.test

import java.time.Instant

import marcel.effects.RetryPolicy
import munit.FunSuite

class RetryPolicySpec extends FunSuite:

  private val second = 1_000L
  private val minute = 60_000L

  test("the default waits at most 30 s, 1, 2, 4, 8, 16 and 30 min, and attempt 8 is the last"):
    assertEquals(
      FixedDraw.highest.waitMillisAfterEachAttempt(RetryPolicy.default, attempts = 8),
      List(
        Some(30 * second),
        Some(1 * minute),
        Some(2 * minute),
        Some(4 * minute),
        Some(8 * minute),
        Some(16 * minute),
        Some(30 * minute),
        None
      )
    )

  test("the default waits at least half of each delay"):
    assertEquals(
      FixedDraw.lowest.waitMillisAfterEachAttempt(RetryPolicy.default, attempts = 8),
      List(
        Some(15 * second),
        Some(30 * second),
        Some(1 * minute),
        Some(2 * minute),
        Some(4 * minute),
        Some(8 * minute),
        Some(15 * minute),
        None
      )
    )

  test("jitter draws from half the delay, rounded down, to the whole delay"):
    val policy =
      RetryPolicy(maxAttempts = 10, baseDelayMs = 1_001L, maxDelayMs = 60_000L, jitter = true)
    assertEquals(
      policy.nextRetryAt(1, Instant.EPOCH, FixedDraw.lowest).map(_.toEpochMilli),
      Some(500L)
    )
    assertEquals(
      policy.nextRetryAt(1, Instant.EPOCH, FixedDraw.highest).map(_.toEpochMilli),
      Some(1_001L)
    )

  test("exponential with only maxAttempts follows the default curve"):
    val policy = RetryPolicy.exponential(maxAttempts = 3)
    assertEquals(
      FixedDraw.highest.waitMillisAfterEachAttempt(policy, attempts = 3),
      List(Some(30 * second), Some(1 * minute), None)
    )
    assertEquals(
      FixedDraw.lowest.waitMillisAfterEachAttempt(policy, attempts = 3),
      List(Some(15 * second), Some(30 * second), None)
    )

  test("exponential with explicit delays uses exactly that base and cap"):
    val policy =
      RetryPolicy.exponential(maxAttempts = 5, baseDelayMs = 30_000L, maxDelayMs = 60_000L)
    assertEquals(
      FixedDraw.highest.waitMillisAfterEachAttempt(policy, attempts = 5),
      List(Some(30 * second), Some(1 * minute), Some(1 * minute), Some(1 * minute), None)
    )
    assertEquals(
      FixedDraw.lowest.waitMillisAfterEachAttempt(policy, attempts = 5),
      List(Some(15 * second), Some(30 * second), Some(30 * second), Some(30 * second), None)
    )

  test("exponential with a cap below its base throws"):
    val _ = interceptMessage[IllegalArgumentException](
      "requirement failed: maxDelayMs (5000) must be >= baseDelayMs (30000)"
    ):
      RetryPolicy.exponential(maxAttempts = 3, baseDelayMs = 30_000L, maxDelayMs = 5_000L)

  test("without jitter the delay doubles exactly and never draws"):
    val neverDraws = FixedDraw((_, _) => fail("a policy without jitter drew a random wait"))
    val policy =
      RetryPolicy(maxAttempts = 5, baseDelayMs = 100L, maxDelayMs = 10_000L, jitter = false)
    assertEquals(
      neverDraws.waitMillisAfterEachAttempt(policy, attempts = 5),
      List(Some(100L), Some(200L), Some(400L), Some(800L), None)
    )

  test("the delay stops growing at maxDelayMs"):
    val policy =
      RetryPolicy(maxAttempts = 10, baseDelayMs = 1_000L, maxDelayMs = 5_000L, jitter = false)
    assertEquals(policy.nextRetryAt(4, Instant.EPOCH).map(_.toEpochMilli), Some(5_000L))
    assertEquals(policy.nextRetryAt(9, Instant.EPOCH).map(_.toEpochMilli), Some(5_000L))

  test("the wait counts from the instant the attempt failed"):
    val policy = RetryPolicy.fixed(maxAttempts = 2, delayMs = 250L)
    assertEquals(
      policy.nextRetryAt(1, Instant.ofEpochMilli(1_000L)),
      Some(Instant.ofEpochMilli(1_250L))
    )

  test("no retry follows attempt maxAttempts or a later one"):
    val policy =
      RetryPolicy(maxAttempts = 3, baseDelayMs = 100L, maxDelayMs = 1_000L, jitter = true)
    assertEquals(policy.nextRetryAt(3, Instant.EPOCH, FixedDraw.highest), None)
    assertEquals(policy.nextRetryAt(4, Instant.EPOCH, FixedDraw.highest), None)

  test("none never retries"):
    assertEquals(RetryPolicy.none.nextRetryAt(1, Instant.EPOCH), None)

  test("fixed waits the same delay after every attempt"):
    assertEquals(
      FixedDraw.lowest.waitMillisAfterEachAttempt(
        RetryPolicy.fixed(maxAttempts = 4, delayMs = 250L),
        attempts = 4
      ),
      List(Some(250L), Some(250L), Some(250L), None)
    )

  test("the constructor rejects nonsense values"):
    val _ = interceptMessage[IllegalArgumentException](
      "requirement failed: maxAttempts must be >= 1, got 0"
    ):
      RetryPolicy(0, 100L, 1000L, jitter = false)
    val _ = interceptMessage[IllegalArgumentException](
      "requirement failed: baseDelayMs must be >= 0, got -1"
    ):
      RetryPolicy(3, -1L, 1000L, jitter = false)
    val _ = interceptMessage[IllegalArgumentException](
      "requirement failed: maxDelayMs (50) must be >= baseDelayMs (100)"
    ):
      RetryPolicy(3, 100L, 50L, jitter = false)
