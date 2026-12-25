package marcel.test

import java.time.Instant
import java.util.random.RandomGenerator

import marcel.effects.RetryPolicy

final class FixedDraw(pick: (Long, Long) => Long) extends RandomGenerator:
  def nextLong(): Long = throw IllegalStateException("only bounded draws are expected")
  override def nextLong(origin: Long, bound: Long): Long = pick(origin, bound)

  def waitMillisAfterEachAttempt(policy: RetryPolicy, attempts: Int): List[Option[Long]] =
    (1 to attempts).toList.map(attempt =>
      policy.nextRetryAt(attempt, Instant.EPOCH, this).map(_.toEpochMilli)
    )

object FixedDraw:
  val lowest: FixedDraw = FixedDraw((origin, _) => origin)
  val highest: FixedDraw = FixedDraw((_, bound) => bound - 1L)
