package marcel.runtime

import marcel.codec.*

import cats.effect.IO

import java.time.Instant

/** Wall-clock time at millisecond precision, the precision the log stores. */
private[marcel] object WallClock:
  val now: IO[Instant] = IO.realTimeInstant.map(EpochMillis.storable)

  /** [[now]] read outside `IO`. */
  def unsafeNow(): Instant = EpochMillis.storable(Instant.now())
