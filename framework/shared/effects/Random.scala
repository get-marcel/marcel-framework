package marcel.effects

import java.util.UUID

/** Framework-shipped effect port for randomness. The trait is a pure contract over JS-safe return
  * types, so it lives in `shared/`. The Live impl (`SecureRandomPort`) and the deterministic test
  * fake (`SeededRandom`) are JVM-only and live in `framework/jvm/effects/random.scala`.
  *
  * Apps that mint tokens, OTP codes, idempotency keys, or any non-replayable value derived from
  * random bits add `random: Random = SecureRandomPort` to their `AppEffects` registry and call
  * `ports.random.nextBytes_!(...)` / `.nextLong_!()` / `.nextUuid_!()` from handlers.
  *
  * `Migration.run` also receives a `Random`: a migration MAY draw random bits (it runs once at
  * boot, outside replay, and the value it produces is frozen into the emitted events). See the
  * `data-migration` and `clock-and-random` skills.
  */
trait Random:
  def nextLong_!()(using ReadEffect): Long
  def nextBytes_!(n: Int)(using ReadEffect): Array[Byte]
  def nextUuid_!()(using ReadEffect): UUID
