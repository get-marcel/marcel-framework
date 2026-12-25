package marcel.effects

import marcel.core.Effect

import java.security.SecureRandom
import java.util.UUID

/** The live [[Random]]: apps wire the `SecureRandomPort` object into their `AppEffects`. Tests use
  * `SeededRandom(seed)`, whose fixed seed yields the same bytes and UUIDs on every run.
  */
class SecureRandomPort extends Random derives Effect:
  // The field is a `val`, not a `var` — internal state of the SecureRandom advances on every call,
  // but the framework's `Effect` rule 5 only rejects `var` declarations on the effect itself.
  private val rng: SecureRandom = new SecureRandom()

  def nextLong_!()(using ReadEffect): Long = rng.nextLong()

  def nextBytes_!(n: Int)(using ReadEffect): Array[Byte] =
    val buf = new Array[Byte](n)
    rng.nextBytes(buf)
    buf

  def nextUuid_!()(using ReadEffect): UUID = UUID.randomUUID()

object SecureRandomPort extends SecureRandomPort

/** Seeded fake for deterministic tests. Same seed = same sequence. Extends `SecureRandomPort` for
  * the canonical fake pattern (inherit pure helpers, override IO methods). Internally uses
  * `java.util.Random` (NOT `SecureRandom`) because only `java.util.Random` takes a seed.
  *
  * UUIDs are derived from two seeded `nextLong`s and stamped as variant-1 (RFC 4122 random) so
  * `UUID.version` returns 4 and consumers that validate variant don't reject.
  *
  * Usage:
  * {{{
  *   val testEffects = AppMain.effects.copy(random = SeededRandom(seed = 42L))
  * }}}
  */
final class SeededRandom(seed: Long) extends SecureRandomPort:
  private val rng: java.util.Random = new java.util.Random(seed)

  override def nextLong_!()(using ReadEffect): Long = rng.nextLong()

  override def nextBytes_!(n: Int)(using ReadEffect): Array[Byte] =
    val buf = new Array[Byte](n)
    rng.nextBytes(buf)
    buf

  override def nextUuid_!()(using ReadEffect): UUID =
    val hi = (rng.nextLong() & 0xffffffffffff0fffL) | 0x0000000000004000L
    val lo = (rng.nextLong() & 0x3fffffffffffffffL) | 0x8000000000000000L
    new UUID(hi, lo)

object SeededRandom:
  def seeded(seed: Long): SeededRandom = new SeededRandom(seed)
