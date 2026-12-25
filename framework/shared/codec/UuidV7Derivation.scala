package marcel.codec

import java.time.Instant

/** Deterministic UUIDv7 derivation from `(timestamp, seed string)`. Used by `Migration.stableRef`
  * to produce stable refs that bridge `schemaEvolutions` and `run` without needing tempid
  * substitution machinery — same `(date, name, slot)` always yields the same UUID across boots.
  *
  * Layout (RFC 9562 UUIDv7):
  *   - 48 bits: unix-millisecond timestamp
  *   - 4 bits: version field (always 7)
  *   - 12 bits: high 12 bits of `fnv1a64(seed)`
  *   - 2 bits: variant field (always 0b10)
  *   - 62 bits: low 62 bits of `fnv1a64(seed)`
  *
  * Hash is FNV-1a 64-bit — non-cryptographic but deterministic, cross-compiles JVM + Scala.js
  * without bringing `MessageDigest` into shared/. Collision space ~2^-64 between any two seeds is
  * astronomical for the expected scale (<10k stableRef invocations per app over its lifetime).
  */
object UuidV7Derivation:

  /** Produce a UUIDv7-formatted string deterministic in `(timestamp, seed)`. Lex-sortable against
    * runtime-minted UUIDv7s because the high 48 bits carry the timestamp.
    */
  def deriveStableUuidV7(timestamp: Instant, seed: String): String =
    val timestampMs = timestamp.toEpochMilli
    require(timestampMs >= 0L, s"timestamp must not precede the epoch, got $timestamp")
    val h = fnv1a64(seed)
    val tsLo = timestampMs & 0xffffffffffffL // 48 bits
    val randA = (h >>> 52) & 0xfffL // 12 bits from top of hash
    val randB = h & 0x3fffffffffffffffL // 62 bits from bottom of hash

    val msb = (tsLo << 16) | (0x7L << 12) | randA // 48b ts | 4b ver=7 | 12b randA
    val lsb = (0x2L << 62) | randB // 2b variant=10 | 62b randB

    new java.util.UUID(msb, lsb).toString

  private final val FNVPrime: Long = 1099511628211L
  private final val FNVOffset: Long = -3750763034362895579L // FNV-1a 64-bit offset basis

  /** FNV-1a 64-bit hash over a string's chars. Public for tests; not part of the stable API. */
  private[marcel] def fnv1a64(s: String): Long =
    var h = FNVOffset
    var i = 0
    while i < s.length do
      h = (h ^ s.charAt(i).toLong) * FNVPrime
      i += 1
    h
