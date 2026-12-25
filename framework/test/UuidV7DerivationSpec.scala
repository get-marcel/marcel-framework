package marcel.test

import java.time.Instant

import marcel.codec.UuidV7Derivation
import munit.FunSuite

import java.util.UUID

/** Pure unit tests for `UuidV7Derivation.deriveStableUuidV7`. End-to-end coverage of the
  * Migration-facing `stableRef` API lives in `MigrationStableRefSpec`.
  */
class UuidV7DerivationSpec extends FunSuite:

  private val refTimestamp = 1_715_385_600_000L // 2024-05-11T00:00:00Z

  test("same (ts, seed) → same UUID"):
    val a = UuidV7Derivation.deriveStableUuidV7(
      Instant.ofEpochMilli(refTimestamp),
      "2026-05-11_split:thread"
    )
    val b = UuidV7Derivation.deriveStableUuidV7(
      Instant.ofEpochMilli(refTimestamp),
      "2026-05-11_split:thread"
    )
    assertEquals(a, b)

  test("different seed → different UUID"):
    val a = UuidV7Derivation.deriveStableUuidV7(
      Instant.ofEpochMilli(refTimestamp),
      "2026-05-11_split:thread-a"
    )
    val b = UuidV7Derivation.deriveStableUuidV7(
      Instant.ofEpochMilli(refTimestamp),
      "2026-05-11_split:thread-b"
    )
    assertNotEquals(a, b)

  test("different timestamp → different UUID"):
    val a = UuidV7Derivation.deriveStableUuidV7(Instant.ofEpochMilli(refTimestamp), "seed")
    val b =
      UuidV7Derivation.deriveStableUuidV7(Instant.ofEpochMilli(refTimestamp + 86_400_000L), "seed")
    assertNotEquals(a, b)

  test("derived ref parses as a valid UUID"):
    val s = UuidV7Derivation.deriveStableUuidV7(Instant.ofEpochMilli(refTimestamp), "seed")
    val u = UUID.fromString(s) // throws on malformed
    assertEquals(u.version(), 7, "version nibble must be 7")
    assertEquals(u.variant(), 2, "variant must be IETF (0b10)")

  test("48-bit timestamp prefix matches the input ms"):
    val s = UuidV7Derivation.deriveStableUuidV7(Instant.ofEpochMilli(refTimestamp), "anything")
    val u = UUID.fromString(s)
    val tsHi = (u.getMostSignificantBits >>> 16) & 0xffffffffffffL
    assertEquals(tsHi, refTimestamp)

  test("lex sort follows the timestamp prefix (earlier ts → smaller string)"):
    val earlier = UuidV7Derivation.deriveStableUuidV7(Instant.ofEpochMilli(refTimestamp), "z-seed")
    val later =
      UuidV7Derivation.deriveStableUuidV7(Instant.ofEpochMilli(refTimestamp + 1L), "a-seed")
    assert(earlier < later, s"$earlier should sort before $later")

  test("timestamp 0 is accepted"):
    val s = UuidV7Derivation.deriveStableUuidV7(Instant.EPOCH, "seed")
    val u = UUID.fromString(s)
    assertEquals(u.version(), 7)

  test("negative timestamp rejected"):
    intercept[IllegalArgumentException](
      UuidV7Derivation.deriveStableUuidV7(Instant.ofEpochMilli(-1L), "seed")
    )
