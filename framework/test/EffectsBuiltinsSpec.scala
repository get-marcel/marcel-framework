package marcel.test

import marcel.effects.TestOnlyEffectCapabilities.given

import marcel.effects.{Clock, FrozenClock, Random, SecureRandomPort, SeededRandom, SystemClock}
import munit.FunSuite

import java.time.Instant

/** Smoke + determinism checks for the framework-shipped effect ports `Clock` and `Random`. The
  * Effect macro itself is covered by `EffectMacroSpec`; here we verify the Live impls produce
  * sensible values and the test fakes (`FrozenClock`, `SeededRandom`) compose with the `extends
  * Live` pattern from the `external-effect` skill.
  */
class EffectsBuiltinsSpec extends FunSuite:

  test("SystemClock.now_! returns a recent Instant"):
    val before = Instant.now().toEpochMilli
    val t = SystemClock.now_!()
    val after = Instant.now().toEpochMilli
    assert(
      t.toEpochMilli >= before && t.toEpochMilli <= after,
      s"expected now ~$before..$after, got $t"
    )

  test("FrozenClock.now_! returns the same Instant on every call"):
    val anchor = Instant.parse("2026-01-01T00:00:00Z")
    val fake: Clock = FrozenClock(anchor)
    assertEquals(fake.now_!(), anchor)
    assertEquals(fake.now_!(), anchor)
    assertEquals(fake.now_!(), anchor)

  test("FrozenClock.at(t) and the constructor are equivalent"):
    val anchor = Instant.parse("2026-05-10T18:00:00Z")
    assertEquals(FrozenClock.at(anchor).now_!(), FrozenClock(anchor).now_!())

  test("SecureRandomPort.nextLong_! eventually yields distinct values"):
    // Two consecutive calls collide with probability ~2^-64; if this ever flakes, your VM is on
    // fire. We're testing the wiring + that we get distinct longs, not the entropy quality.
    val a = SecureRandomPort.nextLong_!()
    val b = SecureRandomPort.nextLong_!()
    assertNotEquals(a, b)

  test("SecureRandomPort.nextBytes_! returns the requested length"):
    val bytes = SecureRandomPort.nextBytes_!(16)
    assertEquals(bytes.length, 16)

  test("SecureRandomPort.nextUuid_! returns a version-4 UUID"):
    val u = SecureRandomPort.nextUuid_!()
    assertEquals(u.version(), 4)

  test("SeededRandom: same seed produces identical sequences"):
    val a = SeededRandom(seed = 42L)
    val b = SeededRandom(seed = 42L)
    assertEquals(a.nextLong_!(), b.nextLong_!())
    assertEquals(a.nextLong_!(), b.nextLong_!())
    assertEquals(a.nextLong_!(), b.nextLong_!())

  test("SeededRandom.nextUuid_! stamps version 4 + variant 1 (RFC 4122 random)"):
    val u = SeededRandom(seed = 1L).nextUuid_!()
    assertEquals(u.version(), 4)
    assertEquals(u.variant(), 2) // RFC 4122 = 2 in java.util.UUID

  test("SeededRandom different seeds diverge"):
    val a = SeededRandom(seed = 1L).nextLong_!()
    val b = SeededRandom(seed = 2L).nextLong_!()
    assertNotEquals(a, b)

  test("FrozenClock <: Clock (assignable to the trait — the substitution point in AppEffects)"):
    val c: Clock = FrozenClock(Instant.EPOCH)
    assertEquals(c.now_!(), Instant.EPOCH)

  test("SeededRandom <: Random (same substitution check)"):
    val r: Random = SeededRandom(seed = 0L)
    val _ = r.nextLong_!()
    assert(true) // compile-time check is the assertion
