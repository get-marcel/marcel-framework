package marcel.test

import marcel.auth.{NewPassword, NewPasswordError, Password, SubmittedPassword}
import munit.FunSuite

/** Trivial coverage for the BCrypt wrapper. Mostly defensive: if we eventually swap to argon2id,
  * these tests anchor the contract — `verify(plain, hash(plain))` is true;
  * `verify(wrong, hash(plain))` is false; malformed hashes don't throw.
  *
  * Uses `hashUnsafe` (the `private[marcel]` escape hatch) throughout because `hash` is a macro that
  * rejects compile-time string-constant arguments — see `PasswordHashLiteralSpec` for coverage of
  * that ban.
  */
class PasswordSpec extends FunSuite:

  test("hash + verify roundtrip"):
    val h = Password.hashUnsafe("hunter2hunter2")
    assert(
      Password.verify("hunter2hunter2", h),
      s"verify must accept the original plaintext, hash=$h"
    )

  test("verify rejects the wrong plaintext"):
    val h = Password.hashUnsafe("right-pw-1234")
    assert(!Password.verify("wrong-pw-1234", h), "verify must reject a different plaintext")

  test("hash is salted: two calls with the same plaintext produce different hashes"):
    val a = Password.hashUnsafe("same")
    val b = Password.hashUnsafe("same")
    assert(a != b, s"two hashes of the same plaintext must differ (salt), got a=$a b=$b")
    assert(Password.verify("same", a) && Password.verify("same", b))

  test("a submitted password is redacted and parses by the minimum length"):
    val submitted = SubmittedPassword("long-enough-pw")
    assertEquals(submitted.toString, "SubmittedPassword(<redacted>)")
    assertEquals(NewPassword.parse(submitted).map(_.value), Right("long-enough-pw"))
    assertEquals(NewPassword.parse(SubmittedPassword("short")), Left(NewPasswordError.TooShort))

  test("verify on a malformed hash returns false (does not throw)"):
    assert(!Password.verify("anything", "not-a-bcrypt-hash"))
    assert(!Password.verify("anything", ""))
