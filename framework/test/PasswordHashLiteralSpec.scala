package marcel.test

import munit.FunSuite

import scala.compiletime.testing.typeCheckErrors

/** Compile-time enforcement of the anti-hardcode ban on `Password.hash` (`PasswordHashMacro`): a
  * compile-time string-constant argument is a hard error naming the first-admin flow / `AppSecrets`
  * as the sanctioned alternatives. Non-constant arguments (here, a `val`) are unaffected — the
  * pattern mirrors `EphemeralRefBanSpec`.
  */
class PasswordHashLiteralSpec extends FunSuite:

  test("Password.hash(\"literal\") fails to compile, naming the anti-hardcode message"):
    val errors = typeCheckErrors(
      """marcel.auth.Password.hash("hunter2hunter2")"""
    )
    assert(
      errors.exists(e =>
        e.message.contains("never hardcode a password") && e.message.contains("AppSecrets")
      ),
      s"a literal password should fail to compile naming the ban, got: ${errors.map(_.message)}"
    )

  test("control: Password.hash(nonConstantVal) type-checks clean"):
    val errors = typeCheckErrors(
      """val p: String = java.util.UUID.randomUUID().toString; marcel.auth.Password.hash(p)"""
    )
    assertEquals(errors.map(_.message), Nil)
