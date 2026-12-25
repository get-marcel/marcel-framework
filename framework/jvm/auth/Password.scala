package marcel.auth

import io.circe.Decoder
import org.mindrot.jbcrypt.BCrypt

enum NewPasswordError:
  case TooShort

final case class NewPassword private (value: String):
  override def toString: String = "NewPassword(<redacted>)"

/** A password exactly as a client posted it, before any rule is applied. */
final case class SubmittedPassword(value: String):
  override def toString: String = "SubmittedPassword(<redacted>)"

object SubmittedPassword:
  given Decoder[SubmittedPassword] = Decoder.decodeString.map(SubmittedPassword.apply)

object NewPassword:
  val MinLength: Int = 8

  def parse(submitted: SubmittedPassword): Either[NewPasswordError, NewPassword] =
    parse(submitted.value)

  def parse(plain: String): Either[NewPasswordError, NewPassword] =
    Either.cond(plain.length >= MinLength, new NewPassword(plain), NewPasswordError.TooShort)

object Password:
  private val Cost: Int = 12

  /** Hash a plaintext password. `plain` must NOT be a compile-time string constant —
    * `hash("literal")` is a compile error (see `PasswordHashMacro`): a hardcoded literal here is
    * almost always a mistake — either a stray dev credential the agent shouldn't be minting, or a
    * first-admin bootstrap the operator should be doing through the Studio banner, which grants the
    * contract's builder roles, instead. Non-constant arguments (a `val`, a request field, a
    * resolved secret) expand to the real runtime hash unchanged — this is a tripwire against the
    * naive literal, not dataflow analysis.
    */
  inline def hash(inline plain: String): String = ${ PasswordHashMacro.hashImpl('plain) }

  /** Escape hatch for the framework's own code (tests) to hash a literal without tripping the
    * macro. Unreachable from app code — `private[marcel]`.
    */
  private[marcel] def hashUnsafe(plain: String): String = BCrypt.hashpw(plain, BCrypt.gensalt(Cost))

  def hashed(password: NewPassword): PasswordHash =
    val encodedHash = BCrypt.hashpw(password.value, BCrypt.gensalt(Cost))
    PasswordHash
      .parse(encodedHash)
      .fold(failure => throw new IllegalStateException(s"bcrypt produced $failure"), identity)

  def verify(plain: String, hashed: String): Boolean =
    // jbcrypt is sloppy about input validation: empty/garbage hashes throw
    // `StringIndexOutOfBoundsException` instead of returning false, and a hash that doesn't start
    // with the right magic throws `IllegalArgumentException`. Treat all "hash isn't a real bcrypt
    // string" errors as a verification failure — the only true result is `BCrypt.checkpw == true`.
    try BCrypt.checkpw(plain, hashed)
    catch case _: RuntimeException => false
