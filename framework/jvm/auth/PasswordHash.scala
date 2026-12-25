package marcel.auth

import io.circe.{Decoder, Encoder}
import marcel.values.SensitiveValue

enum PasswordHashError:
  case NotBcrypt

final case class PasswordHash private (value: String):
  override def toString: String = "PasswordHash(<redacted>)"

object PasswordHash:
  // jBCrypt 0.4 verifies only $2a$ hashes with a cost from 04 to 30.
  private val Version = "2a"
  private val CostRange = 4 to 30
  private val CostDigits = 2
  private val SaltAndDigestLength = 53
  private val BcryptAlphabet: Set[Char] =
    (List('.', '/') ++ ('A' to 'Z') ++ ('a' to 'z') ++ ('0' to '9')).toSet

  def parse(encodedHash: String): Either[PasswordHashError, PasswordHash] =
    encodedHash.split("\\$", -1).toList match
      case List("", Version, cost, saltAndDigest)
          if isSupportedCost(cost) && isBcryptSaltAndDigest(saltAndDigest) =>
        Right(new PasswordHash(encodedHash))
      case _ => Left(PasswordHashError.NotBcrypt)

  private def isSupportedCost(cost: String): Boolean =
    cost.length == CostDigits &&
      cost.forall(character => character >= '0' && character <= '9') &&
      CostRange.contains(cost.toInt)

  private def isBcryptSaltAndDigest(saltAndDigest: String): Boolean =
    saltAndDigest.length == SaltAndDigestLength && saltAndDigest.forall(BcryptAlphabet)

  given Encoder[PasswordHash] = Encoder.encodeString.contramap(_.value)
  given Decoder[PasswordHash] = Decoder.decodeString.emap(encodedHash =>
    parse(encodedHash).left.map { case PasswordHashError.NotBcrypt => "not a bcrypt hash" }
  )

  given SensitiveValue[PasswordHash] with {}
