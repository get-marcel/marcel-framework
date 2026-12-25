package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.auth.{
  EmailOwnershipProofs,
  InvitationProofKey,
  PasswordResetProofKey,
  PasswordResetCredentialState,
  EmailProofToken,
  PasswordHash,
  PasswordResetToken,
  ResetLinkError
}
import marcel.appaccess.LinkCounter
import marcel.core.RefTo
import marcel.entity.User
import marcel.values.Email
import munit.FunSuite

import java.time.Instant

class PasswordResetTokenSpec extends FunSuite:

  private val authSecret: Array[Byte] = Array.tabulate[Byte](64)(index => (index * 7 + 1).toByte)
  private def keyOf(secret: Array[Byte]): PasswordResetProofKey =
    PasswordResetProofKey.derive(secret).getOrElse(fail("key"))
  private val key = keyOf(authSecret)
  private val otherKey = keyOf(Array.tabulate[Byte](64)(index => (index * 3 + 5).toByte))
  private val userId = RefTo[User]("0198f3a4-7b2c-7d11-9a55-3c1f0e2b8d44")
  private val email = Email.unsafe("original@example.com")
  private val issuedAt = Instant.parse("2026-10-12T10:00:00.250Z")
  private val expiresAt = Instant.parse("2026-10-12T11:00:00Z")

  private def passwordHash(saltCharacter: Char): PasswordHash =
    PasswordHash
      .parse("$2a$12$" + saltCharacter.toString * 53)
      .fold(error => fail(error.toString), identity)

  private val issuedPasswordHash = passwordHash('a')
  private val changedPasswordHash = passwordHash('b')
  private val issuedCredential = PasswordResetCredentialState.WithPassword(issuedPasswordHash)
  private val changedCredential = PasswordResetCredentialState.WithPassword(changedPasswordHash)
  private val token = PasswordResetToken.sign(userId, email, expiresAt, issuedCredential, key)

  private def resolvedAt(
      linkToken: EmailProofToken,
      now: Instant,
      currentCredentials: Map[RefTo[User], PasswordResetCredentialState] = Map(
        userId -> issuedCredential
      )
  ): Either[ResetLinkError, RefTo[User]] =
    PasswordResetToken.resolve(
      linkToken,
      now,
      id => currentCredentials.get(id).map(email -> _),
      key
    )

  test("a fresh link resolves to the user it was issued for"):
    assertEquals(resolvedAt(token, issuedAt), Right(userId))

  test("a key derived again from the same secret resolves the link"):
    val resolved = PasswordResetToken.resolve(
      token,
      issuedAt,
      Map(userId -> (email -> issuedCredential)).get,
      keyOf(authSecret)
    )
    assertEquals(resolved, Right(userId))

  test("a credential-only token issued by framework 46.14.0 cannot prove the current address"):
    val preUpgradeToken = EmailProofToken(
      "AAAAAGrMvbD1eDnBozPROW7Ga_vRqPkBaCKxmvw_IExdni5m-rQKsDAxOThmM2E0LTdiMmMtN2QxMS05YTU1LTNjMWYwZTJiOGQ0NA.k0Y4zLIFV3h7qpM9gfhU7A6QJPlFB-4S0ECIYQjet-E"
    )
    assertEquals(resolvedAt(preUpgradeToken, issuedAt), Left(ResetLinkError.Used))

  test("a token signed by another key is invalid, not expired, even past its expiry"):
    val foreign = PasswordResetToken.sign(userId, email, expiresAt, issuedCredential, otherKey)
    assertEquals(resolvedAt(foreign, issuedAt), Left(ResetLinkError.Invalid))
    assertEquals(resolvedAt(foreign, expiresAt.plusSeconds(1)), Left(ResetLinkError.Invalid))

  test("an invitation token is never accepted as a reset link"):
    val invitationKey =
      InvitationProofKey.derive(authSecret).getOrElse(fail("key"))
    val invitation = EmailOwnershipProofs.issue(
      RefTo(userId.value),
      LinkCounter.first,
      issuedAt,
      invitationKey
    )
    assertEquals(resolvedAt(invitation, issuedAt), Left(ResetLinkError.Invalid))
    assert(PasswordResetToken.authenticate(invitation, key).isLeft)

  test("garbage is invalid"):
    assertEquals(resolvedAt(EmailProofToken("garbage"), issuedAt), Left(ResetLinkError.Invalid))

  test("expiry keeps whole-second precision: valid before it, expired at and after it"):
    assertEquals(resolvedAt(token, expiresAt.minusNanos(1)), Right(userId))
    assertEquals(resolvedAt(token, expiresAt), Left(ResetLinkError.Expired))
    assertEquals(resolvedAt(token, expiresAt.plusSeconds(1)), Left(ResetLinkError.Expired))

  test("a fractional expiry is truncated to the second when signed"):
    val fractional =
      PasswordResetToken.sign(userId, email, expiresAt.plusMillis(900), issuedCredential, key)
    assertEquals(resolvedAt(fractional, expiresAt.minusNanos(1)), Right(userId))
    assertEquals(resolvedAt(fractional, expiresAt), Left(ResetLinkError.Expired))

  test("a link is used once the user's password changed"):
    assertEquals(
      resolvedAt(token, issuedAt, Map(userId -> changedCredential)),
      Left(ResetLinkError.Used)
    )

  test("a link is used once the User contact address changes"):
    assertEquals(
      PasswordResetToken.resolve(
        token,
        issuedAt,
        Map(userId -> (Email.unsafe("changed@example.com") -> issuedCredential)).get,
        key
      ),
      Left(ResetLinkError.Used)
    )

  test("a link for a user with no current password is invalid, even once expired"):
    assertEquals(resolvedAt(token, issuedAt, Map.empty), Left(ResetLinkError.Invalid))
    assertEquals(resolvedAt(token, expiresAt, Map.empty), Left(ResetLinkError.Invalid))

  test("an expired link reports expired even after the password changed"):
    assertEquals(
      resolvedAt(token, expiresAt, Map(userId -> changedCredential)),
      Left(ResetLinkError.Expired)
    )

  test("user ids with any characters round trip"):
    val unusualUserId = RefTo[User]("user.with|odd chars/é")
    val unusualToken =
      PasswordResetToken.sign(unusualUserId, email, expiresAt, issuedCredential, key)
    assertEquals(
      resolvedAt(unusualToken, issuedAt, Map(unusualUserId -> issuedCredential)),
      Right(unusualUserId)
    )

  test("authenticate reads the link of an authentic token and nothing else"):
    val link = PasswordResetToken.authenticate(token, key).getOrElse(fail("link"))
    assertEquals(link.userId, userId)
    assert(!link.isExpiredAt(expiresAt.minusSeconds(1)))
    assert(link.isExpiredAt(expiresAt))
    assert(link.wasIssuedFor(email, issuedCredential))
    assert(!link.wasIssuedFor(email, changedCredential))
    assert(PasswordResetToken.authenticate(EmailProofToken("garbage"), key).isLeft)
    assert(PasswordResetToken.authenticate(token, otherKey).isLeft)

  test("a passwordless link is used after the first password is created"):
    val withoutPassword = PasswordResetCredentialState.WithoutPassword
    val firstPasswordToken = PasswordResetToken.sign(userId, email, expiresAt, withoutPassword, key)
    assertEquals(
      PasswordResetToken
        .resolve(firstPasswordToken, issuedAt, Map(userId -> (email -> withoutPassword)).get, key),
      Right(userId)
    )
    assertEquals(
      PasswordResetToken
        .resolve(firstPasswordToken, issuedAt, Map(userId -> (email -> issuedCredential)).get, key),
      Left(ResetLinkError.Used)
    )
    assertEquals(
      PasswordResetToken.resolve(
        firstPasswordToken,
        expiresAt,
        Map(userId -> (email -> withoutPassword)).get,
        key
      ),
      Left(ResetLinkError.Expired)
    )

  test("error wire names are the exposed reset link codes"):
    assertEquals(
      ResetLinkError.values.toList.map(ResetLinkError.wireName),
      List("RESET_LINK_INVALID", "RESET_LINK_EXPIRED", "RESET_LINK_USED")
    )

  test("the error codec round trips every wire name and rejects unknown codes"):
    ResetLinkError.values.foreach { error =>
      assertEquals(error.asJson, Json.fromString(ResetLinkError.wireName(error)))
      assertEquals(error.asJson.as[ResetLinkError], Right(error))
    }
    assert(Json.fromString("RESET_LINK_UNKNOWN").as[ResetLinkError].isLeft)
