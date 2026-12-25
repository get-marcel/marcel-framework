package marcel.test

import java.time.Instant

import marcel.auth.{ExternalIdentity, UserCredential}
import marcel.core.RefTo
import marcel.entity.User
import marcel.auth.OAuthLinkPolicy
import marcel.auth.OAuthLinkPolicy.{Decision, EmailMatch}
import munit.FunSuite

/** The account-creation/adoption decision for a verified OAuth completion — the security-critical
  * branch that stops social-login account takeover. See OAuthLinkPolicy.
  */
class OAuthLinkPolicySpec extends FunSuite:

  test("a re-login (matched by stable identity) always proceeds"):
    // Even with an untrusted email match, the identity match wins.
    assertEquals(
      OAuthLinkPolicy.decide(matchedByIdentity = true, EmailMatch.PasswordOnly),
      Decision.Proceed
    )

  test("password-only email match → reject (takeover guard)"):
    // The core hazard: an attacker pre-registered a password account for the victim's email.
    assertEquals(
      OAuthLinkPolicy.decide(matchedByIdentity = false, EmailMatch.PasswordOnly),
      Decision.RejectAccountExists
    )

  test("email match that already has a social identity → proceed (vouched)"):
    assertEquals(
      OAuthLinkPolicy.decide(matchedByIdentity = false, EmailMatch.HasIdentity),
      Decision.Proceed
    )

  test("shell email match (no password, no identity) → proceed (adoption)"):
    // A shell row can only be minted by privileged paths (token-gated bootstrap, migrations) —
    // RegisterUser always sets a password — so it is a pre-authorized email by construction.
    assertEquals(
      OAuthLinkPolicy.decide(matchedByIdentity = false, EmailMatch.Shell),
      Decision.Proceed
    )

  test("no match → proceed: the entry policy admits or refuses the new account"):
    assertEquals(
      OAuthLinkPolicy.decide(matchedByIdentity = false, EmailMatch.NoUser),
      Decision.Proceed
    )

  // emailMatchOf — classifying the email-matched user's credential row

  private def credential(
      hashedPassword: Option[String],
      externalIdentities: List[ExternalIdentity]
  ): UserCredential =
    UserCredential(
      id = RefTo[UserCredential]("c-1"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      userId = RefTo[User]("u-1"),
      hashedPassword = hashedPassword,
      externalIdentities = externalIdentities
    )

  test("emailMatchOf: a linked identity classifies as HasIdentity, password or not"):
    val google = ExternalIdentity("google", "sub-1")
    assertEquals(
      OAuthLinkPolicy.emailMatchOf(Some(credential(None, List(google)))),
      EmailMatch.HasIdentity
    )
    assertEquals(
      OAuthLinkPolicy.emailMatchOf(Some(credential(Some("hash"), List(google)))),
      EmailMatch.HasIdentity
    )

  test("emailMatchOf: a password with no identity classifies as PasswordOnly"):
    assertEquals(
      OAuthLinkPolicy.emailMatchOf(Some(credential(Some("hash"), Nil))),
      EmailMatch.PasswordOnly
    )

  test("emailMatchOf: no password and no identity classifies as Shell"):
    assertEquals(OAuthLinkPolicy.emailMatchOf(Some(credential(None, Nil))), EmailMatch.Shell)

  test("emailMatchOf: a user with no credential row at all is a Shell"):
    assertEquals(OAuthLinkPolicy.emailMatchOf(None), EmailMatch.Shell)
