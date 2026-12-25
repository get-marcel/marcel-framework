package marcel.auth

import marcel.contracts.WireNames
import marcel.core.RefTo
import marcel.entity.User
import marcel.values.Email

import java.time.Instant

enum ResetLinkError:
  case Invalid, Expired, Used

object ResetLinkError extends WireNames[ResetLinkError]:
  protected def wireValues: List[ResetLinkError] = values.toList
  def wireName(error: ResetLinkError): String = error match
    case Invalid => "RESET_LINK_INVALID"
    case Expired => "RESET_LINK_EXPIRED"
    case Used => "RESET_LINK_USED"

enum PasswordResetCredentialState:
  case WithoutPassword
  case WithPassword(passwordHash: PasswordHash)

object PasswordResetToken:

  final case class AuthenticLink private[PasswordResetToken] (
      userId: RefTo[User],
      private val claim: EmailProofClaim
  ):
    def wasIssuedFor(email: Email, credentialState: PasswordResetCredentialState): Boolean =
      claim.wasIssuedFor(markerOf(email, credentialState))
    def isExpiredAt(now: Instant): Boolean = claim.isExpiredAt(now)

  def sign(
      userId: RefTo[User],
      email: Email,
      expiresAt: Instant,
      credentialState: PasswordResetCredentialState,
      key: PasswordResetProofKey
  ): EmailProofToken =
    EmailProof.sign(key, userId.value, markerOf(email, credentialState), expiresAt)

  def authenticate(
      token: EmailProofToken,
      key: PasswordResetProofKey
  ): Either[ResetLinkError, AuthenticLink] =
    EmailProof
      .authenticate(token, key)
      .map(claim => AuthenticLink(RefTo[User](claim.subject), claim))
      .toRight(ResetLinkError.Invalid)

  def resolve(
      token: EmailProofToken,
      now: Instant,
      currentAccountOf: RefTo[User] => Option[(Email, PasswordResetCredentialState)],
      key: PasswordResetProofKey
  ): Either[ResetLinkError, RefTo[User]] =
    for
      link <- authenticate(token, key)
      account <- currentAccountOf(link.userId).toRight(ResetLinkError.Invalid)
      (email, credentialState) = account
      _ <- Either.cond(!link.isExpiredAt(now), (), ResetLinkError.Expired)
      _ <- Either.cond(link.wasIssuedFor(email, credentialState), (), ResetLinkError.Used)
    yield link.userId

  private def markerOf(
      email: Email,
      credentialState: PasswordResetCredentialState
  ): EmailProofMarker =
    val credentialMarker = credentialState match
      case PasswordResetCredentialState.WithoutPassword => "without-password"
      case PasswordResetCredentialState.WithPassword(passwordHash) => passwordHash.value
    EmailProofMarker.of(
      s"marcel.password-reset.contact.v2:${email.value.length}:${email.value}:$credentialMarker"
    )
