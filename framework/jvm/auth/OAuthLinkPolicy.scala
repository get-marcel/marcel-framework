package marcel.auth

/** The decision for whether a verified OAuth completion may create/adopt a local account, factored
  * out of `AuthRoutes.handleOAuthComplete` so the security-critical branching is unit-testable
  * without route scaffolding.
  *
  * The hazard this guards: with public registration open, anyone can register a password account
  * for an email they don't own (Marcel's `RegisterUser` doesn't verify ownership). If the real
  * owner later signs in with Google/GitHub on that email, a naive email-join would link their
  * social identity INTO the attacker's pre-existing account — an account-takeover. So an email-only
  * match may be auto-linked only when the email is trustworthy.
  */
object OAuthLinkPolicy:

  /** What the email lookup found, classified by how much the existing row proves about ownership.
    * Computed by the caller (under the writer lock) from the matched user's credential row.
    */
  enum EmailMatch:
    /** No user has this email. */
    case NoUser

    /** A user has this email and already carries a linked social identity — a provider previously
      * vouched for the address.
      */
    case HasIdentity

    /** A user has this email with NO password and NO social identity. Such a row can only be minted
      * through privileged paths (token-gated first-admin bootstrap, a migration, a future invite
      * capability) — `RegisterUser` always sets a password — so it is by construction a
      * pre-authorized email waiting for its first social login. Adoptable.
      */
    case Shell

    /** A user has this email with a password and no social identity. Ownership unproven — password
      * registration never verifies the address.
      */
    case PasswordOnly

  /** Classify an email-matched user by its credential row; a user with no row at all is a shell. */
  def emailMatchOf(credential: Option[UserCredential]): EmailMatch =
    credential match
      case Some(existing) if existing.externalIdentities.nonEmpty => EmailMatch.HasIdentity
      case Some(existing) if existing.hashedPassword.isDefined => EmailMatch.PasswordOnly
      case _ => EmailMatch.Shell

  enum Decision:
    case Proceed

    /** Refuse: an account already exists for this email but its ownership isn't proven (open
      * registration, password-only). The user must log in + link explicitly instead.
      */
    case RejectAccountExists

  /** @param matchedByIdentity
    *   a user already carries this `(provider, subjectId)` — a re-login, always allowed.
    * @param emailMatch
    *   the classified result of the email lookup (see [[EmailMatch]]).
    *
    * A new account passes here; the entry policy decides its admission.
    *
    * Auto-link onto an email-matched account is allowed when that account already carries a social
    * identity (a provider previously verified the email) OR when it is a shell (password-less,
    * identity-less — only privileged paths mint those, so the email was vouched by the operator).
    * Closed registration is deliberately NOT treated as proof for password-bearing rows: password
    * registration never verifies email ownership, and an app that is closed today may have been
    * open earlier, so a password-only row could be attacker-created. Those must be linked
    * explicitly from an authenticated session, never auto-adopted.
    */
  def decide(
      matchedByIdentity: Boolean,
      emailMatch: EmailMatch
  ): Decision =
    if matchedByIdentity then Decision.Proceed
    else
      emailMatch match
        case EmailMatch.HasIdentity => Decision.Proceed
        case EmailMatch.Shell => Decision.Proceed
        case EmailMatch.PasswordOnly => Decision.RejectAccountExists
        case EmailMatch.NoUser => Decision.Proceed
