package marcel.auth

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.values.*
import marcel.appaccess.{
  AccessChange,
  AccessRefusal,
  Admission,
  AdmissionRoles,
  AppAccessSettings,
  AppPeople,
  BuilderBootstrap,
  EntryRequest,
  NewBuilderBootstrap,
  PeopleCommands,
  PersonAccess
}
import marcel.effects.Clock
import marcel.i18n.{FrameworkCopy, Message}

import java.time.Instant

/** Test and scenario accounts: Active, no roles, outside the entry policy. */
case class RegisterUserCommand(email: Email, hashedPassword: String) derives MarcelCodec

object RegisterUserCommand extends CommandSpec[Any, Any, RegisterUserCommand, Unit]:
  override val name = CommandName("RegisterUser")
  def access: AccessRule[Any, Any, RegisterUserCommand, Unit] =
    AccessRule.public[Any, RegisterUserCommand]
  def validate(args: RegisterUserCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: RegisterUserCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object RegisterUserHandler
    extends CommandHandler[Any, Any, Any, RegisterUserCommand, Unit](RegisterUserCommand),
      SystemHandlerMarker:
  def handle(args: RegisterUserCommand, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    if Users.findByEmail(args.email).isDefined then Left(NewAccounts.emailTaken)
    else
      val admission = Admission.admitByFramework(AppPeople.access(args.email), AdmissionRoles.none)
      Right(NewAccounts.drafts(admission, Some(args.hashedPassword)))

/** Public password sign-up, admitted as the entry policy decides. */
case class SignUpCommand(email: Email, hashedPassword: String) derives MarcelCodec

object SignUpCommand extends CommandSpec[Any, Any, SignUpCommand, Unit]:
  override val name = CommandName("MarcelSignUp")
  def access: AccessRule[Any, Any, SignUpCommand, Unit] = AccessRule.public[Any, SignUpCommand]
  def validate(args: SignUpCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: SignUpCommand, db: TypedDb[Any]): List[EventDraft] = Nil

final class SignUpHandler(settings: AppAccessSettings) extends ClockedSystemHandler(SignUpCommand):
  protected def decide(args: SignUpCommand, proof: Unit, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    if Users.findByEmail(args.email).isDefined then Left(NewAccounts.emailTaken)
    else
      SignUpAdmission
        .admitted(AppPeople.access(args.email), EntryRequest.UnprovenSignUp, settings, now)
        .map(NewAccounts.drafts(_, Some(args.hashedPassword)))

object SignUpAdmission:
  val registrationClosed: OperationError =
    OperationError.Permission("REGISTRATION_CLOSED", Message(FrameworkCopy.registrationClosed))

  /** Sign-up and provider sign-in report an entry refusal through this one error. */
  def admitted(
      person: PersonAccess,
      request: EntryRequest,
      settings: AppAccessSettings,
      at: Instant
  ): Either[OperationError, AccessChange] =
    Admission
      .enter(person, request, settings.policy.entry, settings.registry, at)
      .left
      .map {
        case AccessRefusal.EntryClosed => registrationClosed
        case refusal if request == EntryRequest.UnprovenSignUp => refusal.toAnonymousError
        case refusal => refusal.toApplicantError
      }

object NewAccounts:
  val emailTaken: OperationError =
    OperationError.Conflict(
      Some("email"),
      "UNIQUENESS_VIOLATION",
      FrameworkCopy.emailAlreadyRegistered
    )

  def drafts(
      admission: AccessChange,
      hashedPassword: Option[String],
      identities: List[ExternalIdentity] = Nil,
      reservedScopes: Set[PermissionScope] = Set.empty
  ): List[EventDraft] = draftSet(admission, hashedPassword, identities, reservedScopes).drafts

  private[auth] def draftSet(
      admission: AccessChange,
      hashedPassword: Option[String],
      identities: List[ExternalIdentity] = Nil,
      reservedScopes: Set[PermissionScope] = Set.empty
  ): NewAccountDrafts =
    val (userId, admissionDrafts) = AppPeople.draftsWithNewUser(admission, reservedScopes)
    val credential = UserCredential.create(
      NewUserCredential(userId, hashedPassword, externalIdentities = identities)
    )
    NewAccountDrafts(userId, admissionDrafts :+ credential.draft)

private[auth] final case class NewAccountDrafts(userId: RefTo[User], drafts: List[EventDraft])

/** Built-in command to change the actor's own password. The route handler hashes the new password
  * before invoking — the args carry the bcrypt hash. The current-password check happens in the
  * route (which has access to the plaintext); this handler trusts that and just rotates the
  * credential row's hash.
  */
case class ChangePasswordCommand(newHashedPassword: String) derives MarcelCodec

object ChangePasswordCommand extends CommandSpec[Any, Any, ChangePasswordCommand, User]:
  override val name = CommandName("ChangePassword")
  def access: AccessRule[Any, Any, ChangePasswordCommand, User] =
    AccessRule.authenticated[Any, ChangePasswordCommand]
  def validate(args: ChangePasswordCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: ChangePasswordCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object ChangePasswordHandler
    extends CommandHandler[Any, Any, Any, ChangePasswordCommand, User](ChangePasswordCommand),
      SystemHandlerMarker:
  def handle(args: ChangePasswordCommand, actor: User, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(
      List(
        UserCredentials.upsertDraft(actor.id)(
          _.copy(hashedPassword = Some(args.newHashedPassword))
        )
      )
    )

/** Built-in command that bootstraps the app's first privileged user. Drives the Studio "create your
  * first admin" flow in claim mode.
  *
  * Two gates, both server-side: the route (`AuthRoutes`) checks the bootstrap token before invoking
  * (the token never reaches the browser), and this command's `validate` is the authoritative,
  * race-free refusal check (runs inside the runtime lock).
  *
  * A bootstrap happens once: `handle` records a [[BuilderBootstrap]] in the batch that grants the
  * access, and `validate` refuses every later bootstrap (`ALREADY_BOOTSTRAPPED`) whatever roles the
  * builder holds by then.
  *
  * `claimByScopes` selects the mode (computed by the route from `RuntimeOptions.firstAdminScopes`,
  * NEVER from client input):
  *   - `false` (legacy): `validate` also refuses once ANY `User` exists and `handle` always
  *     creates. `scopes` is the full registry (superuser) — the closed-registration- only flow.
  *   - `true` (claim): `validate` also refuses once some existing user already holds ALL of
  *     `scopes` (`ALREADY_BOOTSTRAPPED` — "the owner already exists"). `handle` does
  *     find-or-create: an email that already matches a `User` gets `scopes` GRANTED onto it, and
  *     the user keeps whatever credential it already has. An account with only a password never
  *     proved its email, so `validate` refuses it (`ACCOUNT_OWNERSHIP_UNPROVEN`) unless
  *     `hashedPassword` is that account's stored hash, which the route sends once the request's
  *     password verifies against it. A new email gets a freshly created row carrying `scopes`, same
  *     as legacy. This is what lets an open- registration app (participants can register before the
  *     operator claims ownership) still name a privileged owner, and lets a closed app grant a
  *     non-superuser scope set.
  *
  * `scopes` is computed by the route from the app's `ScopeRegistry`/`firstAdminScopes` (never from
  * client input), so a caller cannot smuggle in scopes outside the registry — and the writer would
  * reject them anyway.
  *
  * `hashedPassword = None` on the CREATE path mints a SHELL user (no password, no identities): the
  * operator's pre-authorized email for a social-login app. The first Google/GitHub sign-in with
  * that email is adopted by `LinkOrCreateOAuthUser` (see [[OAuthLinkPolicy.EmailMatch.Shell]]),
  * linking the identity onto the row and keeping the bootstrap-granted scopes.
  *
  * Both paths also make the email's membership Active, outside the entry policy.
  */
case class BootstrapFirstAdminCommand(
    email: Email,
    hashedPassword: Option[String],
    scopes: PermissionScopes,
    claimByScopes: Boolean
) derives MarcelCodec

object BootstrapFirstAdminCommand extends CommandSpec[Any, Any, BootstrapFirstAdminCommand, Unit]:
  override val name = CommandName("BootstrapFirstAdmin")
  def access: AccessRule[Any, Any, BootstrapFirstAdminCommand, Unit] =
    // No actor exists yet by definition; authorization is the route's token check. `public` here
    // means "the access rule imposes no actor requirement", NOT that the endpoint is unguarded.
    AccessRule.public[Any, BootstrapFirstAdminCommand]
  def validate(
      args: BootstrapFirstAdminCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] =
    val alreadyBootstrapped =
      BuilderBootstrap.hasCompleted(using db) || (
        if args.claimByScopes then Users.existsHoldingAll(args.scopes)(using db)
        else Users.count(using db) > 0
      )
    if alreadyBootstrapped then
      List(
        OperationError.Conflict(
          field = None,
          code = FrameworkErrors.AlreadyBootstrapped,
          message = Message(
            if args.claimByScopes then FrameworkCopy.ownerAlreadyExists
            else FrameworkCopy.firstAdminAlreadyExists
          )
        )
      )
    // Claiming onto a soft-disabled account is refused rather than silently granted: a disabled
    // holder doesn't count for `existsHoldingAll`, so the grant would never flip the app to
    // "claimed" — the banner would stay up and every retry would re-grant onto a dead account.
    else if args.claimByScopes &&
      Users.findByEmail(args.email)(using db).exists(u => !u.isActive)
    then
      List(
        OperationError.Conflict(
          field = None,
          code = FrameworkErrors.UserDisabled,
          message = Message(FrameworkCopy.accountDisabled)
        )
      )
    else if args.claimByScopes && !provesOwnershipOfExistingAccount(args)(using db) then
      List(
        OperationError.Conflict(
          field = None,
          code = FrameworkErrors.AccountOwnershipUnproven,
          message = Message(FrameworkCopy.accountOwnershipUnproven)
        )
      )
    else Nil

  // Password sign-up never proves the email, so a stranger may hold it.
  private def provesOwnershipOfExistingAccount(args: BootstrapFirstAdminCommand)(using
      TypedDb[Any]
  ): Boolean =
    val credential = Users.findByEmail(args.email).flatMap(user => UserCredentials.find(user.id))
    OAuthLinkPolicy.emailMatchOf(credential) match
      case OAuthLinkPolicy.EmailMatch.PasswordOnly =>
        args.hashedPassword == credential.flatMap(_.hashedPassword)
      case OAuthLinkPolicy.EmailMatch.NoUser | OAuthLinkPolicy.EmailMatch.HasIdentity |
          OAuthLinkPolicy.EmailMatch.Shell =>
        true

  def optimisticHint(args: BootstrapFirstAdminCommand, db: TypedDb[Any]): List[EventDraft] = Nil

final class BootstrapFirstAdminHandler(
    resetSettings: PasswordResetSettings,
    isEmailLoginEnabled: Boolean
) extends ClockedSystemHandler(BootstrapFirstAdminCommand):
  protected def decide(args: BootstrapFirstAdminCommand, proof: Unit, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val person = AppPeople.access(args.email)
    val appRoles = AdmissionRoles.appRolesIn(args.scopes.values)
    val reservedScopes = args.scopes.values.diff(appRoles.values)
    val existing = if args.claimByScopes then Users.findByEmail(args.email) else None
    val accountDrafts = existing match
      case Some(user) =>
        val roles = AdmissionRoles.appRolesIn(user.scopes.values ++ args.scopes.values)
        NewAccountDrafts(
          user.id,
          AppPeople.drafts(Admission.admitByFramework(person, roles), reservedScopes).drafts
        )
      case None =>
        val admission = Admission.admitByFramework(person, appRoles)
        NewAccounts.draftSet(admission, args.hashedPassword, reservedScopes = reservedScopes)
    val hasPassword = existing.fold(args.hashedPassword.isDefined)(user =>
      UserCredentials.passwordHashOf(user.id).isDefined
    )
    val firstPasswordEmail =
      if hasPassword || !isEmailLoginEnabled then Nil
      else
        resetSettings
          .firstPasswordEmailDraft(
            accountDrafts.userId,
            args.email,
            now.plus(PasswordResetSettings.LinkLifetime)
          )
          .toList
    Right(
      accountDrafts.drafts ++ firstPasswordEmail :+
        BuilderBootstrap.create(NewBuilderBootstrap(args.email)).draft
    )

/** Built-in command that finds-or-creates a `User` from a verified OAuth broker assertion. The
  * route (`AuthRoutes`, `POST /__marcel/auth/oauth/complete`) verifies the broker's RS256 assertion
  * BEFORE invoking this — so the `(email, provider, subjectId)` args are already proven to come
  * from the broker, never raw client input. Three cases:
  *   - email already known → link the `(provider, subjectId)` if not already linked (idempotent: a
  *     repeat social login of an already-linked account emits nothing and just re-issues a JWT).
  *   - the known email's person is Invited and the User is active → the sign-in also accepts the
  *     invitation, admitting the person with its roles.
  *   - email new → admit through the entry policy and create a password-less user (`hashedPassword =
  *     None`) carrying the identity.
  *
  * Email is the join key, matching the password path: signing in with Google using the same address
  * a password account already uses links into THAT account (auto-link on the broker-verified
  * email).
  */
case class LinkOrCreateOAuthUserCommand(
    email: Email,
    provider: String,
    subjectId: String
) derives MarcelCodec

object LinkOrCreateOAuthUserCommand
    extends CommandSpec[Any, Any, LinkOrCreateOAuthUserCommand, Unit]:
  override val name = CommandName("LinkOrCreateOAuthUser")
  def access: AccessRule[Any, Any, LinkOrCreateOAuthUserCommand, Unit] =
    AccessRule.public[Any, LinkOrCreateOAuthUserCommand]

  /** The link/create gate (account-takeover guard) runs HERE, in `validate`, because the runtime
    * evaluates it under the writer lock — so the read it bases the decision on can't be raced by a
    * concurrent `RegisterUser` for the same email between check and act. (Doing it in the route
    * from an unlocked `runtime.state` snapshot would be a TOCTOU hole.) See [[OAuthLinkPolicy]].
    */
  def validate(
      args: LinkOrCreateOAuthUserCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] =
    val byIdentity = UserCredentials.findByExternalIdentity(args.provider, args.subjectId)(using db)
    val emailMatch =
      if byIdentity.isDefined then OAuthLinkPolicy.EmailMatch.NoUser // unused when matched
      else
        Users.findByEmail(args.email)(using db) match
          case None => OAuthLinkPolicy.EmailMatch.NoUser
          case Some(user) =>
            OAuthLinkPolicy.emailMatchOf(UserCredentials.find(user.id)(using db))
    OAuthLinkPolicy.decide(
      matchedByIdentity = byIdentity.isDefined,
      emailMatch = emailMatch
    ) match
      case OAuthLinkPolicy.Decision.Proceed => Nil
      case OAuthLinkPolicy.Decision.RejectAccountExists =>
        List(
          OperationError.Permission(
            "ACCOUNT_EXISTS",
            Message(FrameworkCopy.accountExists)
          )
        )

  def optimisticHint(args: LinkOrCreateOAuthUserCommand, db: TypedDb[Any]): List[EventDraft] = Nil

final class LinkOrCreateOAuthUserHandler(settings: AppAccessSettings)
    extends ClockedSystemHandler(LinkOrCreateOAuthUserCommand):
  protected def decide(args: LinkOrCreateOAuthUserCommand, proof: Unit, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val identity = ExternalIdentity(provider = args.provider, subjectId = args.subjectId)
    // Resolve by the provider's stable key first: its email can change.
    val linkedUser = UserCredentials.findUserByExternalIdentity(args.provider, args.subjectId)
    val person = AppPeople.access(args.email)
    linkedUser.orElse(Users.findByEmail(args.email)) match
      case Some(user) =>
        val linking = Option
          .when(linkedUser.isEmpty)(
            UserCredentials.upsertDraft(user.id)(credential =>
              credential.copy(externalIdentities = credential.externalIdentities :+ identity)
            )
          )
          .toList
        invitationAcceptanceDrafts(user, AppPeople.forUser(user), args, now).map(_ ++ linking)
      case None =>
        SignUpAdmission
          .admitted(person, EntryRequest.byProvider(person), settings, now)
          .map(NewAccounts.drafts(_, hashedPassword = None, List(identity)))

  private def invitationAcceptanceDrafts(
      user: User,
      person: PersonAccess,
      args: LinkOrCreateOAuthUserCommand,
      now: Instant
  )(using TypedDb[Any]): Either[OperationError, List[EventDraft]] =
    EntryRequest
      .acceptingInvitation(person)
      .filter(_ => user.isActive && user.email == args.email)
      .fold(Right(Nil))(request =>
        SignUpAdmission
          .admitted(person, request, settings, now)
          .map(AppPeople.drafts(_, Set.empty).drafts)
      )

/** No built-in grant/revoke-scopes handler: apps write their own. */
object SystemHandlers:
  def forApp(
      resetSettings: PasswordResetSettings,
      accessSettings: AppAccessSettings,
      isEmailLoginEnabled: Boolean
  ): List[CommandHandler[Any, Any, Any, ?, ?]] =
    List(
      RegisterUserHandler,
      SignUpHandler(accessSettings),
      ChangePasswordHandler,
      new BootstrapFirstAdminHandler(resetSettings, isEmailLoginEnabled),
      LinkOrCreateOAuthUserHandler(accessSettings),
      RequestPasswordResetHandler(resetSettings),
      ResetPasswordHandler(resetSettings)
    ) ++ PeopleCommands.handlers(accessSettings)
