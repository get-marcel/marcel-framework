package marcel.auth

import cats.data.{Kleisli, OptionT}
import cats.effect.IO
import cats.syntax.semigroupk.*
import io.circe.{Codec, Decoder, Encoder}
// Hide marcel's Routes `/`; it clashes with http4s's path extractor.
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.appaccess.{ManagedPeople, SignedInAccess, SignedInRefusal}
import marcel.auth.BootstrapContract.BootstrapErrorResponse
import marcel.auth.RouteResponses.{
  decodeBody,
  internalError,
  internalErrorBody,
  logInternalError,
  rejected
}
import marcel.contracts.AppServedContract
import marcel.i18n.{CopyText, FrameworkCopy, I18nCatalogs, Locale, Locales, Message, Messages}
import marcel.routes.Routes
import marcel.transport.AuthMeResponse
import org.jsoup.Jsoup
import org.http4s.{
  EntityEncoder,
  HttpRoutes,
  MediaType,
  Request,
  Response,
  ResponseCookie,
  SameSite,
  Status,
  Uri
}
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.dsl.io.*
import org.http4s.headers.`Content-Type`
import sttp.model.headers.{Cookie, CookieValueWithMeta}

object AuthRoutes:

  case class RegisterRequest(email: Email, password: String) derives MarcelCodec
  case class LoginRequest(email: Email, password: String) derives MarcelCodec
  case class ChangePasswordRequest(currentPassword: String, newPassword: String) derives MarcelCodec

  case class ForgotPasswordRequest(email: Email) derives MarcelCodec
  case class ResetPasswordRequest(token: EmailProofToken, newPassword: String) derives MarcelCodec

  case class AcceptInvitationRequest(
      token: EmailProofToken,
      newPassword: Option[SubmittedPassword]
  )

  object AcceptInvitationRequest:
    given Decoder[AcceptInvitationRequest] =
      Decoder.forProduct2("token", "newPassword")(AcceptInvitationRequest.apply)

  case class ResetLinkRejectedResponse(error: ResetLinkError) derives MarcelCodec

  case class OAuthCompleteRequest(assertion: String) derives MarcelCodec

  final case class AuthConfigResponse(
      allowPublicRegistration: Boolean,
      loginMethods: List[String],
      canResetPassword: Boolean,
      locale: Locale,
      oauthStartUrl: Option[String],
      oauthAppId: Option[String]
  )

  object AuthConfigResponse:
    private val objectCodec: Codec.AsObject[AuthConfigResponse] = Codec.AsObject.derived

    /** Broker fields are dropped, not null, when unwired: pages test presence. */
    given Codec[AuthConfigResponse] =
      Codec.from(objectCodec, Encoder.instance(config => objectCodec(config).dropNullValues))

  case class PasswordTooShortResponse(error: String, message: String) derives MarcelCodec

  private val MinPasswordLength: Int = NewPassword.MinLength

  private def passwordTooShort(
      messages: Messages,
      definition: CopyText["min" *: EmptyTuple]
  ): PasswordTooShortResponse =
    PasswordTooShortResponse(
      "PASSWORD_TOO_SHORT",
      messages.render(Message(definition, "min" -> MinPasswordLength))
    )

  def routes[AuthContext](
      runtime: Runtime[IO, AuthContext, ?, ?],
      cfg: AuthConfig,
      webDir: fs2.io.file.Path,
      readPolicy: ReadPolicy.Aux[?, AuthContext],
      authContextEncoder: Encoder[AuthContext],
      scopeRegistry: ScopeRegistry[?],
      appRequiresAuth: Boolean,
      firstAdminScopes: Option[PermissionScopes],
      failureBudget: PasswordLoginFailureBudgetLimiter,
      trustedProxyHops: Int,
      passwordResets: PasswordResets,
      invitationAcceptance: InvitationAcceptance,
      signedInAccess: SignedInAccess,
      managedPeople: ManagedPeople,
      i18n: I18nCatalogs = I18nCatalogs.empty(Locales.frameworkDefault),
      signedInPath: IO[String] = IO.pure(Routes.RootPath)
  ): HttpRoutes[IO] =
    val messages = i18n.default
    val apiRoutes = HttpRoutes.of[IO] {

      case req @ POST -> Root / "__marcel" / "auth" / "register" =>
        if !passwordMethodEnabled(cfg) then methodNotEnabled
        else if !cfg.allowPublicRegistration then forbidden(AuthForbiddenCode.RegistrationClosed)
        else
          InteractiveWriteRoute.answer(decodeBody[RegisterRequest](req) { body =>
            NewPassword.parse(body.password) match
              case Left(NewPasswordError.TooShort) =>
                UnprocessableContent(
                  passwordTooShort(messages, FrameworkCopy.passwordTooShort)
                )
              case Right(password) =>
                handleRegister(runtime, messages, cfg, req, body.email, password)
          })

      case req @ POST -> Root / "__marcel" / "auth" / "login" =>
        if !passwordMethodEnabled(cfg) then methodNotEnabled
        else
          decodeBody[LoginRequest](req)(body =>
            handleLogin(
              runtime,
              messages,
              cfg,
              req,
              body.email,
              body.password,
              failureBudget,
              trustedProxyHops
            )
          )

      case req @ POST -> Root / "__marcel" / "auth" / "oauth" / "complete" =>
        InteractiveWriteRoute.answer(
          decodeBody[OAuthCompleteRequest](req)(body =>
            handleOAuthComplete(runtime, messages, cfg, req, body)
          )
        )

      // Set-Cookie only when a cookie came in: blocks CSRF forced logout.
      case req @ POST -> Root / "__marcel" / "auth" / "logout" =>
        Ok(AuthOkResponse.Value).map { resp =>
          if AuthMiddleware.cookiePresent(req) then resp.addCookie(clearedSessionCookie(req))
          else resp
        }

      case req @ POST -> Root / "__marcel" / "auth" / "change-password" =>
        if !passwordMethodEnabled(cfg) then methodNotEnabled
        else
          AuthMiddleware.requireActor(req) match
            case Left(unauth) => IO.pure(unauth)
            case Right(actor) =>
              InteractiveWriteRoute.answer(
                decodeBody[ChangePasswordRequest](req)(body =>
                  handleChangePassword(runtime, messages, req, actor, body)
                )
              )

      case req @ GET -> Root / "__marcel" / "auth" / "me" =>
        AuthMiddleware.requireActor(req) match
          case Left(unauth) => IO.pure(unauth)
          case Right(actor) =>
            runtime.currentDb.flatMap { currentDb =>
              given TypedDb[Any] = currentDb
              Users.find(actor) match
                case Some(user) =>
                  val authContext = readPolicy.buildAuthContextFor(Some(actor), currentDb)
                  given Encoder[AuthContext] = authContextEncoder
                  Ok(AuthMeResponse(user, authContext))
                case None =>
                  IO.pure(unauthorized(AuthUnauthorizedCode.StaleToken))
            }

    }
    val endpoints = contractRoutes(
      runtime,
      messages,
      cfg,
      scopeRegistry,
      appRequiresAuth,
      firstAdminScopes,
      passwordResets
    ) <+>
      apiRoutes <+>
      passwordResetRoutes(runtime, messages, cfg, passwordResets, trustedProxyHops) <+>
      invitationRoutes(runtime, messages, cfg, invitationAcceptance) <+>
      membershipRoutes(runtime, messages, signedInAccess) <+>
      PeopleRoutes.routes(runtime, messages, managedPeople) <+>
      metadataRoutes(cfg, i18n, passwordResets)
    pageAssetRoutes(webDir, messages, runtime.name, signedInPath) <+> underEndpointPrefix(endpoints)

  // An endpoint of `routes` outside this prefix is never reached.
  private val EndpointPrefix = List("__marcel", "auth")

  private def underEndpointPrefix(endpoints: HttpRoutes[IO]): HttpRoutes[IO] =
    Kleisli(request =>
      if isUnderEndpointPrefix(request.pathInfo) then endpoints(request)
      else OptionT.none[IO, Response[IO]]
    )

  // Routes match decoded segments, and tapir's also skip leading slashes.
  private def isUnderEndpointPrefix(path: Uri.Path): Boolean =
    path.segments.iterator
      .map(_.decoded())
      .dropWhile(_.isEmpty)
      .take(EndpointPrefix.size)
      .sameElements(EndpointPrefix)

  private def passwordResetRoutes(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      passwordResets: PasswordResets,
      trustedProxyHops: Int
  ): HttpRoutes[IO] =
    HttpRoutes.of[IO] {
      case req @ POST -> Root / "__marcel" / "auth" / "forgot-password" =>
        if !passwordResets.canResetPassword then methodNotEnabled
        else
          InteractiveWriteRoute.answer(
            decodeBody[ForgotPasswordRequest](req)(body =>
              handleForgotPassword(
                runtime,
                messages,
                req,
                body.email,
                passwordResets,
                trustedProxyHops
              )
            )
          )

      case req @ POST -> Root / "__marcel" / "auth" / "reset-password" =>
        if !passwordMethodEnabled(cfg) then methodNotEnabled
        else
          InteractiveWriteRoute.answer(
            decodeBody[ResetPasswordRequest](req)(body =>
              handleResetPassword(runtime, messages, cfg, req, body, passwordResets)
            )
          )
    }

  private def invitationRoutes(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      invitationAcceptance: InvitationAcceptance
  ): HttpRoutes[IO] =
    HttpRoutes.of[IO] { case req @ POST -> Root / "__marcel" / "auth" / "accept-invitation" =>
      InteractiveWriteRoute.answer(
        decodeBody[AcceptInvitationRequest](req)(body =>
          invitationAcceptance.accept(body.token, body.newPassword).attempt.flatMap {
            case Right(Right(InvitationAcceptanceOutcome.SignedIn(user))) =>
              sessionToken(cfg, user).flatMap(issued(cfg, req, user, _))
            case Right(Right(InvitationAcceptanceOutcome.AdmittedWithoutSession)) =>
              Ok(AuthOkResponse.Value)
            case Right(Left(InvitationAcceptanceRejection.Refused(errors))) =>
              rejected(errors, messages)
            case Right(Left(InvitationAcceptanceRejection.PasswordNotUsed)) => methodNotEnabled
            case Right(Left(InvitationAcceptanceRejection.AccountDisabled)) =>
              forbidden(AuthForbiddenCode.AccountDisabled)
            case Right(Left(InvitationAcceptanceRejection.PasswordTooShort)) =>
              UnprocessableContent(passwordTooShort(messages, FrameworkCopy.passwordTooShort))
            case Left(failure) => internalError(runtime, messages, req, failure)
          }
        )
      )
    }

  private def membershipRoutes(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      signedInAccess: SignedInAccess
  ): HttpRoutes[IO] =
    HttpRoutes.of[IO] {
      case req @ GET -> Root / "__marcel" / "auth" / "membership" =>
        AuthMiddleware.requireVerifiedSubject(req) match
          case Left(unauth) => IO.pure(unauth)
          case Right(subject) =>
            signedInAccess.status(subject).attempt.flatMap {
              case Right(Some(status)) => Ok(status)
              case Right(None) => IO.pure(unauthorized(AuthUnauthorizedCode.StaleToken))
              case Left(failure) => internalError(runtime, messages, req, failure)
            }

      case req @ POST -> Root / "__marcel" / "auth" / "request-access" =>
        AuthMiddleware.requireVerifiedSubject(req) match
          case Left(unauth) => IO.pure(unauth)
          case Right(subject) =>
            InteractiveWriteRoute.answer(signedInAccess.requestAccess(subject).attempt.flatMap {
              case Right(Right(status)) => Ok(status)
              case Right(Left(SignedInRefusal.UnknownUser)) =>
                IO.pure(unauthorized(AuthUnauthorizedCode.StaleToken))
              case Right(Left(SignedInRefusal.Refused(errors))) => rejected(errors, messages)
              case Left(failure) => internalError(runtime, messages, req, failure)
            })
    }

  // Bootstrap checks the bootstrap token; its status is public.
  private def contractRoutes(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      scopeRegistry: ScopeRegistry[?],
      appRequiresAuth: Boolean,
      firstAdminScopes: Option[PermissionScopes],
      passwordResets: PasswordResets
  ): HttpRoutes[IO] =
    val firstAdmin =
      new FirstAdminBootstrap(runtime, cfg, scopeRegistry, appRequiresAuth, firstAdminScopes)
    val administratorLinks = new AdministratorLinks(runtime, firstAdmin, passwordResets)

    def answering[Answer](operation: String)(
        answer: IO[Either[BootstrapErrorResponse, Answer]]
    ): IO[Either[BootstrapErrorResponse, Answer]] =
      answer.handleErrorWith {
        // The outermost route layer answers it, since it is not a bootstrap outcome.
        case refusal @ WriteRefusal(_) => IO.raiseError(refusal)
        case failure =>
          logInternalError(runtime, operation, failure).as(Left(internalErrorBody(messages)))
      }

    AppServedContract.routes(
      List(
        BootstrapContract.bootstrap.serverLogic((body, isSecureRequest) =>
          answering("POST /__marcel/auth/bootstrap")(
            handleBootstrap(
              runtime,
              messages,
              cfg,
              isSecureRequest,
              firstAdmin,
              body
            )
          )
        ),
        BootstrapContract.administratorLink.serverLogic(body =>
          answering("POST /__marcel/auth/administrator-link")(
            administratorLinks
              .create(body.token, body.email)
              .map(_.left.map(bootstrapError(_, messages)))
          )
        ),
        BootstrapContract.bootstrapStatus.serverLogicSuccess(_ =>
          bootstrapStatus(runtime, cfg, firstAdmin)
        )
      )
    )

  private def bootstrapStatus(
      runtime: Runtime[IO, ?, ?, ?],
      cfg: AuthConfig,
      firstAdmin: FirstAdminBootstrap
  ): IO[BootstrapStatusResponse] =
    runtime.currentDb.map { currentDb =>
      BootstrapStatusResponse(
        needsFirstAdmin = firstAdmin.needsFirstAdmin(using currentDb),
        claimMode = firstAdmin.isClaimMode,
        socialMethods = cfg.resolvedLoginMethods.toList
          .filter(_ != LoginMethod.EmailPassword)
          .sortBy(_.wire),
        emailEnabled = passwordMethodEnabled(cfg)
      )
    }

  private def metadataRoutes(
      cfg: AuthConfig,
      i18n: I18nCatalogs,
      passwordResets: PasswordResets
  ): HttpRoutes[IO] =
    HttpRoutes.of[IO] { case GET -> Root / "__marcel" / "auth" / "config" =>
      Ok(
        AuthConfigResponse(
          allowPublicRegistration = cfg.allowPublicRegistration,
          loginMethods = cfg.resolvedLoginMethods.toList.map(_.wire).sorted,
          canResetPassword = passwordResets.canResetPassword,
          locale = i18n.locales.default,
          oauthStartUrl = cfg.broker.map(_.startUrl),
          oauthAppId = cfg.broker.map(_.expectedAudience)
        )
      )
    }

  private def pageAssetRoutes(
      webDir: fs2.io.file.Path,
      messages: Messages,
      appName: Option[String],
      signedInPath: IO[String]
  ): HttpRoutes[IO] =
    HttpRoutes.of[IO] { case GET -> AuthPageAssetAt(asset) =>
      serveAsset(asset, webDir, messages, appName, signedInPath)
    }

  private object AuthPageAssetAt:
    def unapply(requestPath: Path): Option[AuthPageAsset] =
      AuthPageAsset.values.find(_.requestPath == requestPath.renderString)

  private def mediaTypeOf(context: PageTextContext): MediaType = context match
    case PageTextContext.Html => MediaType.text.html
    case PageTextContext.JavaScript => MediaType.application.`javascript`

  private def handleRegister(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      req: Request[IO],
      email: Email,
      password: NewPassword
  ): IO[Response[IO]] =
    val hashed = Password.hashed(password)
    runtime
      .invokeByName(
        SignUpCommand.name,
        io.circe.Encoder[SignUpCommand].apply(SignUpCommand(email, hashed)),
        actor = None,
        causation = None,
        clientReqId = ClientReqId.fresh()
      )
      .attempt
      .flatMap {
        case Right(_) =>
          findAndIssue(runtime, cfg, req, email)
        case Left(err: CommandRejectedError) => rejected(err.errors, messages)
        case Left(other) => internalError(runtime, messages, req, other)
      }

  private type BootstrapOutcome = Either[BootstrapErrorResponse, BootstrapGrant]

  private def handleBootstrap(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      isSecureRequest: Boolean,
      firstAdmin: FirstAdminBootstrap,
      body: BootstrapRequest
  ): IO[BootstrapOutcome] =
    def grant(password: Option[NewPassword]): IO[BootstrapOutcome] =
      firstAdmin.grant(body.email, password).flatMap {
        case Left(refusal) => IO.pure(Left(bootstrapError(refusal, messages)))
        // A claim never proves the caller owns the email, so it signs no one in.
        case Right(()) if firstAdmin.isClaimMode => claimedUser(runtime, body.email)
        case Right(()) => signedInUser(runtime, cfg, isSecureRequest, body.email)
      }

    if !firstAdmin.takesFirstAdmin then
      IO.pure(Left(BootstrapForbiddenResponse(BootstrapForbiddenCode.BootstrapNotNeeded)))
    else
      firstAdmin.tokenRefusal(body.token) match
        case Some(refusal) => IO.pure(Left(bootstrapError(refusal, messages)))
        case None =>
          runtime.currentDb.flatMap { currentDb =>
            given TypedDb[Any] = currentDb
            firstAdmin.accountRefusal(body.email, isLinkOffered = false) match
              case Some(refusal) => IO.pure(Left(bootstrapError(refusal, messages)))
              case None if firstAdmin.isClaimMode && Users.findByEmail(body.email).isDefined =>
                grant(password = None)
              case None =>
                newAccountPassword(messages, cfg, firstAdmin, body.password)
                  .fold(refusal => IO.pure(Left(refusal)), grant)
          }

  private def bootstrapError(
      refusal: FirstAdminRefusal,
      messages: Messages
  ): BootstrapErrorResponse = refusal match
    case FirstAdminRefusal.Forbidden(code) => BootstrapForbiddenResponse(code)
    // Deployed controllers decode this code, not the command's own code.
    case FirstAdminRefusal.OwnershipUnproven =>
      BootstrapCredentialsRejectedResponse(
        BootstrapCredentialsRejectedCode.NoLoginMethod,
        messages(FrameworkCopy.accountOwnershipUnproven)
      )
    case FirstAdminRefusal.NoEnabledSignIn =>
      BootstrapCredentialsRejectedResponse(
        BootstrapCredentialsRejectedCode.NoLoginMethod,
        "that account has no way to sign in under the app's enabled login " +
          "methods — claim a different email or enable a method it can use"
      )
    case FirstAdminRefusal.AdministratorCannotEnter =>
      BootstrapCredentialsRejectedResponse(
        BootstrapCredentialsRejectedCode.NoLoginMethod,
        "the app's administrator has no way to sign in under the app's enabled login " +
          "methods — enable a method they can use"
      )
    case FirstAdminRefusal.CommandRejected(errors) => OperationRejectedBody.of(errors, messages)

  private def newAccountPassword(
      messages: Messages,
      cfg: AuthConfig,
      firstAdmin: FirstAdminBootstrap,
      password: Option[String]
  ): Either[BootstrapErrorResponse, Option[NewPassword]] =
    val socialAvailable = cfg.resolvedLoginMethods.exists(_ != LoginMethod.EmailPassword)
    password match
      case None if !firstAdmin.isClaimMode && !socialAvailable =>
        Left(
          BootstrapCredentialsRejectedResponse(
            BootstrapCredentialsRejectedCode.PasswordRequired,
            messages(FrameworkCopy.firstAdminNeedsPassword)
          )
        )
      case Some(_) if !passwordMethodEnabled(cfg) =>
        Left(BootstrapForbiddenResponse(BootstrapForbiddenCode.MethodNotEnabled))
      case None => Right(None)
      case Some(password) =>
        NewPassword.parse(password).map(Some(_)).left.map { case NewPasswordError.TooShort =>
          BootstrapCredentialsRejectedResponse(
            BootstrapCredentialsRejectedCode.PasswordTooShort,
            passwordTooShort(messages, FrameworkCopy.passwordTooShort).message
          )
        }

  private def claimedUser(runtime: Runtime[IO, ?, ?, ?], email: Email): IO[BootstrapOutcome] =
    userByEmail(runtime, email, s"claimed User with email '${email.value}' not visible in state")
      .map(_.map(BootstrapGrant.Claimed(_)))

  private def signedInUser(
      runtime: Runtime[IO, ?, ?, ?],
      cfg: AuthConfig,
      isSecureRequest: Boolean,
      email: Email
  ): IO[BootstrapOutcome] =
    userByEmail(runtime, email, createdUserMissing(email)).flatMap {
      case Left(missingUser) => IO.pure(Left(missingUser))
      case Right(user) =>
        sessionToken(cfg, user).map(token =>
          Right(BootstrapGrant.SignedIn(user, sessionCookieValue(cfg, isSecureRequest, token)))
        )
    }

  /** Whether the email+password surface is on for this app. When the operator picked a social-only
    * method set, every password route (`login`, `register`, `change-password`, password-mode
    * bootstrap) answers 403 `METHOD_NOT_ENABLED` — hiding the form in the page is presentation,
    * this is the boundary.
    */
  private def passwordMethodEnabled(cfg: AuthConfig): Boolean =
    cfg.resolvedLoginMethods.contains(LoginMethod.EmailPassword)

  private def methodNotEnabled: IO[Response[IO]] =
    forbidden(AuthForbiddenCode.MethodNotEnabled)

  private def handleForgotPassword(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      req: Request[IO],
      email: Email,
      passwordResets: PasswordResets,
      trustedProxyHops: Int
  ): IO[Response[IO]] =
    val buckets = PasswordLoginFailureBudgetLimiter.resetRequestBuckets(
      ClientAddress.of(req, trustedProxyHops)
    )
    PasswordLoginGate.guardCharged(passwordResets.requestLimiter, buckets, messages) {
      passwordResets.requestLink(email).attempt.flatMap {
        case Right(_) => Accepted(AuthOkResponse.Value)
        case Left(failure) => internalError(runtime, messages, req, failure)
      }
    }

  private def handleResetPassword(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      req: Request[IO],
      body: ResetPasswordRequest,
      passwordResets: PasswordResets
  ): IO[Response[IO]] =
    passwordResets.reset(body.token, body.newPassword).attempt.flatMap {
      case Right(Right(user)) => sessionToken(cfg, user).flatMap(issued(cfg, req, user, _))
      case Right(Left(PasswordResetRejection.LinkRejected(linkError))) =>
        BadRequest(ResetLinkRejectedResponse(linkError))
      case Right(Left(PasswordResetRejection.PasswordTooShort)) =>
        UnprocessableContent(passwordTooShort(messages, FrameworkCopy.newPasswordTooShort))
      case Left(failure) => internalError(runtime, messages, req, failure)
    }

  // Only the client layer may refuse: per-account refusal enables lockout.
  private def handleLogin(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      req: Request[IO],
      email: Email,
      password: String,
      failureBudget: PasswordLoginFailureBudgetLimiter,
      trustedProxyHops: Int
  ): IO[Response[IO]] =
    val buckets = PasswordLoginFailureBudgetLimiter.loginBuckets(
      ClientAddress.of(req, trustedProxyHops),
      email
    )
    PasswordLoginGate.guard(failureBudget, buckets, messages) {
      runtime.currentDb.flatMap { currentDb =>
        given TypedDb[Any] = currentDb
        Users.findByEmail(email) match
          case Some(user)
              if user.isActive &&
                UserCredentials.passwordHashOf(user.id).exists(Password.verify(password, _)) =>
            WallClock.now.flatMap { now =>
              val token = JwtCodec.sign(cfg.secret, user.id, now, cfg.tokenTtl)
              issued(cfg, req, user, token).map(PasswordLoginAttempt.Accepted(_))
            }
          case _ =>
            IO.pure(
              PasswordLoginAttempt.Rejected(unauthorized(AuthUnauthorizedCode.InvalidCredentials))
            )
      }
    }

  private def handleOAuthComplete(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      cfg: AuthConfig,
      req: Request[IO],
      body: OAuthCompleteRequest
  ): IO[Response[IO]] =
    cfg.broker match
      case None =>
        forbidden(AuthForbiddenCode.BrokerNotConfigured)
      case Some(brokerCfg) =>
        BrokerAssertion.verify(brokerCfg, body.assertion) match
          case Left(err) =>
            MarcelLog
              .untagged(s"[auth] broker assertion rejected: $err")
              .as(unauthorized(AuthUnauthorizedCode.InvalidAssertion))
          case Right(identity) =>
            val method = LoginMethod.fromWire(identity.provider)
            if !method.exists(cfg.resolvedLoginMethods.contains) then
              forbidden(AuthForbiddenCode.ProviderNotEnabled)
            else
              Email.parse(identity.email) match
                case Left(_) => IO.pure(unauthorized(AuthUnauthorizedCode.InvalidAssertion))
                case Right(email) =>
                  val args = LinkOrCreateOAuthUserCommand(
                    email = email,
                    provider = identity.provider,
                    subjectId = identity.subjectId
                  )
                  runtime
                    .invokeByName(
                      LinkOrCreateOAuthUserCommand.name,
                      io.circe.Encoder[LinkOrCreateOAuthUserCommand].apply(args),
                      actor = None,
                      causation = None,
                      clientReqId = ClientReqId.fresh()
                    )
                    .attempt
                    .flatMap {
                      case Right(_) =>
                        findAndIssueByIdentity(
                          runtime,
                          cfg,
                          req,
                          identity.provider,
                          identity.subjectId
                        )
                      case Left(err: CommandRejectedError) =>
                        val codes = err.errors.map(OperationError.code).toSet
                        if codes.contains("ACCOUNT_EXISTS") || codes.contains("REGISTRATION_CLOSED")
                        then RouteResponses.forbidden(err.errors, messages)
                        else rejected(err.errors, messages)
                      case Left(other) =>
                        internalError(runtime, messages, req, other)
                    }

  private def handleChangePassword(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      req: Request[IO],
      actor: RefTo[User],
      body: ChangePasswordRequest
  ): IO[Response[IO]] =
    runtime.currentDb.flatMap { currentDb =>
      given TypedDb[Any] = currentDb
      Users.find(actor).map(user => verifiedPasswordHash(user, body.currentPassword)) match
        case None => IO.pure(unauthorized(AuthUnauthorizedCode.StaleToken))
        case Some(None) => IO.pure(unauthorized(AuthUnauthorizedCode.InvalidCredentials))
        case Some(Some(verifiedHash)) =>
          NewPassword.parse(body.newPassword) match
            case Left(NewPasswordError.TooShort) =>
              UnprocessableContent(
                passwordTooShort(messages, FrameworkCopy.newPasswordTooShort)
              )
            case Right(newPassword) =>
              changePassword(runtime, messages, req, actor, verifiedHash, newPassword)
    }

  private def changePassword(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      req: Request[IO],
      actor: RefTo[User],
      verifiedHash: PasswordHash,
      newPassword: NewPassword
  ): IO[Response[IO]] =
    val args = ChangePasswordCommand(verifiedHash, Password.hashed(newPassword))
    val argsJson = Encoder[ChangePasswordCommand].apply(args)
    runtime
      .invokeByName(
        ChangePasswordCommand.name,
        argsJson,
        actor = Some(actor),
        causation = None,
        clientReqId = ClientReqId.fresh()
      )
      .attempt
      .flatMap {
        case Right(_) => Ok(AuthOkResponse.Value)
        case Left(err: CommandRejectedError)
            if err.errors.contains(ChangePasswordCommand.currentPasswordChanged) =>
          IO.pure(unauthorized(AuthUnauthorizedCode.InvalidCredentials))
        case Left(err: CommandRejectedError) => rejected(err.errors, messages)
        case Left(other) => internalError(runtime, messages, req, other)
      }

  private def verifiedPasswordHash(user: User, password: String)(using
      TypedDb[Any]
  ): Option[PasswordHash] =
    UserCredentials
      .passwordHashOf(user.id)
      .filter(Password.verify(password, _))
      .flatMap(PasswordHash.parse(_).toOption)

  private def userByEmail(
      runtime: Runtime[IO, ?, ?, ?],
      email: Email,
      lookupFailure: String
  ): IO[Either[InternalErrorResponse, User]] =
    runtime.currentDb.map { currentDb =>
      given TypedDb[Any] = currentDb
      Users
        .findByEmail(email)
        .toRight(InternalErrorResponse(InternalErrorCode.RegisterLookupFailed, lookupFailure))
    }

  private def createdUserMissing(email: Email): String =
    s"created User with email '${email.value}' not visible in state"

  private def sessionToken(cfg: AuthConfig, user: User): IO[String] =
    WallClock.now.map(now => JwtCodec.sign(cfg.secret, user.id, now, cfg.tokenTtl))

  // A missing user is a 500: the command succeeded but the lookup failed.
  private def findAndIssue(
      runtime: Runtime[IO, ?, ?, ?],
      cfg: AuthConfig,
      req: Request[IO],
      email: Email
  ): IO[Response[IO]] =
    userByEmail(runtime, email, createdUserMissing(email)).flatMap {
      case Left(missingUser) => InternalServerError(missingUser)
      case Right(user) => sessionToken(cfg, user).flatMap(issued(cfg, req, user, _))
    }

  // Resolve by (provider, subjectId), not email: the email may have changed.
  private def findAndIssueByIdentity(
      runtime: Runtime[IO, ?, ?, ?],
      cfg: AuthConfig,
      req: Request[IO],
      provider: String,
      subjectId: String
  ): IO[Response[IO]] =
    runtime.currentDb.flatMap { currentDb =>
      given TypedDb[Any] = currentDb
      UserCredentials.findUserByExternalIdentity(provider, subjectId) match
        case None =>
          InternalServerError(OAuthLookupFailedResponse.Value)
        case Some(user) if !user.isActive =>
          forbidden(AuthForbiddenCode.AccountDisabled)
        case Some(user) =>
          WallClock.now.flatMap { now =>
            val token = JwtCodec.sign(cfg.secret, user.id, now, cfg.tokenTtl)
            issued(cfg, req, user, token)
          }
    }

  private def issued(
      cfg: AuthConfig,
      req: Request[IO],
      user: User,
      token: String
  ): IO[Response[IO]] =
    Ok(AuthResponse(user, token))
      .map(_.addCookie(sessionCookie(cfg, isSecureRequest(req), token)))

  /** The session cookie. `Secure` only when the request actually arrived over https (else local
    * http dev could never store it); no `__Host-` prefix for the same reason. `SameSite=Lax` keeps
    * it off cross-site POSTs (CSRF) while still flowing in the same-registrable-domain admin
    * preview iframe. `Path=/` is per-origin — isolated per app on prod subdomains.
    */
  private def sessionCookie(
      cfg: AuthConfig,
      isSecureRequest: Boolean,
      token: String
  ): ResponseCookie =
    ResponseCookie(
      name = AuthMiddleware.SessionCookieName,
      content = token,
      maxAge = Some(cfg.tokenTtl.toSeconds),
      path = Some("/"),
      secure = isSecureRequest,
      httpOnly = true,
      sameSite = Some(SameSite.Lax)
    )

  // The contract endpoints set the same session cookie through Tapir.
  private def sessionCookieValue(
      cfg: AuthConfig,
      isSecureRequest: Boolean,
      token: String
  ): CookieValueWithMeta =
    val cookie = sessionCookie(cfg, isSecureRequest, token)
    CookieValueWithMeta.unsafeApply(
      value = cookie.content,
      expires = cookie.expires.map(_.toInstant),
      maxAge = cookie.maxAge,
      domain = cookie.domain,
      path = cookie.path,
      secure = cookie.secure,
      httpOnly = cookie.httpOnly,
      sameSite = cookie.sameSite.map {
        case SameSite.Lax => Cookie.SameSite.Lax
        case SameSite.Strict => Cookie.SameSite.Strict
        case SameSite.None => Cookie.SameSite.None
      }
    )

  private def clearedSessionCookie(req: Request[IO]): ResponseCookie =
    ResponseCookie(
      name = AuthMiddleware.SessionCookieName,
      content = "",
      maxAge = Some(0L),
      path = Some("/"),
      secure = isSecureRequest(req),
      httpOnly = true,
      sameSite = Some(SameSite.Lax)
    )

  /** Was the original client request https? One shared answer with the origin policy
    * ([[RequestOrigin]]), which reconstructs the app's public origin from the same forwarded
    * headers — the two must never disagree about the scheme.
    */
  private def isSecureRequest(req: Request[IO]): Boolean = RequestOrigin.isSecure(req)

  private def unauthorized(code: AuthUnauthorizedCode): Response[IO] =
    Response[IO](status = Status.Unauthorized).withEntity(AuthUnauthorizedResponse(code))

  private def forbidden(code: AuthForbiddenCode): IO[Response[IO]] =
    Forbidden(AuthForbiddenResponse(code))

  private def serveAsset(
      asset: AuthPageAsset,
      webDir: fs2.io.file.Path,
      messages: Messages,
      appName: Option[String],
      signedInPath: IO[String]
  ): IO[Response[IO]] =
    def readOverride(fileName: String): IO[Either[Throwable, String]] =
      fs2.io.file.Files[IO].readUtf8(webDir / fileName).compile.string.attempt
    val shadowed = readOverride(asset.overrideFileName)
    val bundled = IO.blocking(Option(getClass.getResourceAsStream(asset.resourcePath))).flatMap {
      case None => IO.pure(None)
      case Some(stream) =>
        IO.blocking {
          try Some(new String(stream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8))
          finally stream.close()
        }
    }
    shadowed
      .flatMap {
        case Right(body) => IO.pure(Some(body))
        case Left(_) if asset == AuthPageAsset.LoginPage =>
          readOverride(AuthPageAsset.LoginScript.overrideFileName).flatMap {
            case Right(_) =>
              bundled.map(_.map { body =>
                // Custom login scripts require a visible form without a loader.
                val page = Jsoup.parse(body)
                val _ = page.selectFirst("#f").removeAttr("hidden")
                val _ = page.selectFirst("#config-loading").attr("hidden", "")
                page.outerHtml()
              })
            case Left(_) => bundled
          }
        case Left(_) => bundled
      }
      .flatMap {
        case None => NotFound()
        case Some(body) =>
          signedInPath
            .map(AuthPageText.substitute(body, messages, asset.context, appName, _))
            .flatMap {
              // Never put a raw `{{copy:...}}` marker in front of a user.
              case Left(failure) =>
                InternalServerError(s"${asset.overrideFileName}: ${failure.render}")
              case Right(rendered) =>
                IO.pure(
                  Response[IO](Status.Ok)
                    .withEntity(rendered)(using EntityEncoder.stringEncoder[IO])
                    .withContentType(`Content-Type`(mediaTypeOf(asset.context)))
                    .putHeaders("Cache-Control" -> "no-cache")
                )
            }
      }
