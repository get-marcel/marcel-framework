package marcel.test

import cats.effect.{Deferred, IO, Resource}
import cats.syntax.parallel.*
import cats.syntax.traverse.*
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.values.*
import marcel.appaccess.{
  AccessPolicy,
  AccessStanding,
  AdmissionRoles,
  AppMembership,
  AppPeople,
  ApprovalAuthority,
  DeclaredAccess,
  EntryPolicy,
  ManagePersonCommand,
  ManagedPeople,
  ManagementReach,
  MembershipStatus,
  NewAppMembership,
  PeopleAuthority,
  PeopleGrants,
  PeopleOperation,
  SignedInAccess
}
import marcel.auth.{
  AuthConfig,
  AuthMiddleware,
  AuthRoutes,
  BrokerConfig,
  LoginMethod,
  Password,
  PasswordHash,
  PasswordResetSettings,
  PasswordResetCredentialState,
  PasswordResetToken,
  PasswordResets,
  InvitationAcceptance,
  ResetLinkError,
  PasswordResetProofKey,
  ResetLinkRejection,
  EmailProofToken,
  ResetPasswordCommand
}
import marcel.effects.*
import app.ScopeFixtures.BuilderScope
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import java.nio.file.{Files as JFiles, Path}
import java.time.{Instant, LocalDate}
import scala.concurrent.duration.*

class PasswordResetRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val publicUrl: AppPublicUrl =
    AppPublicUrl.parse("https://app.example.com").getOrElse(fail("public url"))

  private val clientAddress = "203.0.113.7"
  private val bootstrapToken = "bootstrap-secret"

  private val builderRole = BuilderScope.builder.permission
  private val builderManagesPeople = DeclaredAccess(
    AccessPolicy(
      EntryPolicy.InviteOnly,
      ApprovalAuthority.Undeclared,
      List(
        PeopleAuthority(
          builderRole,
          PeopleGrants(
            canInvite = false,
            assignableRoles = AdmissionRoles.none,
            management = ManagementReach.Everyone
          )
        )
      )
    ),
    builderRoles = Set(builderRole)
  )

  case class ProtectedArgs() derives MarcelCodec

  object ProtectedCommand extends CommandSpec[Any, Unit, ProtectedArgs, User]:
    override val name: CommandName = CommandName("protected")
    def access: AccessRule[Any, Unit, ProtectedArgs, User] =
      AccessRule.authenticated[Any, ProtectedArgs]
    def validate(args: ProtectedArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: ProtectedArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private val protectedHandler: CommandHandler[Any, Unit, Any, ProtectedArgs, User] =
    new CommandHandler[Any, Unit, Any, ProtectedArgs, User](ProtectedCommand):
      def handle(args: ProtectedArgs, actor: User, ports: Any)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] = Right(Nil)

  private final case class Stand(
      app: HttpApp[IO],
      runtime: Runtime[IO, Unit, ClockPorts, Unit],
      sender: FakeEmailSender,
      clock: MovableClock,
      key: Option[PasswordResetProofKey],
      deliverMail: IO[Unit],
      dbPath: Path,
      secret: Array[Byte]
  ):
    def linkKey: PasswordResetProofKey = key.getOrElse(fail("no reset link key"))

    def post(path: Uri, body: Json): IO[Response[IO]] =
      app.run(
        Request[IO](Method.POST, path)
          .withEntity(body)
          .putHeaders(Header.Raw(CIString("X-Forwarded-For"), clientAddress))
      )

    def register(email: String, password: String): IO[Response[IO]] =
      post(uri"/__marcel/auth/register", credentials(email, password))

    def login(email: String, password: String): IO[Response[IO]] =
      post(uri"/__marcel/auth/login", credentials(email, password))

    def forgot(email: String): IO[Response[IO]] =
      post(uri"/__marcel/auth/forgot-password", Json.obj("email" -> email.asJson))

    def bootstrap(email: String, password: Option[String] = None): IO[Response[IO]] =
      post(
        uri"/__marcel/auth/bootstrap",
        Json.obj(
          "token" -> bootstrapToken.asJson,
          "email" -> email.asJson,
          "password" -> password.asJson
        )
      )

    def administratorLink(
        email: String,
        token: String = bootstrapToken
    ): IO[(Status, Json)] =
      post(
        uri"/__marcel/auth/administrator-link",
        Json.obj("token" -> token.asJson, "email" -> email.asJson)
      ).flatMap(response => response.as[Json].map(response.status -> _))

    def reset(token: String, newPassword: String): IO[Response[IO]] =
      post(
        uri"/__marcel/auth/reset-password",
        Json.obj("token" -> token.asJson, "newPassword" -> newPassword.asJson)
      )

    def config: IO[Json] =
      app.run(Request[IO](Method.GET, uri"/__marcel/auth/config")).flatMap(_.as[Json])

    def mailedToken: String = AuthTestSupport.resetTokenIn(sender.sent.last).value

    def eventLogHead: IO[EventId] = runtime.snapshot.map(_._2)

    def restartState: RestartState =
      RestartState(dbPath, sender, clock.currentInstant, secret)

  private final case class RestartState(
      dbPath: Path,
      sender: FakeEmailSender,
      currentInstant: Instant,
      secret: Array[Byte]
  )

  private def credentials(email: String, password: String): Json =
    Json.obj("email" -> email.asJson, "password" -> password.asJson)

  private def randomSecret(): Array[Byte] =
    val secret = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(secret)
    secret

  private def stand(
      isPlatformEmailConfigured: Boolean = true,
      enabledLoginMethods: Set[LoginMethod] = Set(LoginMethod.EmailPassword),
      broker: Option[BrokerConfig] = None,
      secret: Array[Byte] = randomSecret(),
      restartState: Option[RestartState] = None,
      isBootstrapApp: Boolean = false,
      hasSignIn: Boolean = true,
      bootstrapAppSeed: Option[Migration[Any]] = None
  ): Resource[IO, Stand] =
    val effectiveSecret = restartState.fold(secret)(_.secret)
    val sender = restartState.fold(new FakeEmailSender)(_.sender)
    val clock = new MovableClock(restartState.fold(Instant.now())(_.currentInstant))
    val dbPath = restartState.fold(JFiles.createTempFile("password-reset-routes-", ".db"))(_.dbPath)
    val emailPorts =
      if isPlatformEmailConfigured then FrameworkEffectPorts(sender)
      else FrameworkEffectPorts.unconfigured
    val opts = RuntimeOptions[Unit, ClockPorts, Unit](
      dbPath = dbPath,
      entities = marcel.entity.Schema.entitiesOf[EmptySchema],
      commandPorts = CommandPortRegistry(ClockPorts(clock)),
      ports = (),
      handlers = if hasSignIn then List(protectedHandler) else Nil,
      frameworkEffects = FrameworkEffects.production(emailPorts, AppAccessFixtures.invitationLinks),
      appPublicUrl = publicUrl,
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      authConfig = AuthConfig(
        secret = effectiveSecret,
        allowPublicRegistration = !isBootstrapApp,
        bootstrapToken = Option.when(isBootstrapApp)(bootstrapToken),
        enabledLoginMethods = enabledLoginMethods,
        broker = broker
      ),
      scopeRegistry = summon[ScopeRegistry[BuilderScope]].erased,
      firstAdminScopes =
        Option.when(isBootstrapApp)(PermissionScopes(builderManagesPeople.firstAdminScopes)),
      access = if isBootstrapApp then builderManagesPeople else AppAccessFixtures.openSignUpAccess,
      migrations = if isBootstrapApp then bootstrapAppSeed.toList else List(SeededAccounts),
      startJobWorker = false
    )
    for
      runtime <- Runtime.create(opts)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("password-reset-routes-web-")))
      failureBudget <- Resource.eval(PasswordLoginFailureBudgetLimiter.create)
      passwordResets <- Resource.eval(PasswordResets.create(runtime, opts))
      workers = Runtime.handDrivenWorkers(runtime, opts, WallClock.now)
    yield Stand(
      app = AuthMiddleware(opts.authConfig, runtime.currentDb)(
        AuthRoutes.routes(
          runtime,
          opts.authConfig,
          fs2.io.file.Path.fromNioPath(webDir),
          opts.readPolicy,
          opts.authContextEncoder,
          opts.scopeRegistry,
          opts.hasAuthenticatedCommands,
          opts.firstAdminScopes,
          failureBudget,
          HttpSecurityEnv.DefaultTrustedProxyHops,
          passwordResets,
          InvitationAcceptance.create(runtime, opts),
          SignedInAccess.create(runtime, opts),
          ManagedPeople.create(runtime, opts)
        )
      ).orNotFound,
      runtime = runtime,
      sender = sender,
      clock = clock,
      key = PasswordResetProofKey.derive(effectiveSecret),
      deliverMail = AuthTestSupport.deliverQueuedEffects(workers),
      dbPath = dbPath,
      secret = effectiveSecret
    )

  case class EmptySchema()

  private def errorCodeOf(response: Response[IO]): IO[Option[String]] =
    response.as[Json].map(_.hcursor.downField("error").as[String].toOption)

  private def canResetPasswordOf(config: Json): Option[Boolean] =
    config.hcursor.downField("canResetPassword").as[Boolean].toOption

  private def userIdOf(stand: Stand, email: Email): IO[RefTo[User]] =
    stand.runtime.state.map { rawDb =>
      given TypedDb[Any] = TypedDb.detached[Any](rawDb)
      Users.findByEmail(email).map(_.id).getOrElse(fail(s"no user ${email.value}"))
    }

  private def userOf(stand: Stand, email: Email): IO[User] =
    stand.runtime.state.map { rawDb =>
      given TypedDb[Any] = TypedDb.detached[Any](rawDb)
      Users.findByEmail(email).getOrElse(fail(s"no user ${email.value}"))
    }

  private def accessOf(stand: Stand, email: Email) =
    stand.runtime.state.map(rawDb => AppPeople.access(email)(using TypedDb.detached[Any](rawDb)))

  private def passwordHashOfStored(stand: Stand, userId: RefTo[User]): IO[PasswordHash] =
    stand.runtime.state.map { rawDb =>
      given TypedDb[Any] = TypedDb.detached[Any](rawDb)
      UserCredentials
        .passwordHashOf(userId)
        .flatMap(PasswordHash.parse(_).toOption)
        .getOrElse(fail("no stored hash"))
    }

  private def hasSessionCookie(response: Response[IO]): Boolean =
    response.cookies.exists(_.name == AuthMiddleware.SessionCookieName)

  test("config reports canResetPassword when email login and platform email exist"):
    stand().use(_.config).map(config => assertEquals(canResetPasswordOf(config), Some(true)))

  test("passwordless bootstrap emails a first-password link that sets the password and logs in"):
    val email = Email.unsafe("builder@x.com")
    for
      bootstrapped <- stand(isBootstrapApp = true).use { firstStand =>
        for
          first <- firstStand.bootstrap(email.value)
          userBefore <- userOf(firstStand, email)
          accessBefore <- accessOf(firstStand, email)
          repeated <- firstStand.bootstrap("other@x.com")
        yield
          assertEquals(first.status, Status.Ok)
          assertEquals(repeated.status, Status.UnprocessableContent)
          assertEquals(firstStand.sender.sent, Nil)
          assertEquals(accessBefore.standing, AccessStanding.Active)
          assert(userBefore.scopes.has(builderRole), userBefore.scopes.toString)
          (firstStand.restartState, userBefore, accessBefore)
      }
      (restartState, userBefore, accessBefore) = bootstrapped
      _ <- stand(restartState = Some(restartState), isBootstrapApp = true).use { restarted =>
        for
          _ <- restarted.deliverMail
          mailedToken = EmailProofToken(restarted.mailedToken)
          reset <- restarted.reset(mailedToken.value, "first-password")
          resetBody <- reset.as[Json]
          login <- restarted.login(email.value, "first-password")
          userAfter <- userOf(restarted, email)
          accessAfter <- accessOf(restarted, email)
        yield
          assertEquals(restarted.sender.sent.map(_.to), List(email))
          assertEquals(reset.status, Status.Ok, resetBody.noSpaces)
          assertEquals(login.status, Status.Ok)
          assertEquals(userAfter.id, userBefore.id)
          assertEquals(userAfter.scopes, userBefore.scopes)
          assertEquals(accessAfter, accessBefore)
      }
    yield ()

  test("bootstrap does not email builders who already have a password"):
    stand(isBootstrapApp = true).use { stand =>
      for
        response <- stand.bootstrap("builder@x.com", Some("existing-password"))
        _ <- stand.deliverMail
      yield
        assertEquals(response.status, Status.Ok)
        assertEquals(stand.sender.sent, Nil)
    }

  private def withoutLink(administrator: String): (Status, Json) =
    Status.Ok -> Json.obj("administrator" -> administrator.asJson, "link" -> Json.Null)
  private val noLinkNeeded = withoutLink("not_needed")

  private def refusalCodeOf(answer: (Status, Json)): (Status, Option[String]) =
    val (status, body) = answer
    status -> body.hcursor.get[String]("error").toOption

  private def tokenOf(answer: (Status, Json)): String =
    val (status, body) = answer
    assertEquals(status, Status.Ok, body.noSpaces)
    assertEquals(body.hcursor.get[String]("administrator"), Right("awaiting_password"))
    val link = body.hcursor.get[String]("link").fold(throw _, identity)
    val page = "https://app.example.com/auth/reset-password#token="
    assert(link.startsWith(page), link)
    link.drop(page.length)

  test("without email, the administrator link creates the builder, who chooses a password once"):
    val email = Email.unsafe("builder@x.com")
    stand(isPlatformEmailConfigured = false, isBootstrapApp = true).use { stand =>
      for
        first <- stand.administratorLink(email.value).map(tokenOf)
        user <- userOf(stand, email)
        access <- accessOf(stand, email)
        _ = stand.clock.advanceBy(PasswordResetSettings.LinkLifetime.toSeconds.seconds + 1.second)
        expired <- stand.reset(first, "first-password")
        expiredCode <- errorCodeOf(expired)
        other <- stand.administratorLink("other@x.com")
        second <- stand.administratorLink(email.value).map(tokenOf)
        chosen <- stand.reset(second, "first-password")
        repeated <- stand.reset(second, "another-password")
        repeatedCode <- errorCodeOf(repeated)
        login <- stand.login(email.value, "first-password")
        settled <- stand.administratorLink(email.value)
        settledForOther <- stand.administratorLink("other@x.com")
      yield
        assert(user.scopes.has(builderRole), user.scopes.toString)
        assertEquals(access.standing, AccessStanding.Active)
        assertEquals(expiredCode, Some("RESET_LINK_EXPIRED"))
        assertEquals(other._1, Status.UnprocessableContent)
        assert(other._2.noSpaces.contains("ALREADY_BOOTSTRAPPED"), other._2.noSpaces)
        assertEquals(chosen.status, Status.Ok)
        assert(hasSessionCookie(chosen))
        assertEquals(repeatedCode, Some("RESET_LINK_USED"))
        assertEquals(login.status, Status.Ok)
        assertEquals(settled, noLinkNeeded)
        assertEquals(settledForOther, noLinkNeeded)
    }

  test("the administrator link needs the bootstrap token and email sign-in"):
    for
      wrongToken <- stand(isBootstrapApp = true).use(_.administratorLink("a@x.com", "wrong"))
      noEmailSignIn <- stand(
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(AuthTestSupport.broker),
        isBootstrapApp = true
      ).use(_.administratorLink("a@x.com"))
      noToken <- stand().use(_.administratorLink("a@x.com"))
    yield assertEquals(
      List(wrongToken, noEmailSignIn, noToken),
      List("INVALID_BOOTSTRAP_TOKEN", "METHOD_NOT_ENABLED", "BOOTSTRAP_NOT_CONFIGURED")
        .map(code => Status.Forbidden -> Json.obj("error" -> code.asJson))
    )

  test("an app without sign-in needs no administrator link and gets no account"):
    stand(isBootstrapApp = true, hasSignIn = false).use { stand =>
      for
        answer <- stand.administratorLink("builder@x.com")
        events <- EventStore.readAll(stand.dbPath)
      yield
        assertEquals(answer, noLinkNeeded)
        assert(!events.toString.contains("builder@x.com"))
    }

  test("the administrator link never opens an account that a stranger registered"):
    val email = Email.unsafe("builder@x.com")
    stand(isBootstrapApp = true).use { stand =>
      for
        _ <- stand.runtime.invoke(
          RegisterUserHandler,
          RegisterUserCommand(email, Password.hash(List("stranger", "password").mkString("-"))),
          clientReqId = ClientReqId.fresh()
        )
        (status, body) <- stand.administratorLink(email.value)
        user <- userOf(stand, email)
      yield
        assertEquals(status, Status.UnprocessableContent)
        assertEquals(body.hcursor.get[String]("error"), Right("NO_LOGIN_METHOD"))
        assertEquals(user.scopes, PermissionScopes.empty)
    }

  test("overlapping first calls all give the administrator a link"):
    stand(isBootstrapApp = true).use { stand =>
      for
        answers <- List.fill(8)(stand.administratorLink("builder@x.com")).parSequence
        chosen <- stand.reset(tokenOf(answers.last), "first-password")
      yield
        answers.foreach(tokenOf)
        assertEquals(chosen.status, Status.Ok)
    }

  private final case class SeededAdmission(
      email: Email,
      identities: List[ExternalIdentity],
      scopes: Set[PermissionScope]
  ) extends Migration[Any]:
    val date = LocalDate.of(2026, 10, 13)
    val slug = "seeded_admission"
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] =
      val user = User.create(NewUser(email, isActive = true))
      val membership = AppMembership.create(
        NewAppMembership(None, MembershipStatus.Active, Some(user.entity.id))
      )
      val credential =
        UserCredential.create(NewUserCredential(user.entity.id, None, identities))
      val grants = Option.when(scopes.nonEmpty)(
        scopeGrant.grantScopes(user.entity, scopes).fold(error => fail(error.toString), identity)
      )
      List(user.draft, membership.draft, credential.draft) ++ grants

  private val emailAndGoogle = Set(LoginMethod.EmailPassword, LoginMethod.Google)

  test("a Google account becomes the administrator only while Google sign-in is enabled"):
    val email = "ana@x.com"
    val seed = SeededAdmission(
      Email.unsafe(email),
      List(ExternalIdentity("google", "g-1")),
      scopes = Set.empty
    )
    for
      claimed <- stand(
        enabledLoginMethods = emailAndGoogle,
        broker = Some(AuthTestSupport.broker),
        isBootstrapApp = true,
        bootstrapAppSeed = Some(seed)
      ).use { stand =>
        for
          first <- stand.administratorLink(email)
          user <- userOf(stand, Email.unsafe(email))
          repeated <- stand.administratorLink(email)
        yield (first, user.scopes.has(builderRole), repeated)
      }
      refused <- stand(isBootstrapApp = true, bootstrapAppSeed = Some(seed)).use(
        _.administratorLink(email)
      )
    yield
      assertEquals(claimed, (withoutLink("added"), true, noLinkNeeded))
      assertEquals(
        refusalCodeOf(refused),
        Status.UnprocessableContent -> Some("NO_LOGIN_METHOD")
      )

  test("a builder whose only sign-in was turned off is refused, unless another can enter"):
    val email = Email.unsafe("builder@x.com")
    val otherAdministrator = SeededAdmission(
      Email.unsafe("other@x.com"),
      List(ExternalIdentity("github", "h-1")),
      scopes = builderManagesPeople.firstAdminScopes
    )
    for
      (settled, restartState) <- stand(
        enabledLoginMethods = emailAndGoogle,
        broker = Some(AuthTestSupport.broker),
        isBootstrapApp = true
      ).use { stand =>
        for
          _ <- stand.administratorLink(email.value).map(tokenOf)
          _ <- stand.runtime.invokeByName(
            LinkOrCreateOAuthUserCommand.name,
            LinkOrCreateOAuthUserCommand(email, "google", "g-1").asJson,
            clientReqId = ClientReqId.fresh()
          )
          settled <- stand.administratorLink(email.value)
        yield (settled, stand.restartState)
      }
      withoutGoogle <- stand(restartState = Some(restartState), isBootstrapApp = true)
        .use(_.administratorLink(email.value))
      withOther <- stand(
        enabledLoginMethods = Set(LoginMethod.EmailPassword, LoginMethod.GitHub),
        broker = Some(AuthTestSupport.broker),
        restartState = Some(restartState),
        isBootstrapApp = true,
        bootstrapAppSeed = Some(otherAdministrator)
      ).use(_.administratorLink(email.value))
    yield
      assertEquals(settled, noLinkNeeded)
      assertEquals(
        withoutGoogle,
        Status.UnprocessableContent -> Json.obj(
          "error" -> "NO_LOGIN_METHOD".asJson,
          "message" -> ("the app's administrator has no way to sign in under the app's enabled " +
            "login methods — enable a method they can use").asJson
        )
      )
      assertEquals(withOther, noLinkNeeded)

  test("an app whose builder was removed needs no administrator link"):
    val builderEmail = Email.unsafe("builder@x.com")
    val successorEmail = Email.unsafe("successor@x.com")
    val successor = SeededAdmission(successorEmail, Nil, scopes = Set(builderRole))
    stand(isBootstrapApp = true, bootstrapAppSeed = Some(successor)).use { stand =>
      for
        _ <- stand.administratorLink(builderEmail.value).map(tokenOf)
        successorId <- userIdOf(stand, successorEmail)
        _ <- stand.runtime.invokeByName(
          ManagePersonCommand.name,
          ManagePersonCommand(builderEmail, PeopleOperation.Remove).asJson,
          actor = Some(successorId),
          clientReqId = ClientReqId.fresh()
        )
        access <- accessOf(stand, builderEmail)
        answers <- List(builderEmail, successorEmail).traverse(email =>
          stand.administratorLink(email.value)
        )
      yield
        assertEquals(access.standing, AccessStanding.Removed)
        assertEquals(answers, List(noLinkNeeded, noLinkNeeded))
    }

  test("an administrator that a migration made without a sign-in gets the link"):
    val email = "seeded@x.com"
    val seed = SeededAdmission(
      Email.unsafe(email),
      identities = Nil,
      scopes = builderManagesPeople.firstAdminScopes
    )
    stand(isBootstrapApp = true, bootstrapAppSeed = Some(seed)).use { stand =>
      for
        other <- stand.administratorLink("other@x.com")
        token <- stand.administratorLink(email).map(tokenOf)
        chosen <- stand.reset(token, "first-password")
        settled <- stand.administratorLink("other@x.com")
      yield
        assertEquals(other._1, Status.UnprocessableContent)
        assert(other._2.noSpaces.contains("ALREADY_BOOTSTRAPPED"), other._2.noSpaces)
        assertEquals(chosen.status, Status.Ok)
        assertEquals(settled, noLinkNeeded)
    }

  test("a link that cannot be signed is an internal error"):
    stand(isBootstrapApp = true, secret = Array.emptyByteArray)
      .use(_.administratorLink("builder@x.com"))
      .map(answer =>
        assertEquals(
          refusalCodeOf(answer),
          Status.InternalServerError -> Some("INTERNAL_ERROR")
        )
      )

  test("a password reset does not let the bootstrap grant a stranger's account"):
    val email = Email.unsafe("builder@x.com")
    stand(isBootstrapApp = true).use { stand =>
      for
        _ <- stand.runtime.invoke(
          RegisterUserHandler,
          RegisterUserCommand(email, Password.hash(List("stranger", "password").mkString("-"))),
          clientReqId = ClientReqId.fresh()
        )
        _ <- stand.forgot(email.value)
        _ <- stand.deliverMail
        reset <- stand.reset(stand.mailedToken, "builder-password")
        eventsBefore <- EventStore.readAll(stand.dbPath)
        refused <- stand.bootstrap(email.value, Some("builder-password"))
        code <- errorCodeOf(refused)
        eventsAfter <- EventStore.readAll(stand.dbPath)
        user <- userOf(stand, email)
      yield
        assertEquals(reset.status, Status.Ok)
        assertEquals(refused.status, Status.UnprocessableContent)
        assertEquals(code, Some("NO_LOGIN_METHOD"))
        assertEquals(eventsAfter, eventsBefore)
        assertEquals(user.scopes, PermissionScopes.empty)
    }

  test("passwordless bootstrap sends no email when platform email is unavailable"):
    stand(isPlatformEmailConfigured = false, isBootstrapApp = true).use { stand =>
      for
        response <- stand.bootstrap("builder@x.com")
        _ <- stand.deliverMail
      yield
        assertEquals(response.status, Status.Ok)
        assertEquals(stand.sender.sent, Nil)
    }

  test("passwordless bootstrap sends no email when email login is disabled"):
    stand(
      enabledLoginMethods = Set(LoginMethod.Google),
      broker = Some(AuthTestSupport.broker),
      isBootstrapApp = true
    ).use { stand =>
      for
        response <- stand.bootstrap("builder@x.com")
        _ <- stand.deliverMail
      yield
        assertEquals(response.status, Status.Ok)
        assertEquals(stand.sender.sent, Nil)
    }

  test("config reports canResetPassword=false when platform email is unconfigured"):
    stand(isPlatformEmailConfigured = false)
      .use(_.config)
      .map(config => assertEquals(canResetPasswordOf(config), Some(false)))

  test("config reports canResetPassword=false when email login is off"):
    stand(enabledLoginMethods = Set(LoginMethod.Google), broker = Some(AuthTestSupport.broker))
      .use(_.config)
      .map(config => assertEquals(canResetPasswordOf(config), Some(false)))

  test("an empty auth secret boots with reset unavailable"):
    stand(secret = Array.emptyByteArray)
      .use(_.config)
      .map(config => assertEquals(canResetPasswordOf(config), Some(false)))

  test("forgot-password for a known email answers 202 and mails a fragment link"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        response <- stand.forgot("ana@x.com")
        body <- response.as[Json]
        _ <- stand.deliverMail
      yield
        assertEquals(response.status, Status.Accepted)
        assertEquals(body, Json.obj("ok" -> true.asJson))
        assertEquals(stand.sender.sent.size, 1)
        val mail = stand.sender.sent.head
        assertEquals(mail.to.value, "ana@x.com")
        assertEquals(mail.subject, "Reset your password")
        assert(
          mail.text.contains("https://app.example.com/auth/reset-password#token="),
          mail.text
        )
        assert(!mail.text.contains("?token"), mail.text)
        assert(mail.text.contains("valid for 1 h"), mail.text)
        assert(mail.html.contains("href=\"https://app.example.com/auth/reset-password#token="))
    }

  test("forgot-password for an unknown email answers 202 and sends nothing"):
    stand().use { stand =>
      for
        response <- stand.forgot("nobody@x.com")
        body <- response.as[Json]
        _ <- stand.deliverMail
      yield
        assertEquals(response.status, Status.Accepted)
        assertEquals(body, Json.obj("ok" -> true.asJson))
        assertEquals(stand.sender.sent, Nil)
    }

  test("forgot-password for an inactive user sends nothing"):
    stand().use { stand =>
      for
        inactiveResponse <- stand.forgot(SeededAccounts.inactiveEmail.value)
        _ <- stand.deliverMail
      yield
        assertEquals(inactiveResponse.status, Status.Accepted)
        assertEquals(stand.sender.sent, Nil)
    }

  test("forgot-password for an address with no usable account leaves the event log alone"):
    stand().use { stand =>
      for
        before <- stand.eventLogHead
        _ <- stand.forgot("nobody@x.com")
        _ <- stand.forgot(SeededAccounts.inactiveEmail.value)
        afterRefusedGuesses <- stand.eventLogHead
        _ <- stand.forgot(SeededAccounts.activeEmail.value)
        afterRealRequest <- stand.eventLogHead
      yield
        assertEquals(afterRefusedGuesses, before)
        assertNotEquals(afterRealRequest, before)
    }

  test("forgot-password answers 403 METHOD_NOT_ENABLED when reset is unavailable"):
    stand(isPlatformEmailConfigured = false).use { stand =>
      for
        response <- stand.forgot("ana@x.com")
        code <- errorCodeOf(response)
      yield
        assertEquals(response.status, Status.Forbidden)
        assertEquals(code, Some("METHOD_NOT_ENABLED"))
    }

  test("forgot-password admits exactly the allowance, then answers 429 TOO_MANY_ATTEMPTS"):
    val allowance = PasswordLoginFailureBudget.resetRequestPerClientAllowance
    stand().use { stand =>
      for
        accepted <- (1 to allowance).toList.traverse(_ => stand.forgot("nobody@x.com"))
        refused <- stand.forgot("nobody@x.com")
        refusedBody <- refused.as[Json]
      yield
        assert(accepted.forall(_.status == Status.Accepted), accepted.map(_.status).toString)
        assertEquals(refused.status, Status.TooManyRequests)
        assert(refused.headers.get(CIString("Retry-After")).isDefined)
        assert(refusedBody.noSpaces.contains("TOO_MANY_ATTEMPTS"), refusedBody.noSpaces)
    }

  test("a concurrent burst of forgot-password requests mails no more than the allowance"):
    val allowance = PasswordLoginFailureBudget.resetRequestPerClientAllowance
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        startGate <- Deferred[IO, Unit]
        burst <- List
          .fill(allowance * 4)(startGate.get *> stand.forgot("ana@x.com"))
          .parTraverse(identity)
          .both(startGate.complete(()))
          .map(_._1)
        _ <- stand.deliverMail
      yield
        assertEquals(burst.count(_.status == Status.Accepted), allowance)
        assertEquals(burst.count(_.status == Status.TooManyRequests), allowance * 3)
        assertEquals(stand.sender.sent.size, allowance)
    }

  test("reset-password signs the user in with the new password and retires the old one"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        _ <- stand.forgot("ana@x.com")
        _ <- stand.deliverMail
        response <- stand.reset(stand.mailedToken, "new-password")
        body <- response.as[Json]
        newLogin <- stand.login("ana@x.com", "new-password")
        oldLogin <- stand.login("ana@x.com", "old-password")
      yield
        assertEquals(response.status, Status.Ok)
        assert(hasSessionCookie(response), response.cookies.toString)
        assertEquals(
          body.hcursor.downField("user").downField("email").as[String].toOption,
          Some("ana@x.com")
        )
        assert(body.hcursor.downField("token").as[String].isRight)
        assertEquals(newLogin.status, Status.Ok)
        assertEquals(oldLogin.status, Status.Unauthorized)
    }

  test("an admitted shell can set its first password after restart without changing access"):
    val email = SeededAccounts.passwordlessEmail
    for
      issued <- stand().use { first =>
        for
          userBefore <- userOf(first, email)
          accessBefore <- accessOf(first, email)
          response <- first.forgot(email.value)
          _ <- first.deliverMail
        yield
          assertEquals(response.status, Status.Accepted)
          assertEquals(first.sender.sent.size, 1)
          (first.restartState, first.mailedToken, userBefore, accessBefore)
      }
      (restartState, token, userBefore, accessBefore) = issued
      _ <- stand(restartState = Some(restartState)).use { restarted =>
        for
          reset <- restarted.reset(token, "first-password")
          login <- restarted.login(email.value, "first-password")
          userAfter <- userOf(restarted, email)
          accessAfter <- accessOf(restarted, email)
          used <- restarted.reset(token, "another-password")
          usedCode <- errorCodeOf(used)
        yield
          assertEquals(reset.status, Status.Ok)
          assert(hasSessionCookie(reset), reset.cookies.toString)
          assertEquals(login.status, Status.Ok)
          assertEquals(userAfter.id, userBefore.id)
          assertEquals(userAfter.scopes, userBefore.scopes)
          assertEquals(accessAfter, accessBefore)
          assertEquals(used.status, Status.BadRequest)
          assertEquals(usedCode, Some("RESET_LINK_USED"))
      }
    yield ()

  test("concurrent first-password resets spend the link exactly once"):
    val email = SeededAccounts.passwordlessEmail
    stand().use { stand =>
      for
        _ <- stand.forgot(email.value)
        _ <- stand.deliverMail
        token = stand.mailedToken
        attempts <- List("first-password-a", "first-password-b").parTraverse(password =>
          stand.reset(token, password).map(response => (password, response))
        )
        winner = attempts.collectFirst {
          case (password, response) if response.status == Status.Ok =>
            password
        }
        loser = attempts.collectFirst {
          case (_, response) if response.status != Status.Ok =>
            response
        }
        loserCode <- errorCodeOf(loser.getOrElse(fail(attempts.map(_._2.status).toString)))
        winningLogin <- stand.login(
          email.value,
          winner.getOrElse(fail(attempts.map(_._2.status).toString))
        )
      yield
        assertEquals(attempts.count(_._2.status == Status.Ok), 1)
        assertEquals(attempts.count(_._2.status == Status.BadRequest), 1)
        assertEquals(loserCode, Some("RESET_LINK_USED"))
        assertEquals(winningLogin.status, Status.Ok)
    }

  test("a link used once is RESET_LINK_USED the second time"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        _ <- stand.forgot("ana@x.com")
        _ <- stand.deliverMail
        token = stand.mailedToken
        first <- stand.reset(token, "new-password")
        second <- stand.reset(token, "another-password")
        code <- errorCodeOf(second)
      yield
        assertEquals(first.status, Status.Ok)
        assertEquals(second.status, Status.BadRequest)
        assertEquals(code, Some("RESET_LINK_USED"))
    }

  test("a second link after a reset works once and is then spent"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        _ <- stand.forgot("ana@x.com")
        _ <- stand.deliverMail
        first <- stand.reset(stand.mailedToken, "new-password")
        _ <- stand.forgot("ana@x.com")
        _ <- stand.deliverMail
        secondToken = stand.mailedToken
        second <- stand.reset(secondToken, "newer-password")
        stale <- stand.reset(secondToken, "third-password")
        code <- errorCodeOf(stale)
      yield
        assertEquals(first.status, Status.Ok)
        assertEquals(second.status, Status.Ok)
        assertEquals(code, Some("RESET_LINK_USED"))
    }

  test("a malformed token is RESET_LINK_INVALID"):
    stand().use { stand =>
      for
        response <- stand.reset("not-a-token", "new-password")
        code <- errorCodeOf(response)
      yield
        assertEquals(response.status, Status.BadRequest)
        assertEquals(code, Some("RESET_LINK_INVALID"))
    }

  test("reset-password without platform email answers RESET_LINK_INVALID for any token"):
    stand(isPlatformEmailConfigured = false).use { stand =>
      for
        response <- stand.reset("not-a-token", "new-password")
        code <- errorCodeOf(response)
      yield
        assertEquals(response.status, Status.BadRequest)
        assertEquals(code, Some("RESET_LINK_INVALID"))
    }

  test("a link older than one hour is RESET_LINK_EXPIRED"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        _ <- stand.forgot("ana@x.com")
        _ <- stand.deliverMail
        _ = stand.clock.advanceBy(PasswordResetSettings.LinkLifetime.toSeconds.seconds + 1.second)
        response <- stand.reset(stand.mailedToken, "new-password")
        code <- errorCodeOf(response)
      yield
        assertEquals(response.status, Status.BadRequest)
        assertEquals(code, Some("RESET_LINK_EXPIRED"))
    }

  test("an inactive link is invalid and a wrong passwordless marker is used"):
    stand().use { stand =>
      for
        inactiveId <- userIdOf(stand, SeededAccounts.inactiveEmail)
        passwordlessId <- userIdOf(stand, SeededAccounts.passwordlessEmail)
        expiresAt = stand.clock.currentInstant.plus(PasswordResetSettings.LinkLifetime)
        tokenFor = (userId: RefTo[User]) =>
          PasswordResetToken
            .sign(
              userId,
              SeededAccounts.activeEmail,
              expiresAt,
              PasswordResetCredentialState.WithPassword(SeededAccounts.passwordHash),
              stand.linkKey
            )
            .value
        inactiveResponse <- stand.reset(tokenFor(inactiveId), "new-password")
        passwordlessResponse <- stand.reset(tokenFor(passwordlessId), "new-password")
        inactiveCode <- errorCodeOf(inactiveResponse)
        passwordlessCode <- errorCodeOf(passwordlessResponse)
      yield
        assertEquals(inactiveCode, Some("RESET_LINK_INVALID"))
        assertEquals(passwordlessCode, Some("RESET_LINK_USED"))
    }

  test("a too-short new password is a 422 and leaves the link usable"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        _ <- stand.forgot("ana@x.com")
        _ <- stand.deliverMail
        token = stand.mailedToken
        short <- stand.reset(token, "short")
        code <- errorCodeOf(short)
        retry <- stand.reset(token, "long-enough-password")
      yield
        assertEquals(short.status, Status.UnprocessableContent)
        assertEquals(code, Some("PASSWORD_TOO_SHORT"))
        assertEquals(retry.status, Status.Ok)
    }

  test("reset-password answers 403 METHOD_NOT_ENABLED when email login is off"):
    stand(enabledLoginMethods = Set(LoginMethod.Google), broker = Some(AuthTestSupport.broker))
      .use { stand =>
        for
          response <- stand.reset("any-token", "new-password")
          code <- errorCodeOf(response)
        yield
          assertEquals(response.status, Status.Forbidden)
          assertEquals(code, Some("METHOD_NOT_ENABLED"))
      }

  private def resetCommandOutcome(
      stand: Stand,
      command: ResetPasswordCommand,
      requestId: String
  ): IO[Either[Throwable, List[Event]]] =
    stand.runtime
      .invokeByName(
        ResetPasswordCommand.name,
        Encoder[ResetPasswordCommand].apply(command),
        clientReqId = ClientReqId(requestId)
      )
      .attempt

  private def rejectedLinkError(outcome: Either[Throwable, List[Event]]): Option[ResetLinkError] =
    outcome.left.toOption.collect { case rejection: CommandRejectedError =>
      ResetLinkRejection.linkErrorOf(rejection.errors)
    }.flatten

  private def freshPasswordHash(plain: String): PasswordHash =
    PasswordHash.parse(Password.hashUnsafe(plain)).getOrElse(fail("hash"))

  private def changeEmail(stand: Stand, userId: RefTo[User], email: Email): IO[Unit] =
    stand.runtime
      .invoke(
        ChangeFixtureUserEmailHandler,
        ChangeFixtureUserEmail(userId, email),
        clientReqId = ClientReqId.fresh()
      )
      .void

  test("an issued reset proof cannot authorize its User after the address is reused"):
    val changedEmail = Email.unsafe("ana-changed@x.com")
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        original <- userIdOf(stand, Email.unsafe("ana@x.com"))
        _ <- stand.forgot("ana@x.com") *> stand.deliverMail
        token = stand.mailedToken
        _ <- changeEmail(stand, original, changedEmail)
        _ <- stand.register("ana@x.com", "successor-password")
        successor <- userIdOf(stand, Email.unsafe("ana@x.com"))
        originalBefore <- passwordHashOfStored(stand, original)
        successorBefore <- passwordHashOfStored(stand, successor)
        headBefore <- stand.eventLogHead
        response <- stand.reset(token, "hijacked-password")
        code <- errorCodeOf(response)
        headAfter <- stand.eventLogHead
        locked <- resetCommandOutcome(
          stand,
          ResetPasswordCommand(EmailProofToken(token), freshPasswordHash("hijacked-password")),
          "stale-reset"
        )
        originalAfter <- passwordHashOfStored(stand, original)
        successorAfter <- passwordHashOfStored(stand, successor)
        _ <- stand.forgot(changedEmail.value) *> stand.deliverMail
        fresh <- stand.reset(stand.mailedToken, "fresh-password")
        originalLogin <- stand.login(changedEmail.value, "fresh-password")
        successorLogin <- stand.login("ana@x.com", "successor-password")
      yield
        assertEquals(response.status, Status.BadRequest)
        assertEquals(code, Some("RESET_LINK_USED"))
        assertEquals(headAfter, headBefore)
        assertEquals(rejectedLinkError(locked), Some(ResetLinkError.Used))
        assertEquals(originalAfter, originalBefore)
        assertEquals(successorAfter, successorBefore)
        assertEquals(stand.sender.sent.map(_.to.value), List("ana@x.com", changedEmail.value))
        assertEquals(fresh.status, Status.Ok)
        assertEquals(originalLogin.status, Status.Ok)
        assertEquals(successorLogin.status, Status.Ok)
    }

  test("queued reset delivery skips a stale recipient and a fresh request reaches the User"):
    val changedEmail = Email.unsafe("ana-changed@x.com")
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        original <- userIdOf(stand, Email.unsafe("ana@x.com"))
        _ <- stand.forgot("ana@x.com")
        _ <- changeEmail(stand, original, changedEmail)
        _ <- stand.register("ana@x.com", "successor-password")
        _ <- stand.deliverMail
        staleDeliveries = stand.sender.sent
        _ <- stand.forgot(changedEmail.value) *> stand.deliverMail
        reset <- stand.reset(stand.mailedToken, "fresh-password")
        originalLogin <- stand.login(changedEmail.value, "fresh-password")
        successorLogin <- stand.login("ana@x.com", "successor-password")
      yield
        assertEquals(staleDeliveries, Nil)
        assertEquals(stand.sender.sent.map(_.to.value), List(changedEmail.value))
        assertEquals(reset.status, Status.Ok)
        assertEquals(originalLogin.status, Status.Ok)
        assertEquals(successorLogin.status, Status.Ok)
    }

  test("the reset command refuses a spent link inside the writer"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        ana <- userIdOf(stand, Email.unsafe("ana@x.com"))
        oldHash <- passwordHashOfStored(stand, ana)
        token = PasswordResetToken.sign(
          ana,
          Email.unsafe("ana@x.com"),
          stand.clock.currentInstant.plus(PasswordResetSettings.LinkLifetime),
          PasswordResetCredentialState.WithPassword(oldHash),
          stand.linkKey
        )
        command = ResetPasswordCommand(token, freshPasswordHash("new-password"))
        first <- resetCommandOutcome(stand, command, "reset-1")
        second <- resetCommandOutcome(stand, command, "reset-2")
      yield
        assert(first.isRight, first.toString)
        assertEquals(rejectedLinkError(second), Some(ResetLinkError.Used))
    }

  test("a reset token is redacted from the persisted command"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        ana <- userIdOf(stand, Email.unsafe("ana@x.com"))
        oldHash <- passwordHashOfStored(stand, ana)
        token = PasswordResetToken.sign(
          ana,
          Email.unsafe("ana@x.com"),
          stand.clock.currentInstant.plus(PasswordResetSettings.LinkLifetime),
          PasswordResetCredentialState.WithPassword(oldHash),
          stand.linkKey
        )
        outcome <- resetCommandOutcome(
          stand,
          ResetPasswordCommand(token, freshPasswordHash("new-password")),
          "reset-redaction"
        )
      yield
        val events = outcome.getOrElse(fail(outcome.toString))
        val stored = events
          .collectFirst { case invoked: Event.CommandInvoked => invoked.args }
          .getOrElse(fail("no CommandInvoked"))
        val placeholder = stored.get("token").flatMap(_.asString).getOrElse(fail("no token"))
        assert(placeholder.startsWith("<redacted:"), placeholder)
        assert(!stored.values.exists(_.noSpaces.contains(token.value)))
    }

  test("the reset command refuses an expired link inside the writer"):
    stand().use { stand =>
      for
        _ <- stand.register("ana@x.com", "old-password")
        ana <- userIdOf(stand, Email.unsafe("ana@x.com"))
        oldHash <- passwordHashOfStored(stand, ana)
        token = PasswordResetToken.sign(
          ana,
          Email.unsafe("ana@x.com"),
          stand.clock.currentInstant.plus(PasswordResetSettings.LinkLifetime),
          PasswordResetCredentialState.WithPassword(oldHash),
          stand.linkKey
        )
        _ = stand.clock.advanceBy(PasswordResetSettings.LinkLifetime.toSeconds.seconds + 1.second)
        outcome <- resetCommandOutcome(
          stand,
          ResetPasswordCommand(token, freshPasswordHash("late-password")),
          "reset-late"
        )
      yield assertEquals(rejectedLinkError(outcome), Some(ResetLinkError.Expired))
    }

  test("the reset command refuses a forged token inside the writer"):
    stand().use { stand =>
      for outcome <- resetCommandOutcome(
          stand,
          ResetPasswordCommand(EmailProofToken("forged"), freshPasswordHash("hijacked")),
          "reset-forged"
        )
      yield assertEquals(rejectedLinkError(outcome), Some(ResetLinkError.Invalid))
    }
