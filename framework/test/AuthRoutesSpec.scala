package marcel.test

import java.time.Instant

import cats.effect.{IO, Ref, Resource}
import cats.effect.testkit.TestControl
import cats.syntax.traverse.*
import fs2.io.file.{Files, Path as Fs2Path}
import io.circe.{Codec, Encoder, Json}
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
import marcel.server.*
import marcel.values.*
import marcel.appaccess.{DeclaredAccess, ManagedPeople, SignedInAccess}
import marcel.auth.{
  AuthConfig,
  AuthMiddleware,
  AuthPageAsset,
  AuthRoutes,
  BrokerConfig,
  JwtCodec,
  LoginMethod,
  PageTextContext,
  PasswordResets,
  InvitationAcceptance
}
import marcel.i18n.{I18nCatalogs, Locale, Locales}
import marcel.effects.{Clock, CommandPortRegistry}
import app.ScopeFixtures.{OrganizerScope, ThingsScope}
import munit.{AnyFixture, CatsEffectSuite}
import org.jsoup.Jsoup
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*

import java.nio.file.{Files as JFiles, Path as JPath}
import scala.concurrent.duration.*

class AuthRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 15.seconds

  private final class StandScope(releases: Ref[IO, List[IO[Unit]]]):
    def allocate[A](resource: Resource[IO, A]): IO[A] =
      IO.uncancelable(_ =>
        resource.allocated.flatMap((value, release) => releases.update(release :: _).as(value))
      )

  private def releaseAll(releases: List[IO[Unit]]): IO[Unit] =
    releases
      .traverse(_.attempt)
      .flatMap(outcomes =>
        outcomes.collectFirst { case Left(error) => error }.fold(IO.unit)(IO.raiseError)
      )

  private val standScope = ResourceTestLocalFixture(
    "stand-scope",
    Resource
      .make(Ref.of[IO, List[IO[Unit]]](Nil))(_.get.flatMap(releaseAll))
      .map(new StandScope(_))
  )

  override def munitFixtures: Seq[AnyFixture[?]] = List(standScope)

  case class EmptySchema()

  case class PingArgs() derives Codec.AsObject
  object PingSpec extends CommandSpec[Any, Unit, PingArgs, User]:
    override val name: CommandName = CommandName("ping")
    def access: AccessRule[Any, Unit, PingArgs, User] = AccessRule.authenticated[Any, PingArgs]
    def validate(args: PingArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: PingArgs, db: TypedDb[Any]): List[EventDraft] = Nil
  val pingHandler: CommandHandler[Any, Unit, Unit, PingArgs, User] =
    new CommandHandler[Any, Unit, Unit, PingArgs, User](PingSpec):
      def handle(args: PingArgs, actor: User, ports: Unit)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] = Right(Nil)

  private val tempDatabaseFile: Resource[IO, JPath] =
    Resource.make(IO.blocking(JFiles.createTempFile("auth-routes-spec-", ".db")))(path =>
      IO.blocking(JFiles.deleteIfExists(path)).void
    )

  private def tempWebDirectory(webFiles: Map[String, String]): Resource[IO, JPath] =
    Resource
      .make(IO.blocking(JFiles.createTempDirectory("auth-routes-web-")))(directory =>
        Files[IO].deleteRecursively(Fs2Path.fromNioPath(directory))
      )
      .evalTap(directory =>
        IO.blocking(
          webFiles.foreach((name, body) => JFiles.writeString(directory.resolve(name), body))
        )
      )

  private def freshOpts[AuthContext](
      readPolicy: ReadPolicy.Aux[Any, AuthContext],
      authContextEncoder: Encoder[AuthContext],
      allowPublicRegistration: Boolean,
      bootstrapToken: Option[String],
      scopeRegistry: ScopeRegistry[Any],
      handlers: List[CommandHandler[?, AuthContext, Unit, ?, ?]],
      enabledLoginMethods: Set[LoginMethod],
      broker: Option[BrokerConfig],
      firstAdminScopes: Option[PermissionScopes],
      migrations: List[Migration[?]]
  ): Resource[IO, RuntimeOptions[AuthContext, Unit, Unit]] =
    tempDatabaseFile.map { p =>
      val secret = new Array[Byte](64)
      new java.security.SecureRandom().nextBytes(secret)
      RuntimeOptions[AuthContext, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = readPolicy,
        authContextEncoder = authContextEncoder,
        dbPath = p,
        entities = marcel.entity.Schema.entitiesOf[EmptySchema],
        ports = (),
        handlers = handlers,
        scopeRegistry = scopeRegistry,
        authConfig = AuthConfig(
          secret = secret,
          allowPublicRegistration = allowPublicRegistration,
          bootstrapToken = bootstrapToken,
          enabledLoginMethods = enabledLoginMethods,
          broker = broker
        ),
        firstAdminScopes = firstAdminScopes,
        access =
          if allowPublicRegistration then AppAccessFixtures.openSignUpAccess
          else DeclaredAccess.inviteOnly,
        migrations = migrations
      )
    }

  private def stand(
      allowPublicRegistration: Boolean,
      bootstrapToken: Option[String] = None,
      scopeRegistry: ScopeRegistry[Any] = ScopeRegistry.empty,
      handlers: List[CommandHandler[?, Unit, Unit, ?, ?]] = Nil,
      enabledLoginMethods: Set[LoginMethod] = Set(LoginMethod.EmailPassword),
      broker: Option[BrokerConfig] = None,
      firstAdminScopes: Option[PermissionScopes] = None,
      migrations: List[Migration[?]] = Nil,
      i18n: I18nCatalogs = I18nCatalogs.empty(Locales.frameworkDefault),
      webFiles: Map[String, String] = Map.empty,
      appName: Option[String] = None
  ): IO[(HttpApp[IO], Array[Byte])] =
    standWith(
      ReadPolicy.denyAll,
      Encoder.encodeUnit,
      allowPublicRegistration,
      bootstrapToken,
      scopeRegistry,
      handlers,
      enabledLoginMethods,
      broker,
      firstAdminScopes,
      migrations,
      i18n,
      webFiles,
      appName
    )

  private def standWith[AuthContext](
      readPolicy: ReadPolicy.Aux[Any, AuthContext],
      authContextEncoder: Encoder[AuthContext],
      allowPublicRegistration: Boolean,
      bootstrapToken: Option[String],
      scopeRegistry: ScopeRegistry[Any],
      handlers: List[CommandHandler[?, AuthContext, Unit, ?, ?]],
      enabledLoginMethods: Set[LoginMethod],
      broker: Option[BrokerConfig],
      firstAdminScopes: Option[PermissionScopes],
      migrations: List[Migration[?]],
      i18n: I18nCatalogs,
      webFiles: Map[String, String],
      appName: Option[String] = None
  ): IO[(HttpApp[IO], Array[Byte])] =
    standScope().allocate(
      for
        opts <- freshOpts(
          readPolicy,
          authContextEncoder,
          allowPublicRegistration,
          bootstrapToken,
          scopeRegistry,
          handlers,
          enabledLoginMethods,
          broker,
          firstAdminScopes,
          migrations
        )
        runtime <- Runtime.create(opts.copy(name = appName))
        webDir <- tempWebDirectory(webFiles)
        failureBudget <- Resource.eval(PasswordLoginFailureBudgetLimiter.create)
        passwordResets <- Resource.eval(PasswordResets.create(runtime, opts))
        app = AuthMiddleware(opts.authConfig, runtime.currentDb)(
          AuthRoutes.routes(
            runtime,
            opts.authConfig,
            Fs2Path.fromNioPath(webDir),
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
            ManagedPeople.create(runtime, opts),
            i18n
          )
        ).orNotFound
      yield (app, opts.authConfig.secret)
    )

  /** The framework's own catalogs, no app overlay — enough to serve the auth surface in pt-BR. */
  private def frameworkCatalogs: IO[I18nCatalogs] =
    IO(JFiles.createTempDirectory("auth-routes-i18n-")).flatMap(dir =>
      I18nCatalogs
        .load(dir, Locales.frameworkDefault)
        .flatMap {
          case Right(catalogs) => IO.pure(catalogs)
          case Left(error) => IO.raiseError(new RuntimeException(error.render))
        }
    )

  private def bootstrapRequest(token: String, email: String, password: String): Request[IO] =
    Request[IO](Method.POST, uri"/__marcel/auth/bootstrap").withEntity(
      Json.obj("token" -> token.asJson, "email" -> email.asJson, "password" -> password.asJson)
    )

  /** Passwordless (shell-admin) bootstrap — the social-first-admin mode. */
  private def bootstrapShellRequest(token: String, email: String): Request[IO] =
    Request[IO](Method.POST, uri"/__marcel/auth/bootstrap").withEntity(
      Json.obj("token" -> token.asJson, "email" -> email.asJson)
    )

  private val testBroker: BrokerConfig = AuthTestSupport.broker

  private def loginRequest(email: String, password: String): Request[IO] =
    Request[IO](Method.POST, uri"/__marcel/auth/login")
      .withEntity(Json.obj("email" -> email.asJson, "password" -> password.asJson))

  private def registerRequest(email: String, password: String): Request[IO] =
    Request[IO](Method.POST, uri"/__marcel/auth/register")
      .withEntity(Json.obj("email" -> email.asJson, "password" -> password.asJson))

  private def withBearer(req: Request[IO], token: String): Request[IO] =
    req.withHeaders(
      req.headers.put(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
    )

  /** The skeleton's `AppAccess.AuthContext` shape: the actor `User` embedded whole, so whatever
    * `User` carries reaches the browser under `authContext.actor`.
    */
  case class SkeletonAuthContext(actor: Option[User]) derives MarcelCodec

  private val skeletonReadPolicy: ReadPolicy.Aux[Any, SkeletonAuthContext] =
    new ReadPolicy[Any]:
      type AuthContext = SkeletonAuthContext
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): SkeletonAuthContext =
        SkeletonAuthContext(actor)
      def rules: ReadRules[Any, SkeletonAuthContext] =
        ReadRules.unsafePartial[Any, SkeletonAuthContext]()

  private val secretFieldNames: Set[String] = Set("hashedPassword", "externalIdentities")

  private def secretKeysIn(json: Json): Set[String] =
    json.fold(
      jsonNull = Set.empty,
      jsonBoolean = _ => Set.empty,
      jsonNumber = _ => Set.empty,
      jsonString = _ => Set.empty,
      jsonArray = _.iterator.flatMap(secretKeysIn).toSet,
      jsonObject = _.toIterable.iterator
        .flatMap { (key, value) =>
          secretFieldNames.filter(_ == key) ++ secretKeysIn(value)
        }
        .toSet
    )

  test(
    "register, login and /__marcel/auth/me carry no hashedPassword or externalIdentities anywhere, even " +
      "when the app's AuthContext embeds the actor"
  ):
    for
      (app, _) <- standWith(
        skeletonReadPolicy,
        summon[Encoder[SkeletonAuthContext]],
        allowPublicRegistration = true,
        bootstrapToken = None,
        scopeRegistry = ScopeRegistry.empty,
        handlers = Nil,
        enabledLoginMethods = Set(LoginMethod.EmailPassword),
        broker = None,
        firstAdminScopes = None,
        migrations = Nil,
        i18n = I18nCatalogs.empty(Locales.frameworkDefault),
        webFiles = Map.empty
      )
      registered <- app.run(registerRequest("leak@x.com", "hunter2hunter2"))
      registeredJson <- registered.as[Json]
      loggedIn <- app.run(loginRequest("leak@x.com", "hunter2hunter2"))
      loggedInJson <- loggedIn.as[Json]
      token <- IO.fromEither(loggedInJson.hcursor.downField("token").as[String])
      me <- app.run(withBearer(Request[IO](Method.GET, uri"/__marcel/auth/me"), token))
      meJson <- me.as[Json]
    yield
      assertEquals(registered.status, Status.Ok, s"register: $registeredJson")
      assertEquals(loggedIn.status, Status.Ok, s"login: $loggedInJson")
      assertEquals(me.status, Status.Ok, s"me: $meJson")
      assertEquals(
        meJson.hcursor.downField("authContext").downField("actor").downField("email").as[String],
        Right("leak@x.com"),
        s"the fixture must embed the actor in authContext, got: $meJson"
      )
      List("register" -> registeredJson, "login" -> loggedInJson, "me" -> meJson).foreach {
        (surface, json) =>
          assertEquals(secretKeysIn(json), Set.empty[String], s"$surface response leaks: $json")
      }

  // /auth/register

  test(
    "POST /__marcel/auth/register returns 403 REGISTRATION_CLOSED when allowPublicRegistration=false"
  ):
    for
      (app, _) <- stand(allowPublicRegistration = false)
      resp <- app.run(registerRequest("alice@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("REGISTRATION_CLOSED")
      )

  test("POST /__marcel/auth/register returns 200 + token + user when open"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(registerRequest("alice@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("user").downField("email").as[String].toOption,
        Some("alice@x.com")
      )
      val token = json.hcursor.downField("token").as[String].toOption
      assert(token.exists(_.nonEmpty), s"missing token in response: $json")

  test("an endpoint answers also when its path is percent-encoded or starts with two slashes"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      encoded <- app.run(
        registerRequest("alice@x.com", "hunter2hunter2")
          .withUri(uri"/__marcel/%61uth/register")
      )
      twoSlashes <- app.run(
        Request[IO](
          uri = Uri(path = Uri.Path.unsafeFromString("//__marcel/auth/bootstrap-status"))
        )
      )
    yield
      assertEquals(encoded.status, Status.Ok)
      assertEquals(twoSlashes.status, Status.Ok)

  test("POST /__marcel/auth/register with short password returns 422 PASSWORD_TOO_SHORT"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(registerRequest("alice@x.com", "short"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("PASSWORD_TOO_SHORT"))
      // The minimum is substituted from the one constant that defines it, never typed into the
      // sentence twice.
      assertEquals(
        json.hcursor.downField("message").as[String].toOption,
        Some("Password must be at least 8 characters")
      )

  test("POST /__marcel/auth/register renders PASSWORD_TOO_SHORT in the app's language"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(allowPublicRegistration = true, i18n = catalogs)
      resp <- app.run(registerRequest("alice@x.com", "short"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("PASSWORD_TOO_SHORT"))
      assertEquals(
        json.hcursor.downField("message").as[String].toOption,
        Some("A senha precisa ter pelo menos 8 caracteres")
      )

  private def refusalTexts(json: Json): List[String] =
    json.hcursor
      .downField("errors")
      .as[List[Json]]
      .toOption
      .toList
      .flatten
      .flatMap(_.hcursor.get[String]("text").toOption)

  test("a refused registration renders each error's text in the app's language"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(allowPublicRegistration = true, i18n = catalogs)
      _ <- app.run(registerRequest("dup@x.com", "hunter2hunter2"))
      resp <- app.run(registerRequest("dup@x.com", "anothergoodone"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(refusalTexts(json), List("Esse e-mail já está cadastrado."))

  test("a closed-registration OAuth refusal renders its text in the app's language"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(
        allowPublicRegistration = false,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker),
        i18n = catalogs
      )
      assertion = AuthTestSupport.brokerAssertion("google", "g-1", "newcomer@x.com")
      resp <- app.run(oauthCompleteRequest(assertion))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(refusalTexts(json), List("O cadastro público está fechado."))

  test("a repeated bootstrap renders its refusal text in the app's language"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler),
        i18n = catalogs
      )
      _ <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2"))
      resp <- app.run(bootstrapRequest("tok-secret", "other@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(
        refusalTexts(json),
        List(
          "O primeiro administrador já existe; o bootstrap só funciona com a tabela de usuários vazia."
        )
      )

  test("POST /__marcel/auth/register with malformed email returns 400 (body decoder rejects)"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(registerRequest("not-an-email", "hunter2hunter2"))
    yield assertEquals(resp.status, Status.BadRequest)

  test("POST /__marcel/auth/register normalizes email casing (uppercase becomes lowercase)"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(registerRequest("MixedCase@X.COM", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("user").downField("email").as[String].toOption,
        Some("mixedcase@x.com")
      )

  test("POST /__marcel/auth/login with malformed email returns 400 (body decoder rejects)"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(loginRequest("not-an-email", "hunter2hunter2"))
    yield assertEquals(resp.status, Status.BadRequest)

  test("POST /__marcel/auth/login refuses a body nested beyond the level limit with 400"):
    val nested =
      (1 to RequestJson.MaxLevels).foldLeft(Json.obj())((inner, _) => Json.obj("extra" -> inner))
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(
        Request[IO](Method.POST, uri"/__marcel/auth/login").withEntity(
          Json.obj(
            "email" -> "user@x.com".asJson,
            "password" -> "hunter2hunter2".asJson,
            "extra" -> nested
          )
        )
      )
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.BadRequest)
      assertEquals(
        json,
        Json.obj(
          "error" -> "INVALID_REQUEST_BODY".asJson,
          "message" -> "Malformed message body: Invalid JSON".asJson
        )
      )

  test("POST /__marcel/auth/register with duplicate email returns 422 UNIQUENESS_VIOLATION"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      _ <- app.run(registerRequest("dup@x.com", "hunter2hunter2"))
      resp <- app.run(registerRequest("dup@x.com", "anothergoodone"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      val codes = json.hcursor
        .downField("errors")
        .as[Vector[Json]]
        .toOption
        .getOrElse(Vector.empty)
        .flatMap(_.hcursor.downField("code").as[String].toOption)
      assert(codes.contains("UNIQUENESS_VIOLATION"), s"expected UNIQUENESS_VIOLATION, got $codes")

  // /auth/login

  test("POST /__marcel/auth/login with valid credentials returns 200 + token + user"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      _ <- app.run(registerRequest("bob@x.com", "hunter2hunter2"))
      resp <- app.run(loginRequest("bob@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("user").downField("email").as[String].toOption,
        Some("bob@x.com")
      )
      val token = json.hcursor.downField("token").as[String].toOption
      assert(token.exists(_.nonEmpty), s"missing token in response: $json")

  test("POST /__marcel/auth/login with wrong password returns 401 INVALID_CREDENTIALS"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      _ <- app.run(registerRequest("bob@x.com", "hunter2hunter2"))
      resp <- app.run(loginRequest("bob@x.com", "wrongpassword"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("INVALID_CREDENTIALS"))

  test(
    "POST /__marcel/auth/login with unknown email returns 401 INVALID_CREDENTIALS (not USER_NOT_FOUND)"
  ):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(loginRequest("ghost@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      // Generic code prevents user enumeration: "wrong password" and "no such user" must look identical.
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("INVALID_CREDENTIALS"))

  // /auth/login under a failure budget (AGQ-052)

  /** `count` wrong passwords in a row against one account, keeping the last answer. */
  private def wrongPasswords(app: HttpApp[IO], count: Int): IO[Response[IO]] =
    (1 to count).toList.foldLeft(IO.pure(Response[IO](Status.Ok)))((previous, _) =>
      previous *> app.run(loginRequest("bob@x.com", "wrongpassword"))
    )

  test("wrong passwords past the account allowance cost time, and never lock the owner out"):
    // Seven: five fit the per-account allowance, the rest are slowed.
    for
      (app, _) <- stand(allowPublicRegistration = true)
      _ <- app.run(registerRequest("bob@x.com", "hunter2hunter2"))
      ((elapsed, denied), owner) <- TestControl.executeEmbed(
        wrongPasswords(app, 7).timed.product(app.run(loginRequest("bob@x.com", "hunter2hunter2")))
      )
      json <- denied.as[Json]
    yield
      assertEquals(denied.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("INVALID_CREDENTIALS"))
      assert(
        elapsed >= PasswordLoginFailureBudget.perAccountSlowdown,
        s"expected pushback, took only $elapsed"
      )
      assertEquals(owner.status, Status.Ok)

  test("a successful login clears the account's budget, so the owner is not left slowed"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      _ <- app.run(registerRequest("bob@x.com", "hunter2hunter2"))
      // One TestControl run: the budget's buckets must age on one virtual clock.
      (elapsed, resp) <- TestControl.executeEmbed(
        wrongPasswords(app, 7) *>
          app.run(loginRequest("bob@x.com", "hunter2hunter2")) *>
          app.run(loginRequest("bob@x.com", "hunter2hunter2")).timed
      )
    yield
      assertEquals(resp.status, Status.Ok)
      assert(
        elapsed < PasswordLoginFailureBudget.perAccountSlowdown,
        s"the owner is still being slowed ($elapsed)"
      )

  // Session cookie (httpOnly marcel-jwt) + logout

  private def sessionCookieOf(resp: Response[IO]): Option[ResponseCookie] =
    resp.cookies.find(_.name == AuthMiddleware.SessionCookieName)

  test(
    "POST /__marcel/auth/login sets an httpOnly, SameSite=Lax marcel-jwt cookie carrying the JWT"
  ):
    for
      (app, secret) <- stand(allowPublicRegistration = true)
      _ <- app.run(registerRequest("bob@x.com", "hunter2hunter2"))
      resp <- app.run(loginRequest("bob@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      val bodyToken = json.hcursor.downField("token").as[String].getOrElse(fail("no token in body"))
      val cookie = sessionCookieOf(resp).getOrElse(fail(s"no marcel-jwt cookie: ${resp.cookies}"))
      assert(cookie.httpOnly, "session cookie must be httpOnly so XSS can't read the token")
      assertEquals(cookie.sameSite, Some(SameSite.Lax))
      assertEquals(cookie.path, Some("/"))
      assertEquals(cookie.content, bodyToken, "cookie token must match the body token")
      assert(JwtCodec.verify(secret, cookie.content).isRight, "cookie must carry a valid app JWT")

  test("POST /__marcel/auth/register also sets the httpOnly session cookie"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(registerRequest("carol@x.com", "hunter2hunter2"))
    yield assert(
      sessionCookieOf(resp).exists(_.httpOnly),
      s"register must set an httpOnly cookie: ${resp.cookies}"
    )

  test("the marcel-jwt cookie alone authenticates /__marcel/auth/me (no Authorization header)"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      regResp <- app.run(registerRequest("dave@x.com", "hunter2hunter2"))
      cookie = sessionCookieOf(regResp).getOrElse(fail("no cookie after register"))
      meReq = Request[IO](Method.GET, uri"/__marcel/auth/me").addCookie(cookie.name, cookie.content)
      meResp <- app.run(meReq)
      json <- meResp.as[Json]
    yield
      assertEquals(meResp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("user").downField("email").as[String].toOption,
        Some("dave@x.com")
      )

  test("POST /__marcel/auth/logout WITH the session cookie clears it (empty value, Max-Age=0)"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      regResp <- app.run(registerRequest("erin@x.com", "hunter2hunter2"))
      cookie0 = sessionCookieOf(regResp).getOrElse(fail("no cookie after register"))
      resp <- app.run(
        Request[IO](Method.POST, uri"/__marcel/auth/logout")
          .addCookie(cookie0.name, cookie0.content)
      )
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.hcursor.downField("ok").as[Boolean].toOption, Some(true))
      val cookie = sessionCookieOf(resp).getOrElse(
        fail(s"logout must emit a clearing cookie: ${resp.cookies}")
      )
      assertEquals(cookie.content, "")
      assertEquals(cookie.maxAge, Some(0L))
      assert(cookie.httpOnly)

  test(
    "POST /__marcel/auth/logout WITHOUT a cookie emits no Set-Cookie (CSRF-forced-logout guard)"
  ):
    // A cross-site auto-submitted POST is stripped of the cookie by SameSite=Lax; if logout still
    // emitted a clearing Set-Cookie it could force-log-out a victim. No cookie in → none out.
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(Request[IO](Method.POST, uri"/__marcel/auth/logout"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.hcursor.downField("ok").as[Boolean].toOption, Some(true))
      assertEquals(sessionCookieOf(resp), None, s"must not emit a clearing cookie: ${resp.cookies}")

  test("GET /__marcel/auth/me without token returns 401 REQUIRES_LOGIN"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/me"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("REQUIRES_LOGIN"))

  test("GET /__marcel/auth/me with valid token returns 200 + user"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      regResp <- app.run(registerRequest("carol@x.com", "hunter2hunter2"))
      regJson <- regResp.as[Json]
      token = regJson.hcursor
        .downField("token")
        .as[String]
        .getOrElse(fail("no token after register"))
      resp <- app.run(withBearer(Request[IO](Method.GET, uri"/__marcel/auth/me"), token))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      val user = json.hcursor.downField("user")
      assertEquals(user.downField("email").as[String].toOption, Some("carol@x.com"))
      assertEquals(user.downField("isActive").as[Boolean].toOption, Some(true))
      // The auth context is the readPolicy-computed value encoded by `authContextEncoder` —
      // `Encoder.encodeUnit` here, which serializes to an empty object.
      assertEquals(json.hcursor.downField("authContext").focus, Some(Json.obj()))

  test("POST /__marcel/auth/change-password without token returns 401 REQUIRES_LOGIN"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      req = Request[IO](Method.POST, uri"/__marcel/auth/change-password").withEntity(
        Json.obj(
          "currentPassword" -> "hunter2hunter2".asJson,
          "newPassword" -> "newpassword12".asJson
        )
      )
      resp <- app.run(req)
    yield assertEquals(resp.status, Status.Unauthorized)

  test(
    "POST /__marcel/auth/change-password with wrong currentPassword returns 401 INVALID_CREDENTIALS"
  ):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      regResp <- app.run(registerRequest("dave@x.com", "originalpw"))
      regJson <- regResp.as[Json]
      token = regJson.hcursor.downField("token").as[String].getOrElse(fail("no token"))
      req = withBearer(
        Request[IO](Method.POST, uri"/__marcel/auth/change-password").withEntity(
          Json.obj(
            "currentPassword" -> "wrongoldpw".asJson,
            "newPassword" -> "newpassword12".asJson
          )
        ),
        token
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("INVALID_CREDENTIALS"))

  test(
    "POST /__marcel/auth/change-password with too-short newPassword returns 422 PASSWORD_TOO_SHORT"
  ):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      regResp <- app.run(registerRequest("eve@x.com", "originalpw"))
      regJson <- regResp.as[Json]
      token = regJson.hcursor.downField("token").as[String].getOrElse(fail("no token"))
      req = withBearer(
        Request[IO](Method.POST, uri"/__marcel/auth/change-password").withEntity(
          Json.obj(
            "currentPassword" -> "originalpw".asJson,
            "newPassword" -> "short".asJson
          )
        ),
        token
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("PASSWORD_TOO_SHORT"))
      // Same code, its own sentence: this one is about the NEW password.
      assertEquals(
        json.hcursor.downField("message").as[String].toOption,
        Some("The new password must be at least 8 characters")
      )

  test(
    "POST /__marcel/auth/change-password with valid creds rotates the password (old fails, new works)"
  ):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      regResp <- app.run(registerRequest("frank@x.com", "originalpw1"))
      regJson <- regResp.as[Json]
      token = regJson.hcursor.downField("token").as[String].getOrElse(fail("no token"))
      changeReq = withBearer(
        Request[IO](Method.POST, uri"/__marcel/auth/change-password").withEntity(
          Json.obj(
            "currentPassword" -> "originalpw1".asJson,
            "newPassword" -> "newpassword12".asJson
          )
        ),
        token
      )
      changeResp <- app.run(changeReq)
      _ = assertEquals(changeResp.status, Status.Ok)
      // Old password no longer works.
      oldLoginResp <- app.run(loginRequest("frank@x.com", "originalpw1"))
      // New password works.
      newLoginResp <- app.run(loginRequest("frank@x.com", "newpassword12"))
    yield
      assertEquals(oldLoginResp.status, Status.Unauthorized)
      assertEquals(newLoginResp.status, Status.Ok)

  // GET /auth/login + /auth/register HTML pages

  // Plain-text decoder for the HTML page tests — `circeEntityDecoder` (in scope at the file top
  // for the JSON tests) shadows the default String decoder, so we summon the text one explicitly.
  private given htmlDecoder: EntityDecoder[IO, String] = EntityDecoder.text[IO]

  test("GET /auth/login returns the bundled HTML page (classpath fallback)"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(Request[IO](Method.GET, uri"/auth/login"))
      body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assert(
        body.contains("<form"),
        s"expected an HTML form in the login page, got: ${body.take(200)}"
      )

  test("the bundled page is served with its placeholders substituted, never raw"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(Request[IO](Method.GET, uri"/auth/login"))
      body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assert(!body.contains("{{t:"), s"an unsubstituted marker reached the browser: $body")
      // No catalog: the English source of every placeholder is what the page shows.
      assert(body.contains("<h1>Sign in</h1>"), body)
      assert(body.contains("Sign in to continue"), body)

  test("the bundled page is served in the app's language, lang attribute included"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(allowPublicRegistration = true, i18n = catalogs)
      resp <- app.run(Request[IO](Method.GET, uri"/auth/login"))
      body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assert(body.contains("<h1>Entrar</h1>"), body)
      assert(body.contains("Entre para continuar"), body)
      assert(body.contains("<html lang=\"pt-BR\">"), body)
      assert(!body.contains("{{t:"), body)

  test("the app name is escaped and visible before the login configuration loads"):
    val appName = "Clara & <script>alert(\"x\")</script> 'Agenda' {{copy:framework.signIn}}"
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(
        allowPublicRegistration = true,
        i18n = catalogs,
        appName = Some(appName)
      )
      resp <- app.run(Request[IO](Method.GET, uri"/auth/login"))
      body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      val page = Jsoup.parse(body)
      assertEquals(resp.status, Status.Ok)
      assertEquals(page.title(), appName)
      assertEquals(page.selectFirst("h1").text(), appName)
      assertEquals(page.selectFirst(".subtitle").text(), "Entre para continuar")
      assertEquals(page.select("script:not([src])").size(), 0)
      assert(!page.selectFirst("#config-loading").hasAttr("hidden"))
      assert(page.selectFirst("#f").hasAttr("hidden"))

  test("a custom login script keeps the bundled form visible and its loader hidden"):
    val stream = getClass.getClassLoader
      .getResourceAsStream("auth-login-before-loading/login.js")
    val customScript =
      try new String(stream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
      finally stream.close()
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        webFiles = Map("auth-login.js" -> customScript)
      )
      response <- app.run(Request[IO](Method.GET, uri"/auth/login"))
      body <- response.as[String](using IO.asyncForIO, htmlDecoder)
      scriptResponse <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/login.js"))
      servedScript <- scriptResponse.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      val page = Jsoup.parse(body)
      assertEquals(response.status, Status.Ok)
      assert(!page.selectFirst("#f").hasAttr("hidden"))
      assert(page.selectFirst("#config-loading").hasAttr("hidden"))
      assert(!servedScript.contains("{{copy:"))
      List("email", "google").foreach { method =>
        val result = LoginPageBrowser
          .runWith(body, servedScript)(
            Json.obj(
              "status" -> Json.fromInt(200),
              "body" -> Json.obj(
                "loginMethods" -> Json.arr(Json.fromString(method)),
                "canResetPassword" -> Json.True,
                "allowPublicRegistration" -> Json.True,
                "oauthStartUrl" -> Json.fromString("https://broker.test/oauth")
              )
            )
          )
          .last
        assertEquals(result.hcursor.get[Boolean]("isFormVisible"), Right(method == "email"))
        assertEquals(result.hcursor.get[Boolean]("hasSubmitHandler"), Right(true))
        assertEquals(
          result.hcursor.get[List[Json]]("social").map(_.size),
          Right(if method == "google" then 1 else 0)
        )
      }

  test("the page script goes through the same substitution"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(allowPublicRegistration = true, i18n = catalogs)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/login.js"))
      body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        resp.headers.get[headers.`Content-Type`].map(_.mediaType),
        Some(MediaType.application.`javascript`)
      )
      assert(!body.contains("{{t:"), s"an unsubstituted marker reached the browser: $body")
      assert(body.contains("Erro de rede"), s"expected translated copy in the script: $body")
      assert(body.contains("Continuar com o Google"), body)

  test("the people page and script are served in the app's language"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(allowPublicRegistration = true, i18n = catalogs)
      page <- app.run(Request[IO](Method.GET, uri"/auth/people"))
      script <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/people.js"))
      pageBody <- page.as[String](using IO.asyncForIO, htmlDecoder)
      scriptBody <- script.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assertEquals(page.status, Status.Ok)
      assertEquals(script.status, Status.Ok)
      assert(pageBody.contains("<h1>Pessoas</h1>"), pageBody)
      assert(pageBody.contains("<html lang=\"pt-BR\">"), pageBody)
      assert(scriptBody.contains("'Aguardando aprovação'"), scriptBody)
      assert(scriptBody.contains("'por {person}'"), scriptBody)
      assert(!scriptBody.contains("{{copy:"), scriptBody)

  test("an app-shadowed page wins over the bundled one and is substituted too"):
    for
      catalogs <- frameworkCatalogs
      (app, _) <- stand(
        allowPublicRegistration = true,
        i18n = catalogs,
        webFiles = Map(
          "auth-login.html" ->
            "<html lang=\"en\"><h1>{{copy:framework.signIn}}</h1></html>"
        )
      )
      resp <- app.run(Request[IO](Method.GET, uri"/auth/login"))
      body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "<html lang=\"pt-BR\"><h1>Entrar</h1></html>")

  test("a shadowed login page cannot break the bundled script's landing"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        webFiles = Map("auth-login.html" -> "<html><form id=\"login-form\"></form></html>")
      )
      page <- app.run(Request[IO](Method.GET, uri"/auth/login"))
      script <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/login.js"))
      landing <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/landing.js"))
      pageBody <- page.as[String](using IO.asyncForIO, htmlDecoder)
      scriptBody <- script.as[String](using IO.asyncForIO, htmlDecoder)
      landingBody <- landing.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assert(!pageBody.contains("landing.js"), pageBody)
      assert(!scriptBody.contains("marcelAuthLanding"), scriptBody)
      assert(scriptBody.contains("import('./landing.js')"), scriptBody)
      assert(landingBody.contains("export const landingUrl"), landingBody)

  test("GET /auth/register returns the bundled HTML page"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(Request[IO](Method.GET, uri"/auth/register"))
      body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assert(
        body.contains("<form"),
        s"expected an HTML form in the register page, got: ${body.take(200)}"
      )

  private def mediaTypeServedFor(asset: AuthPageAsset): MediaType = asset.context match
    case PageTextContext.Html => MediaType.text.html
    case PageTextContext.JavaScript => MediaType.application.`javascript`

  test("every auth page asset is served at its route with its context's media type"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      served <- AuthPageAsset.values.toList.traverse(asset =>
        app
          .run(Request[IO](Method.GET, Uri.unsafeFromString(asset.requestPath)))
          .map(resp =>
            (asset, resp.status, resp.headers.get[headers.`Content-Type`].map(_.mediaType))
          )
      )
    yield assertEquals(
      served,
      AuthPageAsset.values.toList.map(asset => (asset, Status.Ok, Some(mediaTypeServedFor(asset))))
    )

  private val translatedCopyByPasswordResetAsset = Map(
    AuthPageAsset.ForgotPasswordPage -> "Redefinir sua senha",
    AuthPageAsset.ResetPasswordPage -> "Escolha uma nova senha",
    AuthPageAsset.ForgotPasswordScript -> "Este app não permite redefinir a senha",
    AuthPageAsset.ResetPasswordScript -> "Esse link expirou"
  )

  translatedCopyByPasswordResetAsset.foreach { (asset, translatedCopy) =>
    test(s"GET ${asset.requestPath} serves the bundled file in the app's language"):
      for
        catalogs <- frameworkCatalogs
        (app, _) <- stand(allowPublicRegistration = true, i18n = catalogs)
        resp <- app.run(Request[IO](Method.GET, Uri.unsafeFromString(asset.requestPath)))
        body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
      yield
        assertEquals(resp.status, Status.Ok)
        assert(body.contains(translatedCopy), body)
        assert(!body.contains("{{copy:"), s"an unsubstituted marker reached the browser: $body")

    test(s"GET ${asset.requestPath} serves the app's ${asset.overrideFileName} instead"):
      for
        catalogs <- frameworkCatalogs
        (app, _) <- stand(
          allowPublicRegistration = true,
          i18n = catalogs,
          webFiles = Map(asset.overrideFileName -> "'{{copy:framework.forgotPassword}}'")
        )
        resp <- app.run(Request[IO](Method.GET, Uri.unsafeFromString(asset.requestPath)))
        body <- resp.as[String](using IO.asyncForIO, htmlDecoder)
      yield
        assertEquals(resp.status, Status.Ok)
        assertEquals(body, "'Esqueci minha senha'")
  }

  // External-token paths: tokens NOT issued by /auth/login

  test(
    "a hand-signed token for a non-existent user returns 401 REQUIRES_LOGIN on /__marcel/auth/me"
  ):
    for
      (app, secret) <- stand(allowPublicRegistration = true)
      ghostRef = RefTo[User]("019e2188-aaaa-7000-8000-stale0000")
      token = JwtCodec.sign(
        secret,
        ghostRef,
        Instant.now(),
        1.hour
      )
      resp <- app.run(withBearer(Request[IO](Method.GET, uri"/__marcel/auth/me"), token))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("REQUIRES_LOGIN"))

  test("a hand-signed token for a non-existent user returns 401 REQUIRES_LOGIN on change-password"):
    for
      (app, secret) <- stand(allowPublicRegistration = true)
      ghostRef = RefTo[User]("019e2188-aaaa-7000-8000-stale0000")
      token = JwtCodec.sign(
        secret,
        ghostRef,
        Instant.now(),
        1.hour
      )
      resp <- app.run(
        withBearer(
          Request[IO](Method.POST, uri"/__marcel/auth/change-password").withEntity(
            Json.obj(
              "currentPassword" -> "old-password".asJson,
              "newPassword" -> "new-password".asJson
            )
          ),
          token
        )
      )
      _ <- assertAuthError(resp, Status.Unauthorized, "REQUIRES_LOGIN")
    yield ()

  private def oauthCompleteRequest(assertion: String): Request[IO] =
    Request[IO](Method.POST, uri"/__marcel/auth/oauth/complete")
      .withEntity(Json.obj("assertion" -> assertion.asJson))

  private def assertAuthError(resp: Response[IO], status: Status, code: String): IO[Unit] =
    resp.as[Json].map { json =>
      assertEquals(resp.status, status)
      assertEquals(json, Json.obj("error" -> code.asJson))
    }

  test("POST /__marcel/auth/oauth/complete without a broker returns 403 BROKER_NOT_CONFIGURED"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(oauthCompleteRequest("irrelevant"))
      _ <- assertAuthError(resp, Status.Forbidden, "BROKER_NOT_CONFIGURED")
    yield ()

  test("POST /__marcel/auth/oauth/complete with a forged assertion returns 401 INVALID_ASSERTION"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      resp <- app.run(oauthCompleteRequest("not-a-jwt"))
      _ <- assertAuthError(resp, Status.Unauthorized, "INVALID_ASSERTION")
    yield ()

  test("POST /__marcel/auth/oauth/complete for a provider the app has not enabled returns 403"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      assertion = AuthTestSupport.brokerAssertion("github", "gh-1", "dev@x.com")
      resp <- app.run(oauthCompleteRequest(assertion))
      _ <- assertAuthError(resp, Status.Forbidden, "PROVIDER_NOT_ENABLED")
    yield ()

  test("POST /__marcel/auth/oauth/complete with an unparseable asserted email returns 401"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      assertion = AuthTestSupport.brokerAssertion("google", "g-1", "not-an-email")
      resp <- app.run(oauthCompleteRequest(assertion))
      _ <- assertAuthError(resp, Status.Unauthorized, "INVALID_ASSERTION")
    yield ()

  private object SeedDisabledGoogleAccount extends Migration[Any]:
    val date = java.time.LocalDate.of(2026, 10, 14)
    val slug = "seed_disabled_google_account"
    override def run(using
        db: TypedDb[Any],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      val disabled = User.create(NewUser(email = Email.unsafe("banned@x.com"), isActive = false))
      List(
        disabled.draft,
        UserCredential
          .create(
            NewUserCredential(
              disabled.entity.id,
              hashedPassword = None,
              externalIdentities = List(ExternalIdentity("google", "g-banned"))
            )
          )
          .draft
      )

  test("POST /__marcel/auth/oauth/complete signs a new Google user in with a cookie and a token"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      assertion = AuthTestSupport.brokerAssertion("google", "g-1", "new@x.com")
      resp <- app.run(oauthCompleteRequest(assertion))
      json <- resp.as[Json]
    yield
      val sessionCookie = resp.cookies.find(_.name == AuthMiddleware.SessionCookieName)
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("user").downField("email").as[String],
        Right("new@x.com")
      )
      assertEquals(json.hcursor.get[String]("token").toOption, sessionCookie.map(_.content))
      assertEquals(sessionCookie.map(_.httpOnly), Some(true))

  test("POST /__marcel/auth/oauth/complete for a disabled account returns 403 ACCOUNT_DISABLED"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker),
        migrations = List(SeedDisabledGoogleAccount)
      )
      assertion = AuthTestSupport.brokerAssertion("google", "g-banned", "banned@x.com")
      resp <- app.run(oauthCompleteRequest(assertion))
      _ <- assertAuthError(resp, Status.Forbidden, "ACCOUNT_DISABLED")
    yield assert(
      !resp.cookies.exists(_.name == AuthMiddleware.SessionCookieName),
      "a disabled account must not receive a session cookie"
    )

  private val bootstrapScopes: ScopeRegistry[Any] = summon[ScopeRegistry[ThingsScope]].erased

  test(
    "POST /__marcel/auth/bootstrap with the right token creates the first admin (200 + token + scopes)"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = bootstrapScopes,
        handlers = List(pingHandler)
      )
      resp <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("user").downField("email").as[String].toOption,
        Some("admin@x.com")
      )
      assert(
        json.hcursor.downField("token").as[String].toOption.exists(_.nonEmpty),
        s"missing token: $json"
      )
      // Superuser: granted marcel:admin PLUS every app-declared scope.
      val scopes = json.hcursor
        .downField("user")
        .downField("scopes")
        .downField("values")
        .as[Set[String]]
        .toOption
        .getOrElse(Set.empty)
      assert(scopes.contains("marcel:admin"), s"expected marcel:admin in $scopes")
      assert(scopes.contains("things:manage"), s"expected things:manage in $scopes")

  test("a signed-in bootstrap sets the login session cookie, Secure behind an https proxy"):
    def overHttps(request: Request[IO]): Request[IO] =
      request.putHeaders(Header.Raw(org.typelevel.ci.CIString("X-Forwarded-Proto"), "https"))
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      resp <- app.run(overHttps(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2")))
      json <- resp.as[Json]
      loginResp <- app.run(overHttps(loginRequest("admin@x.com", "hunter2hunter2")))
    yield
      val bodyToken = json.hcursor.downField("token").as[String].getOrElse(fail("no token in body"))
      val cookie = sessionCookieOf(resp).getOrElse(fail(s"no marcel-jwt cookie: ${resp.cookies}"))
      val loginCookie =
        sessionCookieOf(loginResp).getOrElse(fail(s"no login cookie: ${loginResp.cookies}"))
      assert(cookie.httpOnly && cookie.secure, s"cookie: $cookie")
      assertEquals(cookie.sameSite, Some(SameSite.Lax))
      assertEquals(cookie.path, Some("/"))
      assert(cookie.maxAge.exists(_ > 0L), s"cookie: $cookie")
      assertEquals(cookie.content, bodyToken)
      assertEquals(cookie.copy(content = ""), loginCookie.copy(content = ""))

  test("POST /__marcel/auth/bootstrap returns the floor 400 body for an unreadable body"):
    val floorBody = io.circe.parser
      .parse(JFiles.readString(java.nio.file.Path.of("contracts/floor/framework-app-served.json")))
      .flatMap(_.hcursor.downField("payloads").as[List[Json]])
      .toOption
      .flatMap(_.find(_.hcursor.get[String]("name").contains("INVALID_REQUEST_BODY")))
      .flatMap(_.hcursor.downField("body").focus)
      .getOrElse(fail("no INVALID_REQUEST_BODY floor payload"))
    def invalidBody(message: String): Json =
      Json.obj("error" -> "INVALID_REQUEST_BODY".asJson, "message" -> message.asJson)
    def rawBootstrapRequest(rawBody: String): Request[IO] =
      Request[IO](Method.POST, uri"/__marcel/auth/bootstrap")
        .withEntity(rawBody)(using EntityEncoder.stringEncoder[IO])
    val emptyObjectRequest = rawBootstrapRequest("{}")
    val expectedBodyByRequest: List[(Request[IO], Json)] = List(
      Request[IO](Method.POST, uri"/__marcel/auth/bootstrap").withEntity(Json.obj()) -> floorBody,
      emptyObjectRequest -> floorBody,
      emptyObjectRequest.removeHeader[headers.`Content-Type`] -> floorBody,
      rawBootstrapRequest("{") ->
        invalidBody("Malformed message body: Invalid JSON"),
      Request[IO](Method.POST, uri"/__marcel/auth/bootstrap") ->
        invalidBody("Malformed message body: Invalid JSON: empty body")
    )
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      responses <- expectedBodyByRequest.traverse((request, _) =>
        app.run(request).flatMap(resp => resp.as[Json].map(resp.status -> _))
      )
    yield expectedBodyByRequest.map(_._2).zip(responses).foreach { (expectedBody, response) =>
      assertEquals(response, Status.BadRequest -> expectedBody)
    }

  test("the bootstrapped admin can then log in with the chosen password"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      _ <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2"))
      loginResp <- app.run(loginRequest("admin@x.com", "hunter2hunter2"))
    yield assertEquals(loginResp.status, Status.Ok)

  test("POST /__marcel/auth/bootstrap with a wrong token returns 403 INVALID_BOOTSTRAP_TOKEN"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      resp <- app.run(bootstrapRequest("wrong-token", "admin@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("INVALID_BOOTSTRAP_TOKEN")
      )

  test(
    "POST /__marcel/auth/bootstrap with no token configured returns 403 BOOTSTRAP_NOT_CONFIGURED"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = None,
        handlers = List(pingHandler)
      )
      resp <- app.run(bootstrapRequest("anything", "admin@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("BOOTSTRAP_NOT_CONFIGURED")
      )

  test("POST /__marcel/auth/bootstrap a second time returns 422 ALREADY_BOOTSTRAPPED"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      first <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2"))
      _ = assertEquals(first.status, Status.Ok)
      second <- app.run(bootstrapRequest("tok-secret", "other@x.com", "hunter2hunter2"))
      json <- second.as[Json]
    yield
      assertEquals(second.status, Status.UnprocessableContent)
      val codes = json.hcursor
        .downField("errors")
        .as[Vector[Json]]
        .toOption
        .getOrElse(Vector.empty)
        .flatMap(_.hcursor.downField("code").as[String].toOption)
      assert(codes.contains("ALREADY_BOOTSTRAPPED"), s"expected ALREADY_BOOTSTRAPPED, got $codes")

  test("POST /__marcel/auth/bootstrap with too-short password returns 422 PASSWORD_TOO_SHORT"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      resp <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "short"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("PASSWORD_TOO_SHORT"))

  test(
    "POST /__marcel/auth/bootstrap returns 403 BOOTSTRAP_NOT_NEEDED for an open-registration app"
  ):
    for
      // Has a valid token + auth command, but registration is open — bootstrap must not mint a
      // superuser; normal registration is the path.
      (app, _) <- stand(
        allowPublicRegistration = true,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      resp <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("BOOTSTRAP_NOT_NEEDED")
      )

  test(
    "POST /__marcel/auth/bootstrap returns 403 BOOTSTRAP_NOT_NEEDED for a fully-public app (no auth cmds)"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = Nil
      )
      resp <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("BOOTSTRAP_NOT_NEEDED")
      )

  test("passwordless bootstrap with a social method enabled creates a shell admin (200 + token)"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler),
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      resp <- app.run(bootstrapShellRequest("tok-secret", "owner@x.com"))
      json <- resp.as[Json]
      after <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
    yield
      assertEquals(resp.status, Status.Ok)
      assert(json.hcursor.downField("token").as[String].toOption.isDefined)
      // The shell user counts, so the app no longer needs a first admin.
      assertEquals(after.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(false))

  test("legacy passwordless bootstrap WITHOUT a social method returns 422 PASSWORD_REQUIRED"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      resp <- app.run(bootstrapShellRequest("tok-secret", "owner@x.com"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("PASSWORD_REQUIRED")
      )

  test("claim-mode passwordless bootstrap on an email-only app creates the admin"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      resp <- app.run(bootstrapShellRequest("tok-secret", "owner@x.com"))
    yield assertEquals(resp.status, Status.Ok)

  test("password bootstrap on a social-only app returns 403 METHOD_NOT_ENABLED"):
    for
      // A password row on a google-only app would be unusable (no password route) and would block
      // adoption (PasswordOnly → ACCOUNT_EXISTS) — refuse at the gate.
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler),
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      resp <- app.run(bootstrapRequest("tok-secret", "owner@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("METHOD_NOT_ENABLED")
      )

  // Password routes refuse when EmailPassword is not an enabled method

  test("POST /__marcel/auth/login on a social-only app returns 403 METHOD_NOT_ENABLED"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      resp <- app.run(loginRequest("who@x.com", "irrelevant-pw"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("METHOD_NOT_ENABLED")
      )

  test(
    "POST /__marcel/auth/register on a social-only app returns 403 METHOD_NOT_ENABLED (even if open)"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      resp <- app.run(registerRequest("who@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("METHOD_NOT_ENABLED")
      )

  test("a google-only method set WITHOUT a broker falls back to email/password (no lockout)"):
    for
      // The broker gate empties the set; the guard rail restores email so the app keeps a usable
      // login surface.
      (app, _) <- stand(
        allowPublicRegistration = true,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = None
      )
      resp <- app.run(registerRequest("alice@x.com", "hunter2hunter2"))
    yield assertEquals(resp.status, Status.Ok)

  test("bootstrap-status reports socialMethods and emailEnabled"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        handlers = List(pingHandler),
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      json <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
    yield
      assertEquals(
        json.hcursor.downField("socialMethods").as[List[String]].toOption,
        Some(List("google"))
      )
      assertEquals(json.hcursor.downField("emailEnabled").as[Boolean].toOption, Some(false))

  test("bootstrap-status is true for a closed app with auth commands and zero users"):
    for
      (app, _) <- stand(allowPublicRegistration = false, handlers = List(pingHandler))
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(true))

  test("bootstrap-status is false for an app with no authenticated commands (fully public)"):
    for
      (app, _) <- stand(allowPublicRegistration = false, handlers = Nil)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
      json <- resp.as[Json]
    yield assertEquals(json.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(false))

  test("bootstrap-status flips to false once the first admin exists"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        handlers = List(pingHandler)
      )
      before <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
      _ = assertEquals(
        before.hcursor.downField("needsFirstAdmin").as[Boolean].toOption,
        Some(true)
      )
      _ <- app.run(bootstrapRequest("tok-secret", "admin@x.com", "hunter2hunter2"))
      after <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
    yield assertEquals(after.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(false))

  // firstAdminScopes: claim mode

  private val organizerScope = OrganizerScope.Organizador.permission
  private val firstAdminOrganizer: Option[PermissionScopes] =
    Some(PermissionScopes(Set(organizerScope)))
  private val organizerRegistry: ScopeRegistry[Any] = summon[ScopeRegistry[OrganizerScope]].erased

  // The 4 needsFirstAdmin quadrants: open/closed registration x with/without firstAdminScopes.

  test("needsFirstAdmin quadrant: closed + no firstAdminScopes needs an admin when zero users"):
    for
      (app, _) <- stand(allowPublicRegistration = false, handlers = List(pingHandler))
      json <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
    yield
      assertEquals(json.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(true))
      assertEquals(json.hcursor.downField("claimMode").as[Boolean].toOption, Some(false))

  test("needsFirstAdmin quadrant: open + no firstAdminScopes never needs an admin (legacy)"):
    for
      (app, _) <- stand(allowPublicRegistration = true, handlers = List(pingHandler))
      json <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
    yield
      assertEquals(json.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(false))
      assertEquals(json.hcursor.downField("claimMode").as[Boolean].toOption, Some(false))

  test("needsFirstAdmin quadrant: closed + firstAdminScopes needs an admin until claimed"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      json <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
    yield
      assertEquals(json.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(true))
      assertEquals(json.hcursor.downField("claimMode").as[Boolean].toOption, Some(true))

  test(
    "needsFirstAdmin quadrant: open + firstAdminScopes stays true even after another user registers"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      // Claim mode must not key off Users.isEmpty, which this makes false.
      _ <- app.run(registerRequest("participant@x.com", "hunter2hunter2"))
      json <- app
        .run(Request[IO](Method.GET, uri"/__marcel/auth/bootstrap-status"))
        .flatMap(_.as[Json])
    yield
      assertEquals(json.hcursor.downField("needsFirstAdmin").as[Boolean].toOption, Some(true))
      assertEquals(json.hcursor.downField("claimMode").as[Boolean].toOption, Some(true))

  test(
    "POST /__marcel/auth/bootstrap in claim mode grants EXACTLY the declared scopes, not the full registry"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      resp <- app.run(bootstrapRequest("tok-secret", "owner@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      val scopes = json.hcursor
        .downField("user")
        .downField("scopes")
        .downField("values")
        .as[Set[String]]
        .toOption
        .getOrElse(Set.empty)
      assertEquals(
        scopes,
        Set("Organizador"),
        s"claim mode must grant exactly the declared scopes (not marcel:admin, not the full " +
          s"registry), got: $scopes"
      )

  private def scopesOf(response: Response[IO]): IO[Set[String]] =
    response
      .as[Json]
      .map(
        _.hcursor
          .downField("user")
          .downField("scopes")
          .get[Set[String]]("values")
          .getOrElse(fail("the response carries no user scopes"))
      )

  test("a claim on an open-registration app grants an account that signed in with Google"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        enabledLoginMethods = Set(LoginMethod.EmailPassword, LoginMethod.Google),
        broker = Some(testBroker),
        firstAdminScopes = firstAdminOrganizer
      )
      assertion = AuthTestSupport.brokerAssertion("google", "g-1", "owner@x.com")
      _ <- app.run(oauthCompleteRequest(assertion))
      claimed <- app.run(bootstrapShellRequest("tok-secret", "owner@x.com"))
      scopes <- scopesOf(claimed)
    yield
      assertEquals(claimed.status, Status.Ok)
      assertEquals(scopes, Set("Organizador"))

  test("a claim grants nothing to a stranger who registered the builder's email first"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      _ <- app.run(registerRequest("owner@x.com", "stranger-pw12"))
      refusals <- List(
        bootstrapShellRequest("tok-secret", "owner@x.com"),
        bootstrapRequest("tok-secret", "owner@x.com", "builder-pw12"),
        bootstrapRequest("tok-secret", "owner@x.com", "stranger-pw12")
      ).traverse(request => app.run(request).flatMap(r => r.as[Json].map(r.status -> _)))
      strangerScopes <- app.run(loginRequest("owner@x.com", "stranger-pw12")).flatMap(scopesOf)
      otherEmail <- app.run(bootstrapRequest("tok-secret", "builder@x.com", "builder-pw12"))
      builderScopes <- scopesOf(otherEmail)
    yield
      val refusal = Json.obj(
        "error" -> "NO_LOGIN_METHOD".asJson,
        "message" -> ("That email already has a password account in this app, and nothing proves " +
          "who created it. Use a different email.").asJson
      )
      assertEquals(refusals, List.fill(3)(Status.UnprocessableContent -> refusal))
      assertEquals(strangerScopes, Set.empty[String])
      assertEquals(builderScopes, Set("Organizador"))

  test("a repeated claim for a password-only owner still answers ALREADY_BOOTSTRAPPED"):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      _ <- app.run(bootstrapRequest("tok-secret", "owner@x.com", "hunter2hunter2"))
      repeated <- app.run(bootstrapShellRequest("tok-secret", "owner@x.com"))
      json <- repeated.as[Json]
    yield assertEquals(
      json.hcursor.downField("errors").downN(0).get[String]("code").toOption,
      Some("ALREADY_BOOTSTRAPPED")
    )

  test(
    "POST /__marcel/auth/bootstrap claim mode returns 422 ALREADY_BOOTSTRAPPED once an owner exists, " +
      "even for a different email"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      first <- app.run(bootstrapRequest("tok-secret", "owner@x.com", "hunter2hunter2"))
      _ = assertEquals(first.status, Status.Ok)
      second <- app.run(bootstrapRequest("tok-secret", "someone-else@x.com", "hunter2hunter2"))
      json <- second.as[Json]
    yield
      assertEquals(second.status, Status.UnprocessableContent)
      val codes = json.hcursor
        .downField("errors")
        .as[Vector[Json]]
        .toOption
        .getOrElse(Vector.empty)
        .flatMap(_.hcursor.downField("code").as[String].toOption)
      assert(codes.contains("ALREADY_BOOTSTRAPPED"), s"expected ALREADY_BOOTSTRAPPED, got $codes")

  test(
    "POST /__marcel/auth/bootstrap in claim mode issues NO session — no token in the body, no cookie"
  ):
    for
      (app, _) <- stand(
        allowPublicRegistration = true,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer
      )
      resp <- app.run(bootstrapRequest("tok-secret", "owner@x.com", "original-pw12"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assert(
        json.hcursor.downField("token").focus.isEmpty,
        s"claim response must not carry a JWT, got: $json"
      )
      assert(
        !resp.cookies.exists(_.name == marcel.auth.AuthMiddleware.SessionCookieName),
        "claim response must not set the session cookie"
      )

  test(
    "POST /__marcel/auth/bootstrap claim mode refuses an account that cannot sign in under the enabled " +
      "login methods (NO_LOGIN_METHOD)"
  ):
    // Nobody can sign in to this row, so a grant would leave no usable owner.
    object SeedUnreachableShell extends Migration[Any]:
      val date = java.time.LocalDate.of(2026, 7, 7)
      val slug = "seed_unreachable_shell"
      override def run(using
          db: TypedDb[Any],
          clock: marcel.effects.Clock,
          random: marcel.effects.Random,
          cap: marcel.effects.ReadEffect
      ): List[EventDraft] =
        List(
          User
            .create(
              NewUser(
                email = Email.unsafe("shell@x.com"),
                isActive = true
              )
            )
            .draft
        )
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        bootstrapToken = Some("tok-secret"),
        scopeRegistry = organizerRegistry,
        handlers = List(pingHandler),
        firstAdminScopes = firstAdminOrganizer,
        migrations = List(SeedUnreachableShell)
      )
      resp <- app.run(bootstrapRequest("tok-secret", "shell@x.com", "hunter2hunter2"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(
        json.hcursor.downField("error").as[String].toOption,
        Some("NO_LOGIN_METHOD"),
        s"claiming an unreachable account must refuse with NO_LOGIN_METHOD, got: $json"
      )

  test("config reports allowPublicRegistration=true when registration is open"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/config"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("allowPublicRegistration").as[Boolean].toOption,
        Some(true)
      )

  test("config reports allowPublicRegistration=false when registration is closed"):
    for
      (app, _) <- stand(allowPublicRegistration = false)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/config"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("allowPublicRegistration").as[Boolean].toOption,
        Some(false)
      )

  test("config decodes into AuthConfigResponse, brokerless"):
    for
      (app, _) <- stand(allowPublicRegistration = true)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/config"))
      config <- resp.as[AuthRoutes.AuthConfigResponse]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        config,
        AuthRoutes.AuthConfigResponse(
          allowPublicRegistration = true,
          loginMethods = List("email"),
          canResetPassword = false,
          locale = Locale.PtBr,
          oauthStartUrl = None,
          oauthAppId = None
        )
      )

  test("config omits the broker fields entirely when no broker is wired"):
    for
      (app, _) <- stand(allowPublicRegistration = false)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/config"))
      json <- resp.as[Json]
    yield assertEquals(
      json.hcursor.keys.map(_.toSet),
      Some(Set("allowPublicRegistration", "loginMethods", "canResetPassword", "locale"))
    )

  test("config publishes the broker's start url and app id when one is wired"):
    for
      (app, _) <- stand(
        allowPublicRegistration = false,
        enabledLoginMethods = Set(LoginMethod.Google),
        broker = Some(testBroker)
      )
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/auth/config"))
      config <- resp.as[AuthRoutes.AuthConfigResponse]
    yield
      assertEquals(config.loginMethods, List("google"))
      assertEquals(config.oauthStartUrl, Some(testBroker.startUrl))
      assertEquals(config.oauthAppId, Some(testBroker.expectedAudience))
