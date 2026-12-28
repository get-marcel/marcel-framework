package marcel.test

import cats.effect.{IO, Resource}
import io.circe.syntax.*
import io.circe.{Encoder, Json}
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, Shipper}
import marcel.server.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{
  AuthConfig,
  AuthMiddleware,
  AuthRoutes,
  InvitationAcceptance,
  JwtCodec,
  LoginMethod,
  PasswordResets
}
import marcel.effects.*
import marcel.i18n.{FrameworkCopy, I18nCatalogs, Locales}
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import java.net.URI
import java.nio.file.{Files as JFiles, Path}
import java.time.Instant
import scala.concurrent.duration.*

import AppAccessFixtures.*

case class SeedCredential(email: Email, hashedPassword: String, identity: ExternalIdentity)
    derives MarcelCodec

object SeedCredentialSpec extends CommandSpec[Any, Any, SeedCredential, Unit]:
  override val name = CommandName("__test.SeedCredential")
  def access: AccessRule[Any, Any, SeedCredential, Unit] =
    AccessRule.public[Any, SeedCredential]
  def validate(args: SeedCredential, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: SeedCredential, db: TypedDb[Any]): List[EventDraft] = Nil

object SeedCredentialHandler
    extends CommandHandler[Any, Any, Any, SeedCredential, Unit](SeedCredentialSpec),
      SystemHandlerMarker:
  def handle(args: SeedCredential, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Users
      .findByEmail(args.email)
      .map(seeded =>
        List(
          UserCredentials.upsertDraft(seeded.id)(
            _.copy(
              hashedPassword = Some(args.hashedPassword),
              externalIdentities = List(args.identity)
            )
          )
        )
      )
      .toRight(OperationError.Permission("NO_USER", FrameworkCopy.forbidden))

case class ChangeFixtureUserEmail(userId: RefTo[User], email: Email) derives MarcelCodec

object ChangeFixtureUserEmail extends CommandSpec[Any, Any, ChangeFixtureUserEmail, Unit]:
  override val name = CommandName("__test.ChangeFixtureUserEmail")
  def access: AccessRule[Any, Any, ChangeFixtureUserEmail, Unit] =
    AccessRule.public[Any, ChangeFixtureUserEmail]
  def validate(args: ChangeFixtureUserEmail, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: ChangeFixtureUserEmail, db: TypedDb[Any]): List[EventDraft] = Nil

object ChangeFixtureUserEmailHandler
    extends CommandHandler[Any, Any, Any, ChangeFixtureUserEmail, Unit](ChangeFixtureUserEmail),
      SystemHandlerMarker:
  def handle(args: ChangeFixtureUserEmail, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Users
      .find(args.userId)
      .map(user => List(user.update(_.copy(email = args.email)).draft))
      .toRight(OperationError.Permission("NO_USER", FrameworkCopy.forbidden))

/** The app's auth routes over a real runtime, with the steward already Active. */
final case class AccessRoutesStand(
    app: HttpApp[IO],
    runtime: Runtime[IO, Unit, ClockPorts, Unit],
    sender: ScriptedInvitationSender,
    clock: MovableClock,
    startedAt: Instant,
    dbPath: Path,
    deliverMail: IO[Unit]
):

  def post(path: Uri, body: Json, session: Option[ResponseCookie] = None): IO[Response[IO]] =
    app.run(
      withSession(
        Request[IO](Method.POST, path)
          .withEntity(body)
          .putHeaders(Header.Raw(CIString("X-Forwarded-For"), "203.0.113.7")),
        session
      )
    )

  def send(
      method: Method,
      path: Uri,
      session: Option[ResponseCookie],
      body: Option[Json] = None
  ): IO[Response[IO]] =
    val request = Request[IO](method, path)
    app.run(withSession(body.fold(request)(request.withEntity(_)), session))

  def get(path: Uri, session: Option[ResponseCookie] = None): IO[Response[IO]] =
    app.run(withSession(Request[IO](Method.GET, path), session))

  def passwordLogin(email: Email, password: String): IO[Response[IO]] =
    post(
      uri"/__marcel/auth/login",
      Json.obj("email" -> email.value.asJson, "password" -> password.asJson)
    )

  def manage(target: Email, operation: PeopleOperation): IO[Unit] =
    runtime.state.flatMap { rawDb =>
      val steward = Users
        .findByEmail(stewardEmail)(using TypedDb.detached[Any](rawDb))
        .getOrElse(throw IllegalStateException("steward has no User"))
      runtime
        .invokeByName(
          ManagePersonCommand.name,
          Encoder[ManagePersonCommand].apply(ManagePersonCommand(target, operation)),
          Some(steward.id),
          clientReqId = ClientReqId.fresh()
        )
        .void
    }

  def seed(person: SeedPerson): IO[Unit] =
    runtime.invoke(SeedPersonHandler, person, clientReqId = ClientReqId.fresh()).void

  def changeEmail(userId: RefTo[User], email: Email): IO[Unit] =
    runtime
      .invoke(
        ChangeFixtureUserEmailHandler,
        ChangeFixtureUserEmail(userId, email),
        clientReqId = ClientReqId.fresh()
      )
      .void

  def sessionOf(email: Email): IO[ResponseCookie] =
    user(email).map { found =>
      val signed = JwtCodec.sign(
        AccessRoutesStand.authSecret,
        found.getOrElse(throw IllegalStateException(s"no User for ${email.value}")).id,
        Instant.now(),
        1.hour
      )
      ResponseCookie(AuthMiddleware.SessionCookieName, signed)
    }

  def mailedToken: String =
    val link = sender.sent.last.text.split("\\s+").find(_.contains("#token=")).get
    URI.create(link).getRawFragment.stripPrefix("token=")

  def person(email: Email): IO[PersonAccess] =
    runtime.state.map(rawDb => AppPeople.access(email)(using TypedDb.detached[Any](rawDb)))

  def user(email: Email): IO[Option[User]] =
    runtime.state.map(rawDb => Users.findByEmail(email)(using TypedDb.detached[Any](rawDb)))

  def credential(email: Email): IO[Option[UserCredential]] =
    runtime.state.map { rawDb =>
      given TypedDb[Any] = TypedDb.detached[Any](rawDb)
      Users.findByEmail(email).flatMap(found => UserCredentials.find(found.id))
    }

  def seedUser(email: Email, isActive: Boolean): IO[Unit] =
    runtime
      .invoke(
        SeedPersonHandler,
        SeedPerson(
          email,
          Set.empty,
          isMember = false,
          isActive = isActive,
          hasProviderIdentity = false
        ),
        clientReqId = ClientReqId.fresh()
      )
      .void

  def seedCredential(email: Email, hashedPassword: String, identity: ExternalIdentity): IO[Unit] =
    runtime
      .invoke(
        SeedCredentialHandler,
        SeedCredential(email, hashedPassword, identity),
        clientReqId = ClientReqId.fresh()
      )
      .void

  def eventLogHead: IO[EventId] = runtime.snapshot.map(_._2)

  def rawEventLog: IO[String] = EventStore.readAll(dbPath).map(_.mkString("\n"))

  private def withSession(request: Request[IO], session: Option[ResponseCookie]): Request[IO] =
    session.fold(request)(cookie => request.addCookie(cookie.name, cookie.content))

object AccessRoutesStand:

  val authSecret: Array[Byte] = Array.fill[Byte](32)(9)

  def resource(
      access: DeclaredAccess,
      enabledLoginMethods: Set[LoginMethod] = Set(LoginMethod.EmailPassword),
      mailOutcomes: List[Either[PortFailure[EmailError], EmailMessageId]] = Nil,
      beforeShipQueueHandoff: IO[Unit] = IO.unit,
      appPtBrCatalog: Option[String] = None,
      shipper: Option[Shipper] = None,
      beforeShipQueueAdmission: IO[Unit] = IO.unit
  ): Resource[IO, AccessRoutesStand] =
    Resource
      .eval(
        IO(
          (
            new ScriptedInvitationSender(mailOutcomes),
            Instant.now(),
            JFiles.createTempFile("access-routes-", ".db")
          )
        )
      )
      .flatMap((sender, startedAt, dbPath) =>
        open(
          dbPath,
          sender,
          startedAt,
          access,
          enabledLoginMethods,
          seedsSteward = true,
          beforeShipQueueHandoff,
          appPtBrCatalog,
          shipper,
          beforeShipQueueAdmission
        )
      )

  def restarted(
      previous: AccessRoutesStand,
      access: DeclaredAccess,
      enabledLoginMethods: Set[LoginMethod] = Set(LoginMethod.EmailPassword)
  ): Resource[IO, AccessRoutesStand] =
    open(
      previous.dbPath,
      previous.sender,
      previous.clock.currentInstant,
      access,
      enabledLoginMethods,
      seedsSteward = false,
      beforeShipQueueHandoff = IO.unit,
      appPtBrCatalog = None,
      shipper = None,
      beforeShipQueueAdmission = IO.unit
    )

  private def open(
      dbPath: Path,
      sender: ScriptedInvitationSender,
      startedAt: Instant,
      access: DeclaredAccess,
      enabledLoginMethods: Set[LoginMethod],
      seedsSteward: Boolean,
      beforeShipQueueHandoff: IO[Unit],
      appPtBrCatalog: Option[String],
      shipper: Option[Shipper],
      beforeShipQueueAdmission: IO[Unit]
  ): Resource[IO, AccessRoutesStand] =
    val clock = new MovableClock(startedAt)
    val opts = RuntimeOptions[Unit, ClockPorts, Unit](
      dbPath = dbPath,
      entities = Nil,
      commandPorts = CommandPortRegistry(ClockPorts(clock)),
      ports = (),
      frameworkEffects = FrameworkEffects.production(FrameworkEffectPorts(sender), invitationLinks),
      appPublicUrl = AppPublicUrl.forScenarios,
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      scopeRegistry = registry.erased,
      authConfig = AuthConfig(
        secret = authSecret,
        enabledLoginMethods = enabledLoginMethods,
        allowPublicRegistration = access.opensRegistration,
        broker = Some(AuthTestSupport.broker)
      ),
      access = access,
      startJobWorker = false,
      beforeShipQueueHandoff = beforeShipQueueHandoff,
      shipperOverride = shipper,
      beforeShipQueueAdmission = beforeShipQueueAdmission
    )
    for
      runtime <- Runtime.create(opts)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("access-routes-web-")))
      i18n <- Resource.eval(
        appPtBrCatalog match
          case None => IO.pure(I18nCatalogs.empty(Locales.frameworkDefault))
          case Some(catalog) =>
            IO(
              JFiles.writeString(
                JFiles.createDirectories(webDir.resolve("i18n")).resolve("pt-BR.json"),
                catalog
              )
            ) *> I18nCatalogs
              .load(webDir, Locales.frameworkDefault)
              .flatMap(loaded =>
                IO.fromEither(loaded.left.map(e => IllegalStateException(e.render)))
              )
      )
      failureBudget <- Resource.eval(PasswordLoginFailureBudgetLimiter.create)
      passwordResets <- Resource.eval(PasswordResets.create(runtime, opts))
      workers = Runtime.handDrivenWorkers(runtime, opts, WallClock.now)
      _ <- Resource.eval(
        IO.whenA(seedsSteward)(
          runtime
            .invoke(
              SeedPersonHandler,
              SeedPerson(stewardEmail, Set(owner), isMember = true, isActive = true),
              clientReqId = ClientReqId.fresh()
            )
            .void
        )
      )
    yield AccessRoutesStand(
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
          ManagedPeople.create(runtime, opts),
          i18n
        )
      ).orNotFound,
      runtime = runtime,
      sender = sender,
      clock = clock,
      startedAt = startedAt,
      dbPath = dbPath,
      deliverMail = AuthTestSupport.deliverQueuedEffects(workers)
    )
