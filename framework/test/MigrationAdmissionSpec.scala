package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.Path as Fs2Path
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import io.circe.parser.decode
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
import marcel.codec.Codecs.given
import marcel.appaccess.*
import marcel.auth.*
import marcel.effects.{Clock, CommandPortRegistry, ReadEffect, Random}
import munit.CatsEffectSuite
import org.http4s.{Header, HttpApp, HttpRoutes, Method, Request, Response, Status}
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.implicits.*

import java.nio.file.{Files, Path}
import java.time.{Instant, LocalDate}
import scala.concurrent.duration.*

class MigrationAdmissionSpec extends CatsEffectSuite:
  override val munitIOTimeout: Duration = 60.seconds

  case class AccountNote(
      id: RefTo[AccountNote],
      createdAt: Instant,
      updatedAt: Instant,
      userId: RefTo[User],
      label: String
  ) extends Entity[AccountNote] derives MarcelCodec, MarcelEntity:
    def user(using TypedDb[Any]): Option[User] = userId.resolve
  object AccountNote extends MarcelEntityCompanion[AccountNote]
  case class NewAccountNote(userId: RefTo[User], label: String) derives MarcelCodec
  case class NoteArgs(label: String) derives MarcelCodec

  object NoteSpec extends CommandSpec[Any, Unit, NoteArgs, User]:
    override val name = CommandName("write-note")
    def access: AccessRule[Any, Unit, NoteArgs, User] = AccessRule.authenticated[Any, NoteArgs]
    def validate(args: NoteArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: NoteArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  object NoteHandler extends CommandHandler[Any, Unit, Unit, NoteArgs, User](NoteSpec):
    def handle(args: NoteArgs, actor: User, ports: Unit)(using
        TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(List(AccountNote.create(NewAccountNote(actor.id, args.label)).draft))

  private val email = Email.unsafe("seed@example.com")
  private val seedUser = RefTo[User]("seed-user")
  private val seedMembership = RefTo[AppMembership]("seed-membership")
  private val existingUser = RefTo[User]("existing-user")
  private val secret = Array.fill[Byte](64)(8)
  private val password = "seed-password-123"
  private val at = Instant.parse("2026-10-21T09:00:00Z")
  private val decision = Decision(DecidedBy.Person(Email.unsafe("operator@example.com")), at)
  private val roles = Set(AppAccessFixtures.member, PermissionScope.MarcelAdmin)

  private def migration(slugName: String)(emit: TypedDb[Any] => List[EventDraft]): Migration[Any] =
    new Migration[Any]:
      val date = LocalDate.of(2026, 10, 21)
      val slug = slugName
      override def run(using
          db: TypedDb[Any],
          clock: Clock,
          random: Random,
          cap: ReadEffect
      ): List[EventDraft] = emit(db)

  private val existingHistory = migration("a-existing-history") { _ =>
    val user = User.create(
      NewUser(Email.unsafe("existing@example.com"), isActive = true),
      refOverride = Some(RefTarget.Resolved(existingUser))
    )
    List(
      user.draft,
      AppMembership
        .create(
          NewAppMembership(None, MembershipStatus.Active, Some(user.entity.id))
        )
        .draft
    )
  }

  private def provision(hasPassword: Boolean): Migration[Any] = migration("b-provision") { _ =>
    val user = User.create(
      NewUser(email, isActive = true),
      refOverride = Some(RefTarget.Resolved(seedUser))
    )
    val membership = AppMembership.create(
      NewAppMembership(None, MembershipStatus.Active, Some(user.entity.id)),
      refOverride = Some(RefTarget.Resolved(seedMembership))
    )
    val credential = Option.when(hasPassword)(
      UserCredential
        .create(
          NewUserCredential(user.entity.id, Some(Password.hashUnsafe(password)))
        )
        .draft
    )
    val grant = ScopeGrant.unrestricted
      .grantScopes(user.entity, roles)
      .fold(error => throw IllegalStateException(error.toString), identity)
    List(user.draft, membership.draft) ++ credential ++ List(
      grant,
      AccountNote.create(NewAccountNote(user.entity.id, "seeded")).draft
    )
  }

  private def options(
      path: Path,
      migrations: List[Migration[?]]
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = path,
      entities = List(MarcelEntity.of[AccountNote]),
      commandPorts = CommandPortRegistry(()),
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      scopeRegistry = AppAccessFixtures.registry.erased,
      handlers = List(NoteHandler),
      migrations = migrations,
      authConfig = AuthConfig(
        secret = secret,
        allowPublicRegistration = false,
        enabledLoginMethods = Set(LoginMethod.EmailPassword, LoginMethod.Google),
        broker = Some(AuthTestSupport.broker)
      ),
      startJobWorker = false
    )

  private def httpApp(
      runtime: Runtime[IO, Unit, Unit, Unit],
      opts: RuntimeOptions[Unit, Unit, Unit]
  ): IO[HttpApp[IO]] =
    for
      budget <- PasswordLoginFailureBudgetLimiter.create
      resets <- PasswordResets.create(runtime, opts)
    yield
      val protectedRoute = HttpRoutes.of[IO] {
        case request
            if request.method == Method.POST && request.uri.path.renderString == "/protected" =>
          AuthMiddleware.requireActor(request) match
            case Left(response) => IO.pure(response)
            case Right(actor) =>
              runtime.invoke(
                NoteHandler,
                NoteArgs("protected"),
                Some(actor),
                clientReqId = ClientReqId.fresh()
              ) *>
                IO.pure(Response[IO](Status.Ok).withEntity("written"))
      }
      val authRoutes = AuthRoutes.routes(
        runtime,
        opts.authConfig,
        Fs2Path.fromNioPath(opts.dbPath.getParent),
        opts.readPolicy,
        opts.authContextEncoder,
        opts.scopeRegistry,
        opts.hasAuthenticatedCommands,
        opts.firstAdminScopes,
        budget,
        HttpSecurityEnv.DefaultTrustedProxyHops,
        resets,
        InvitationAcceptance.create(runtime, opts),
        SignedInAccess.create(runtime, opts),
        ManagedPeople.create(runtime, opts)
      )
      AuthMiddleware(opts.authConfig, runtime.currentDb)(authRoutes <+> protectedRoute).orNotFound

  private def login(app: HttpApp[IO], hasPassword: Boolean): IO[String] =
    val request =
      if hasPassword then
        Request[IO](Method.POST, uri"/__marcel/auth/login").withEntity(
          Json.obj("email" -> email.asJson, "password" -> password.asJson)
        )
      else
        Request[IO](Method.POST, uri"/__marcel/auth/oauth/complete").withEntity(
          Json.obj(
            "assertion" -> AuthTestSupport
              .brokerAssertion("google", "seed-google", email.value)
              .asJson
          )
        )
    app.run(request).flatMap { response =>
      response.as[Json].map { body =>
        assertEquals(response.status, Status.Ok, body.toString)
        body.hcursor.get[String]("token").fold(error => fail(error.message), identity)
      }
    }

  private def protectedRequest(token: String): Request[IO] =
    Request[IO](Method.POST, uri"/protected").putHeaders(
      Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
    )

  private def freshPath: IO[Path] = IO.blocking(Files.createTempFile("migration-admission-", ".db"))

  List(true, false).foreach { hasPassword =>
    test(s"direct migration provisioning supports ${
        if hasPassword then "password login" else "provider adoption"
      }, replay and retries"):
      val migrations = List(existingHistory, provision(hasPassword))
      for
        path <- freshPath
        opts = options(path, migrations)
        initial <- Runtime.create(opts).use { runtime =>
          for
            app <- httpApp(runtime, opts)
            token <- login(app, hasPassword)
            response <- app.run(protectedRequest(token))
            state <- runtime.state.map(rowsInMemory)
            events <- EventStore.readAll(path)
          yield
            assertEquals(response.status, Status.Ok)
            given TypedDb[Any] = TypedDb.detached[Any](state)
            assertEquals(Users.find(seedUser).map(_.scopes.values), Some(roles))
            assertEquals(AppMembership.of(seedUser).map(_.id), Some(seedMembership))
            assertEquals(
              summon[TypedDb[Any]].view[AccountNote].all.map(_.label).toSet,
              Set("seeded", "protected")
            )
            assertEquals(
              summon[TypedDb[Any]].view[AccountNote].all.flatMap(_.user).map(_.id).toSet,
              Set(seedUser)
            )
            assertEquals(UserCredentials.passwordHashOf(seedUser).isDefined, hasPassword)
            assertEquals(
              UserCredentials.externalIdentitiesOf(seedUser),
              if hasPassword then Nil else List(ExternalIdentity("google", "seed-google"))
            )
            val seedEvents = events.filter(
              _.envelope.txn == events
                .collectFirst {
                  case event: Event.EntityCreated
                      if event.entity == MarcelEntity
                        .of[User]
                        .name && event.ref == seedUser.toRef =>
                    event.envelope.txn
                }
                .getOrElse(fail("missing seed transaction"))
            )
            seedEvents.last match
              case marker: Event.EntityCreated =>
                assertEquals(marker.entity, MarcelEntity.of[MigrationRecord].name)
              case other => fail(s"expected migration marker last, got $other")
            (state, events)
        }
        replayed <- Runtime.create(opts).use(_.state.map(rowsInMemory))
        repeated <- Runtime.create(opts).use(_.state.map(rowsInMemory))
        events <- EventStore.readAll(path)
      yield
        assertEquals(replayed, initial._1)
        assertEquals(repeated, initial._1)
        assertEquals(events, initial._2)
  }

  test(
    "later removal and block survive repeated seed boots; explicit migration restoration can lift the block"
  ):
    val seed = List(existingHistory, provision(hasPassword = false))
    val remove = migration("c-remove") { db =>
      List(
        db.view[AppMembership]
          .find(seedMembership)
          .get
          .update(_.copy(status = MembershipStatus.Removed(RemovedFrom.Active)))
          .draft
      )
    }
    val block = migration("d-block") { db =>
      List(
        db.view[AppMembership].find(seedMembership).get.delete,
        AccessApplication
          .create(
            NewAccessApplication(
              email,
              at,
              ApplicationOutcome.Blocked(decision, None),
              Some(seedUser)
            )
          )
          .draft
      )
    }
    val restore = migration("e-restore") { db =>
      val application = db.view[AccessApplication].all.head
      List(
        AppMembership.create(NewAppMembership(None, MembershipStatus.Active, Some(seedUser))).draft,
        application
          .update(_.copy(outcome = ApplicationOutcome.Blocked(decision, Some(decision))))
          .draft,
        db.view[User]
          .find(seedUser)
          .get
          .update(_.copy(scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))))
          .draft
      )
    }
    def standing(state: RawDb): AccessStanding =
      AppPeople.access(email)(using TypedDb.detached[Any](state)).standing
    for
      path <- freshPath
      removed <- Runtime.create(options(path, seed :+ remove)).use(_.state.map(rowsInMemory))
      removedAgain <- Runtime.create(options(path, seed :+ remove)).use(_.state.map(rowsInMemory))
      blocked <- Runtime
        .create(options(path, seed ++ List(remove, block)))
        .use(_.state.map(rowsInMemory))
      blockedAgain <- Runtime
        .create(options(path, seed ++ List(remove, block)))
        .use(_.state.map(rowsInMemory))
      restored <- Runtime
        .create(options(path, seed ++ List(remove, block, restore)))
        .use(_.state.map(rowsInMemory))
    yield
      assertEquals(standing(removed), AccessStanding.Removed)
      assertEquals(removedAgain, removed)
      assertEquals(standing(blocked), AccessStanding.Blocked)
      assertEquals(blockedAgain, blocked)
      assertEquals(standing(restored), AccessStanding.Active)
      assertEquals(
        Users.find(seedUser)(using TypedDb.detached[Any](restored)).map(_.scopes.values),
        Some(Set(PermissionScope.MarcelAdmin))
      )

  test(
    "the once-only builder claim admits an existing blocked account without replacing history or credentials"
  ):
    val blockedSeed = migration("b-blocked-account") { _ =>
      val user = User.create(
        NewUser(email, isActive = true, PermissionScopes(Set(AppAccessFixtures.member))),
        refOverride = Some(RefTarget.Resolved(seedUser))
      )
      val credential =
        UserCredential.create(
          NewUserCredential(
            user.entity.id,
            Some("existing-password-hash"),
            List(ExternalIdentity("google", "g-1"))
          )
        )
      val blocks = List(at.minusSeconds(10), at).map { appliedAt =>
        AccessApplication
          .create(
            NewAccessApplication(
              email,
              appliedAt,
              ApplicationOutcome.Blocked(decision, None),
              Some(user.entity.id)
            )
          )
          .draft
      }
      List(user.draft, credential.draft) ++ blocks
    }
    val claim = BootstrapFirstAdminCommand(
      email,
      Some(PasswordHashes.labelled("replacement")),
      PermissionScopes(Set(PermissionScope.MarcelAdmin, AppAccessFixtures.owner)),
      claimByScopes = true
    )
    for
      path <- freshPath
      opts = options(path, List(existingHistory, blockedSeed))
      claimed <- Runtime.create(opts).use { runtime =>
        for
          events <- runtime.invokeByName(
            BootstrapFirstAdminCommand.name,
            claim.asJson,
            clientReqId = ClientReqId.fresh()
          )
          state <- runtime.state.map(rowsInMemory)
          repeated <- runtime
            .invokeByName(
              BootstrapFirstAdminCommand.name,
              claim.asJson,
              clientReqId = ClientReqId.fresh()
            )
            .attempt
          afterRepeated <- runtime.state
        yield
          given TypedDb[Any] = TypedDb.detached[Any](state)
          assertEquals(AppPeople.access(email).standing, AccessStanding.Active)
          assertEquals(
            Users.find(seedUser).map(_.scopes.values),
            Some(
              Set(AppAccessFixtures.member, AppAccessFixtures.owner, PermissionScope.MarcelAdmin)
            )
          )
          assertEquals(UserCredentials.passwordHashOf(seedUser), Some("existing-password-hash"))
          assertEquals(
            summon[TypedDb[Any]].view[AccessApplication].all.map(_.outcome),
            List.fill(2)(ApplicationOutcome.Blocked(decision, None))
          )
          assertEquals(summon[TypedDb[Any]].view[BuilderBootstrap].count, 1)
          assertEquals(events.map(_.envelope.txn).distinct.size, 1)
          repeated match
            case Left(error: CommandRejectedError) =>
              assertEquals(
                error.errors.map(OperationError.code),
                List(FrameworkErrors.AlreadyBootstrapped)
              )
            case other => fail(s"expected bootstrap refusal, got $other")
          assertEquals(afterRepeated, state)
          state
      }
      replayed <- Runtime.create(opts).use(_.state.map(rowsInMemory))
    yield assertEquals(replayed, claimed)

  test("framework 48.0.0 bootstrap history replays unchanged and later removal stays effective"):
    // Keep this runtime-exported 48.0.0 history byte-for-byte unchanged.
    val fixture = Path.of("framework/test/resources/blocked-first-bootstrap-48.0.0.ndjson")
    val builderEmail = Email.unsafe("blocked-builder@example.test")
    val builderId = RefTo[User]("01a15f59-bdd0-7e8b-97d5-183667720371")
    val membershipId = RefTo[AppMembership]("01a15f59-bde9-7a51-9402-c5d7daccf737")
    val applicationId = RefTo[AccessApplication]("01a15f59-bdd0-7f06-97d6-717645cada14")
    val bootstrapId = RefTo[BuilderBootstrap]("01a15f59-bde9-7ab4-9403-abf321c44e28")
    val blockedAt = Instant.parse("2026-10-21T12:00:00Z")
    val blockDecision =
      Decision(DecidedBy.Person(Email.unsafe("moderator@example.test")), blockedAt)
    val claim = BootstrapFirstAdminCommand(
      builderEmail,
      None,
      PermissionScopes(Set(PermissionScope.MarcelAdmin)),
      claimByScopes = true
    )
    val remove = migration("remove-historical-builder") { db =>
      List(
        db.view[AppMembership]
          .find(membershipId)
          .get
          .update(_.copy(status = MembershipStatus.Removed(RemovedFrom.Active)))
          .draft,
        db.view[User].find(builderId).get.update(_.copy(scopes = PermissionScopes.empty)).draft
      )
    }
    for
      frozen <- IO.blocking {
        Files
          .readString(fixture)
          .linesIterator
          .filter(_.nonEmpty)
          .map { line =>
            decode[Event](line).fold(error => fail(error.toString), identity)
          }
          .toList
      }
      path <- freshPath
      _ <- EventStore.appendTo(path)(frozen)
      imported <- Runtime.create(options(path, Nil)).use(_.state.map(rowsInMemory))
      importedEvents <- EventStore.readAll(path)
      reopened <- Runtime.create(options(path, Nil)).use(_.state.map(rowsInMemory))
      reopenedEvents <- EventStore.readAll(path)
      removed <- Runtime.create(options(path, List(remove))).use { runtime =>
        for
          state <- runtime.state.map(rowsInMemory)
          repeated <- runtime
            .invokeByName(
              BootstrapFirstAdminCommand.name,
              claim.asJson,
              clientReqId = ClientReqId.fresh()
            )
            .attempt
          afterRepeated <- runtime.state
        yield
          repeated match
            case Left(error: CommandRejectedError) =>
              assertEquals(
                error.errors.map(OperationError.code),
                List(FrameworkErrors.AlreadyBootstrapped)
              )
            case other => fail(s"expected historical bootstrap refusal, got $other")
          assertEquals(afterRepeated, state)
          state
      }
      removedEvents <- EventStore.readAll(path)
      removedAgain <- Runtime.create(options(path, List(remove))).use(_.state.map(rowsInMemory))
      finalEvents <- EventStore.readAll(path)
    yield
      assertEquals(frozen.size, 8)
      assertEquals(importedEvents, frozen)
      assertEquals(reopenedEvents, frozen)
      assertEquals(reopened, imported)
      val importedDb = TypedDb.detached[Any](imported)
      val builder =
        Users.find(builderId)(using importedDb).getOrElse(fail("missing historical User"))
      assertEquals(builder.email, builderEmail)
      assertEquals(builder.isActive, true)
      assertEquals(builder.scopes.values, Set(PermissionScope.MarcelAdmin))
      assertEquals(importedDb.view[User].all.map(_.id), List(builderId))
      val membership =
        AppMembership.of(builderId)(using importedDb).getOrElse(fail("missing membership"))
      assertEquals(membership.id, membershipId)
      assertEquals(membership.userId, Some(builderId))
      assertEquals(membership.email, None)
      assertEquals(membership.status, MembershipStatus.Active)
      assertEquals(AdmittedUsers.isAdmitted(builderId)(using importedDb), true)
      val history = importedDb.view[AccessApplication].all
      assertEquals(history.map(_.id), List(applicationId))
      assertEquals(history.map(_.userId), List(Some(builderId)))
      assertEquals(history.map(_.outcome), List(ApplicationOutcome.Blocked(blockDecision, None)))
      assertEquals(importedDb.view[BuilderBootstrap].all.map(_.id), List(bootstrapId))
      assertEquals(importedDb.view[BuilderBootstrap].all.map(_.builderEmail), List(builderEmail))
      val removedDb = TypedDb.detached[Any](removed)
      assertEquals(AppPeople.access(builderEmail)(using removedDb).standing, AccessStanding.Removed)
      assertEquals(AdmittedUsers.isAdmitted(builderId)(using removedDb), false)
      assertEquals(
        Users.find(builderId)(using removedDb).map(_.scopes),
        Some(PermissionScopes.empty)
      )
      assertEquals(removedDb.view[AccessApplication].all, history)
      assertEquals(removedAgain, removed)
      assertEquals(finalEvents, removedEvents)

  private def assertAtomicRejection(slug: String, code: String)(
      emit: TypedDb[Any] => List[EventDraft]
  ): IO[Unit] =
    val base = List(existingHistory, provision(hasPassword = false))
    val invalid = migration(s"c-$slug") { db =>
      User
        .create(NewUser(Email.unsafe("atomic-prefix@example.com"), isActive = true))
        .draft :: emit(db)
    }
    for
      path <- freshPath
      before <- Runtime.create(options(path, base)).use(_.state.map(rowsInMemory))
      beforeEvents <- EventStore.readAll(path)
      rejected <- Runtime.create(options(path, base :+ invalid)).use(_.state).attempt
      afterEvents <- EventStore.readAll(path)
      recovered <- Runtime.create(options(path, base)).use(_.state.map(rowsInMemory))
    yield
      rejected match
        case Left(error) => assert(error.getMessage.contains(code), error.getMessage)
        case Right(_) => fail(s"$slug should fail")
      assertEquals(afterEvents, beforeEvents)
      assertEquals(recovered, before)

  test("invalid migration batches leave state, log and marker unchanged"):
    val cases: List[(String, String, TypedDb[Any] => List[EventDraft])] = List(
      (
        "missing-user",
        "REF_NOT_FOUND",
        _ =>
          List(
            AppMembership
              .create(NewAppMembership(None, MembershipStatus.Active, Some(RefTo[User]("missing"))))
              .draft
          )
      ),
      (
        "duplicate-user",
        "UNIQUENESS_VIOLATION",
        _ =>
          List(
            AppMembership
              .create(NewAppMembership(None, MembershipStatus.Active, Some(seedUser)))
              .draft
          )
      ),
      (
        "both-identities",
        "INVALID_FORM",
        _ =>
          List(
            AppMembership
              .create(NewAppMembership(Some(email), MembershipStatus.Active, Some(seedUser)))
              .draft
          )
      ),
      (
        "no-identity",
        "INVALID_FORM",
        _ => List(AppMembership.create(NewAppMembership(None, MembershipStatus.Active, None)).draft)
      ),
      (
        "email-status",
        "INVALID_FORM",
        _ =>
          List(
            AppMembership
              .create(
                NewAppMembership(
                  Some(Email.unsafe("other@example.com")),
                  MembershipStatus.Active,
                  None
                )
              )
              .draft
          )
      ),
      (
        "email-conflict",
        "INVALID_FORM",
        _ =>
          List(
            AppMembership
              .create(
                NewAppMembership(
                  Some(email),
                  MembershipStatus.Invited(AdmissionRoles.none, LinkCounter.first, at),
                  None
                )
              )
              .draft
          )
      ),
      (
        "reassignment",
        "INVALID_FORM",
        db =>
          List(
            db.view[AppMembership]
              .find(seedMembership)
              .get
              .update(_.copy(userId = Some(existingUser)))
              .draft
          )
      ),
      (
        "recreated-identity",
        "rejected by cascade",
        db =>
          List(
            db.view[AppMembership].find(seedMembership).get.delete,
            AppMembership
              .create(
                NewAppMembership(None, MembershipStatus.Active, Some(existingUser)),
                refOverride = Some(RefTarget.Resolved(seedMembership))
              )
              .draft
          )
      ),
      (
        "missing-applicant",
        "REF_NOT_FOUND",
        _ =>
          List(
            AccessApplication
              .create(
                NewAccessApplication(
                  email,
                  at,
                  ApplicationOutcome.Declined(decision),
                  Some(RefTo[User]("missing"))
                )
              )
              .draft
          )
      )
    )
    cases.traverse_ { case (slug, code, emit) => assertAtomicRejection(slug, code)(emit) }

  test("a User-only migration remains valid and unadmitted once access history exists"):
    val userOnly =
      migration("b-user-only")(_ => List(User.create(NewUser(email, isActive = true)).draft))
    for
      path <- freshPath
      state <- Runtime
        .create(options(path, List(existingHistory, userOnly)))
        .use(_.state.map(rowsInMemory))
    yield
      val person = AppPeople.access(email)(using TypedDb.detached[Any](state))
      assertEquals(person.standing, AccessStanding.NeverAdmitted)
      assertEquals(person.membership, None)
      assertEquals(person.userScopes, Set.empty)
