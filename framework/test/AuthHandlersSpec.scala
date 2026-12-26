package marcel.test

import marcel.effects.CommandPortRegistry
import cats.effect.IO
import io.circe.Json
import marcel.auth.*
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.auth.{
  BootstrapFirstAdminCommand,
  BootstrapFirstAdminHandler,
  ChangePasswordCommand,
  ChangePasswordHandler,
  LinkOrCreateOAuthUserCommand,
  LinkOrCreateOAuthUserHandler,
  PasswordResetSettings,
  RegisterUserCommand,
  RegisterUserHandler
}
import marcel.appaccess.{
  AccessPolicy,
  AdmissionRoles,
  AppAccessSettings,
  ApprovalAuthority,
  EntryPolicy
}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

/** Covers the framework-built-in auth handlers. The route layer (Block 6) is tested separately;
  * here we drive the handlers through `runtime.invoke` directly to assert the persistence and
  * uniqueness contracts.
  */
class AuthHandlersSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  case class EmptySchema()
  type Db = TypedDb[EmptySchema]

  private val bootstrapHandler =
    new BootstrapFirstAdminHandler(PasswordResetSettings.Unavailable, isEmailLoginEnabled = false)

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("auth-handlers-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = marcel.entity.Schema.entitiesOf[EmptySchema],
        ports = ()
      )
    }

  private val oauthHandler = LinkOrCreateOAuthUserHandler(
    AppAccessSettings(
      AccessPolicy(EntryPolicy.OpenSignUp(AdmissionRoles.none), ApprovalAuthority.Undeclared, Nil),
      ScopeRegistry.empty,
      linkKey = None
    )
  )
  private val userEntity = EntityName("user")
  private val credentialEntity = MarcelEntity.of[UserCredential].name

  private def onlyRow(state: RawDb, entity: EntityName): EntityInstance =
    val rows = state.getOrElse(entity, Map.empty)
    assertEquals(rows.size, 1, s"expected exactly one ${entity.value} row, got: $rows")
    rows.head._2

  private def identitiesOf(credential: EntityInstance): Vector[Json] =
    credential.get("externalIdentities").flatMap(_.asArray).getOrElse(Vector.empty)

  test(
    "RegisterUser creates a User carrying no secret plus a UserCredential holding the hash, " +
      "in one batch"
  ):
    for
      opts <- freshOpts
      (events, state) <- Runtime
        .create(opts)
        .use { rt =>
          rt.invoke(
            RegisterUserHandler,
            RegisterUserCommand(email = Email.unsafe("alice@x.com"), hashedPassword = "fake-hash"),
            clientReqId = ClientReqId("rid-1")
          ).product(rt.state)
        }
    yield
      val createdUsers = events.collect {
        case ev: Event.EntityCreated if ev.entity == userEntity => ev
      }
      assertEquals(createdUsers.size, 1, s"expected one User created, got: $events")
      val data = createdUsers.head.data
      assertEquals(data.get("email").flatMap(_.asString), Some("alice@x.com"))
      assertEquals(data.get("isActive").flatMap(_.asBoolean), Some(true))
      assert(!data.contains("hashedPassword"), s"User row must carry no hash: $data")
      assert(!data.contains("externalIdentities"), s"User row must carry no identities: $data")
      val credential = onlyRow(state, credentialEntity)
      assertEquals(
        credential.get("userId").flatMap(_.asString),
        Some(createdUsers.head.ref.value),
        s"credential must point at the created user: $credential"
      )
      assertEquals(credential.get("hashedPassword").flatMap(_.asString), Some("fake-hash"))

  test("RegisterUser with a duplicate email is rejected (UNIQUENESS_VIOLATION)"):
    for
      opts <- freshOpts
      result <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              RegisterUserHandler,
              RegisterUserCommand(email = Email.unsafe("dup@x.com"), hashedPassword = "h1"),
              clientReqId = ClientReqId("rid-1")
            )
            attempt <- rt
              .invoke(
                RegisterUserHandler,
                RegisterUserCommand(email = Email.unsafe("dup@x.com"), hashedPassword = "h2"),
                clientReqId = ClientReqId("rid-2")
              )
              .attempt
          yield attempt
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        val codes = err.errors.map(OperationError.code)
        assert(
          codes.contains("UNIQUENESS_VIOLATION"),
          s"expected UNIQUENESS_VIOLATION, got $codes"
        )
      case other => fail(s"expected CommandRejectedError(UNIQUENESS_VIOLATION), got: $other")

  test("ChangePassword without an actor returns REQUIRES_LOGIN (no events)"):
    for
      opts <- freshOpts
      result <- Runtime
        .create(opts)
        .use { rt =>
          rt.invoke(
            ChangePasswordHandler,
            ChangePasswordCommand(newHashedPassword = "new-hash"),
            actor = None,
            clientReqId = ClientReqId("rid-1")
          ).attempt
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        val codes = err.errors.map(OperationError.code)
        assert(
          codes.contains("REQUIRES_LOGIN"),
          s"expected REQUIRES_LOGIN, got $codes"
        )
      case other => fail(s"expected REQUIRES_LOGIN, got: $other")

  test("ChangePassword as the actor rotates the user's hashedPassword"):
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          for
            createdEvents <- rt.invoke(
              RegisterUserHandler,
              RegisterUserCommand(email = Email.unsafe("bob@x.com"), hashedPassword = "old-hash"),
              clientReqId = ClientReqId("rid-1")
            )
            // Find the user's ref from the EntityCreated event.
            userRef <- IO.fromOption(
              createdEvents
                .collectFirst {
                  case ev: Event.EntityCreated if ev.entity == userEntity =>
                    RefTo[User](ev.ref.value)
                }
            )(new RuntimeException(s"no User created in: $createdEvents"))
            _ <- rt.invoke(
              ChangePasswordHandler,
              ChangePasswordCommand(newHashedPassword = "new-hash"),
              actor = Some(userRef),
              clientReqId = ClientReqId("rid-2")
            )
            db <- rt.state
          yield db
        }
    yield
      val credential = onlyRow(finalState, credentialEntity)
      assertEquals(
        credential.get("hashedPassword").flatMap(_.asString),
        Some("new-hash"),
        s"hashedPassword should be rotated, full row: $credential"
      )

  test("LinkOrCreateOAuthUser creates a password-less user with the external identity (new email)"):
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          rt.invoke(
            oauthHandler,
            LinkOrCreateOAuthUserCommand(
              email = Email.unsafe("oauth@x.com"),
              provider = "google",
              subjectId = "google-sub-1"
            ),
            clientReqId = ClientReqId("rid-1")
          ) *> rt.state
        }
    yield
      val user = onlyRow(finalState, userEntity)
      assertEquals(user.get("email").flatMap(_.asString), Some("oauth@x.com"))
      val credential = onlyRow(finalState, credentialEntity)
      assertEquals(
        credential.get("hashedPassword").flatMap(_.asString),
        None,
        s"OAuth-only user must have no password, full row: $credential"
      )
      val idents = identitiesOf(credential)
      assertEquals(idents.size, 1, s"expected one linked identity, full row: $credential")
      assertEquals(
        idents.head.hcursor.get[String]("provider").toOption,
        Some("google")
      )
      assertEquals(
        idents.head.hcursor.get[String]("subjectId").toOption,
        Some("google-sub-1")
      )

  test("LinkOrCreateOAuthUser links a 2nd provider onto an account that already has a social id"):
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          for
            // First social login (google) creates the user WITH a social identity — so its email is
            // now provider-verified and a second provider may auto-link onto it.
            _ <- rt.invoke(
              oauthHandler,
              LinkOrCreateOAuthUserCommand(
                email = Email.unsafe("dup@x.com"),
                provider = "google",
                subjectId = "g-1"
              ),
              clientReqId = ClientReqId("rid-1")
            )
            gh = LinkOrCreateOAuthUserCommand(
              email = Email.unsafe("dup@x.com"),
              provider = "github",
              subjectId = "gh-42"
            )
            _ <- rt.invoke(oauthHandler, gh, clientReqId = ClientReqId("rid-2"))
            // Repeat the github link — must be a no-op (no duplicate identity, no new user).
            _ <- rt.invoke(oauthHandler, gh, clientReqId = ClientReqId("rid-3"))
            db <- rt.state
          yield db
        }
    yield
      val users = finalState.getOrElse(userEntity, Map.empty)
      assertEquals(users.size, 1, s"link must reuse the existing user, got: $users")
      val credential = onlyRow(finalState, credentialEntity)
      val idents = identitiesOf(credential)
      assertEquals(
        idents.size,
        2,
        s"should carry both google + github, no dup, full row: $credential"
      )

  test("LinkOrCreateOAuthUser refuses a password-only account even under closed registration"):
    for
      opts <- freshOpts
      result <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              RegisterUserHandler,
              RegisterUserCommand(email = Email.unsafe("dup@x.com"), hashedPassword = "pw-hash"),
              clientReqId = ClientReqId("rid-1")
            )
            attempt <- rt
              .invoke(
                oauthHandler,
                LinkOrCreateOAuthUserCommand(
                  email = Email.unsafe("dup@x.com"),
                  provider = "github",
                  subjectId = "gh-42"
                ),
                clientReqId = ClientReqId("rid-2")
              )
              .attempt
          yield attempt
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        assert(err.errors.map(OperationError.code).contains("ACCOUNT_EXISTS"))
        FrameworkCatalog.assertRenders(
          OperationError.message(err.errors.head),
          "An account with this email already exists; sign in and link the provider from your account.",
          "Já existe uma conta com este e-mail; entre nela e vincule o provedor pela sua conta."
        )
      case other => fail(s"expected ACCOUNT_EXISTS, got: $other")

  test("LinkOrCreateOAuthUser refuses to adopt an unverified password account (open registration)"):
    // The takeover guard, enforced in `validate` (under the writer lock). Attacker pre-registered a
    // password account for the victim's email; the victim's later Google login must NOT be linked
    // into it.
    for
      opts <- freshOpts
      result <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              RegisterUserHandler,
              RegisterUserCommand(
                email = Email.unsafe("victim@x.com"),
                hashedPassword = "attacker-pw"
              ),
              clientReqId = ClientReqId("rid-1")
            )
            attempt <- rt
              .invoke(
                oauthHandler,
                LinkOrCreateOAuthUserCommand(
                  email = Email.unsafe("victim@x.com"),
                  provider = "google",
                  subjectId = "g-1"
                ),
                clientReqId = ClientReqId("rid-2")
              )
              .attempt
          yield attempt
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        assert(
          err.errors.map(OperationError.code).contains("ACCOUNT_EXISTS"),
          s"expected ACCOUNT_EXISTS, got ${err.errors.map(OperationError.code)}"
        )
      case other => fail(s"expected the link to be refused, got: $other")

  test("LinkOrCreateOAuthUser adopts a shell user (bootstrap seed) and keeps its scopes"):
    // The social-first-admin flow: a passwordless bootstrap creates a shell superuser (no
    // password, no identities); the operator's first Google login must adopt that row — link the
    // identity, keep the scopes — instead of being refused with ACCOUNT_EXISTS.
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              bootstrapHandler,
              BootstrapFirstAdminCommand(
                email = Email.unsafe("owner@x.com"),
                hashedPassword = None,
                scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin)),
                claimByScopes = false
              ),
              clientReqId = ClientReqId("rid-1")
            )
            _ <- rt.invoke(
              oauthHandler,
              LinkOrCreateOAuthUserCommand(
                email = Email.unsafe("owner@x.com"),
                provider = "google",
                subjectId = "g-owner"
              ),
              clientReqId = ClientReqId("rid-2")
            )
            db <- rt.state
          yield db
        }
    yield
      val inst = onlyRow(finalState, userEntity)
      val credential = onlyRow(finalState, credentialEntity)
      assertEquals(credential.get("hashedPassword").flatMap(_.asString), None)
      val idents = identitiesOf(credential)
      assertEquals(
        idents.size,
        1,
        s"identity must be linked onto the shell, full row: $credential"
      )
      val scopes = inst
        .get("scopes")
        .flatMap(_.as[PermissionScopes].toOption)
        .getOrElse(PermissionScopes.empty)
      assert(
        scopes.has(PermissionScope.MarcelAdmin),
        s"bootstrap-granted scopes must survive adoption, full row: $inst"
      )

  test("LinkOrCreateOAuthUser resolves by (provider, subjectId) even when the email changed"):
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              oauthHandler,
              LinkOrCreateOAuthUserCommand(
                email = Email.unsafe("old@x.com"),
                provider = "google",
                subjectId = "sub-stable"
              ),
              clientReqId = ClientReqId("rid-1")
            )
            // Same upstream account (same subjectId) returns later with a DIFFERENT email. Must
            // resolve to the SAME user by the stable identity key, not create a second one.
            _ <- rt.invoke(
              oauthHandler,
              LinkOrCreateOAuthUserCommand(
                email = Email.unsafe("new@x.com"),
                provider = "google",
                subjectId = "sub-stable"
              ),
              clientReqId = ClientReqId("rid-2")
            )
            db <- rt.state
          yield db
        }
    yield
      val users = finalState.getOrElse(userEntity, Map.empty)
      assertEquals(
        users.size,
        1,
        s"a provider email change must not split one upstream account into two users, got: $users"
      )

  // BootstrapFirstAdmin claim mode

  private val organizerScope = PermissionScope("Organizador")
  private val organizerScopes = PermissionScopes(Set(organizerScope))

  test("BootstrapFirstAdmin legacy mode (claimByScopes=false) refuses once ANY user exists"):
    for
      opts <- freshOpts
      result <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              RegisterUserHandler,
              RegisterUserCommand(email = Email.unsafe("participant@x.com"), hashedPassword = "h"),
              clientReqId = ClientReqId("rid-1")
            )
            attempt <- rt
              .invoke(
                bootstrapHandler,
                BootstrapFirstAdminCommand(
                  email = Email.unsafe("owner@x.com"),
                  hashedPassword = Some("owner-hash"),
                  scopes = organizerScopes,
                  claimByScopes = false
                ),
                clientReqId = ClientReqId("rid-2")
              )
              .attempt
          yield attempt
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        assert(err.errors.map(OperationError.code).contains("ALREADY_BOOTSTRAPPED"))
        // Two different sentences behind one code: whether the app is claimed by SCOPES or simply
        // has a first admin already is what the operator needs to be told apart.
        FrameworkCatalog.assertRenders(
          OperationError.message(err.errors.head),
          "The first admin already exists; bootstrap only works on an empty user table.",
          "O primeiro administrador já existe; o bootstrap só funciona com a tabela de usuários vazia."
        )
      case other => fail(s"expected ALREADY_BOOTSTRAPPED, got: $other")

  test("BootstrapFirstAdmin claim mode creates a new user with EXACTLY the declared scopes"):
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          rt.invoke(
            bootstrapHandler,
            BootstrapFirstAdminCommand(
              email = Email.unsafe("owner@x.com"),
              hashedPassword = Some("owner-hash"),
              scopes = organizerScopes,
              claimByScopes = true
            ),
            clientReqId = ClientReqId("rid-1")
          ) *> rt.state
        }
    yield
      val users = finalState.getOrElse(userEntity, Map.empty)
      assertEquals(users.size, 1, s"expected exactly 1 user, got: $users")
      val (_, inst) = users.head
      val scopes = inst
        .get("scopes")
        .flatMap(_.as[PermissionScopes].toOption)
        .getOrElse(PermissionScopes.empty)
      assertEquals(
        scopes,
        organizerScopes,
        s"claim mode must grant EXACTLY the declared scopes, not the full registry, got: $scopes"
      )

  test(
    "BootstrapFirstAdmin claim mode grants scopes onto an already-registered email, keeping its password"
  ):
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              RegisterUserHandler,
              RegisterUserCommand(
                email = Email.unsafe("owner@x.com"),
                hashedPassword = "already-set-hash"
              ),
              clientReqId = ClientReqId("rid-1")
            )
            _ <- rt.invoke(
              bootstrapHandler,
              BootstrapFirstAdminCommand(
                email = Email.unsafe("owner@x.com"),
                hashedPassword = Some("already-set-hash"),
                scopes = organizerScopes,
                claimByScopes = true
              ),
              clientReqId = ClientReqId("rid-2")
            )
            db <- rt.state
          yield db
        }
    yield
      val inst = onlyRow(finalState, userEntity)
      val credential = onlyRow(finalState, credentialEntity)
      assertEquals(
        credential.get("hashedPassword").flatMap(_.asString),
        Some("already-set-hash"),
        s"grant must keep the existing password: $credential"
      )
      val scopes = inst
        .get("scopes")
        .flatMap(_.as[PermissionScopes].toOption)
        .getOrElse(PermissionScopes.empty)
      assert(
        scopes.hasAll(organizerScope),
        s"grant must add the declared scopes onto the existing row, got: $scopes"
      )

  test("BootstrapFirstAdmin claim mode refuses a password-only account the hash does not match"):
    val email = Email.unsafe("owner@x.com")
    def claim(runtime: Runtime[IO, Unit, Unit, Unit], hashedPassword: Option[String], id: String) =
      runtime
        .invoke(
          bootstrapHandler,
          BootstrapFirstAdminCommand(email, hashedPassword, organizerScopes, claimByScopes = true),
          clientReqId = ClientReqId(id)
        )
        .attempt
    for
      opts <- freshOpts
      (refusals, finalState) <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              RegisterUserHandler,
              RegisterUserCommand(email, hashedPassword = "stranger-hash"),
              clientReqId = ClientReqId("rid-1")
            )
            withoutHash <- claim(rt, None, "rid-2")
            withOtherHash <- claim(rt, Some("builder-hash"), "rid-3")
            db <- rt.state
          yield (List(withoutHash, withOtherHash), db)
        }
    yield
      refusals.foreach {
        case Left(err: CommandRejectedError) =>
          assertEquals(
            err.errors.map(OperationError.code),
            List("ACCOUNT_OWNERSHIP_UNPROVEN")
          )
          FrameworkCatalog.assertRenders(
            OperationError.message(err.errors.head),
            "That email already has an account, and nothing proves it is yours — send that account's current password or use a different email.",
            "Esse e-mail já tem uma conta, e nada prova que ela é sua — envie a senha atual dessa conta ou use outro e-mail."
          )
        case other => fail(s"expected ACCOUNT_OWNERSHIP_UNPROVEN, got: $other")
      }
      assertEquals(
        onlyRow(finalState, userEntity).get("scopes").flatMap(_.as[PermissionScopes].toOption),
        Some(PermissionScopes.empty)
      )

  test("BootstrapFirstAdmin claim mode grants a provider-linked account without a password"):
    val email = Email.unsafe("owner@x.com")
    for
      opts <- freshOpts
      finalState <- Runtime
        .create(opts)
        .use { rt =>
          rt.invoke(
            oauthHandler,
            LinkOrCreateOAuthUserCommand(email, provider = "google", subjectId = "g-1"),
            clientReqId = ClientReqId("rid-1")
          ) *> rt.invoke(
            bootstrapHandler,
            BootstrapFirstAdminCommand(email, None, organizerScopes, claimByScopes = true),
            clientReqId = ClientReqId("rid-2")
          ) *> rt.state
        }
    yield assertEquals(
      onlyRow(finalState, userEntity).get("scopes").flatMap(_.as[PermissionScopes].toOption),
      Some(organizerScopes)
    )

  test("BootstrapFirstAdmin claim mode refuses once a user holds all declared scopes"):
    for
      opts <- freshOpts
      result <- Runtime
        .create(opts)
        .use { rt =>
          for
            _ <- rt.invoke(
              bootstrapHandler,
              BootstrapFirstAdminCommand(
                email = Email.unsafe("owner@x.com"),
                hashedPassword = Some("owner-hash"),
                scopes = organizerScopes,
                claimByScopes = true
              ),
              clientReqId = ClientReqId("rid-1")
            )
            // A second claim attempt, different email — must be refused because SOME user (owner@)
            // already holds every declared scope. Not keyed on Users.isEmpty.
            attempt <- rt
              .invoke(
                bootstrapHandler,
                BootstrapFirstAdminCommand(
                  email = Email.unsafe("other@x.com"),
                  hashedPassword = Some("other-hash"),
                  scopes = organizerScopes,
                  claimByScopes = true
                ),
                clientReqId = ClientReqId("rid-2")
              )
              .attempt
          yield attempt
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        assert(err.errors.map(OperationError.code).contains("ALREADY_BOOTSTRAPPED"))
        FrameworkCatalog.assertRenders(
          OperationError.message(err.errors.head),
          "The owner already exists — this app's first admin has already been set up.",
          "O dono já existe — o primeiro administrador deste app já foi configurado."
        )
      case other => fail(s"expected ALREADY_BOOTSTRAPPED, got: $other")

  test(
    "BootstrapFirstAdmin claim mode: a DISABLED scope holder neither counts as the owner nor " +
      "can be claimed onto (USER_DISABLED)"
  ):
    // A soft-disabled user can't log in through any surface, so it must not satisfy the claim
    // gate (the app would look claimed while nobody can actually own it) — and granting onto the
    // disabled row itself is refused: it would never flip `existsHoldingAll`, so every retry
    // would silently re-grant onto a dead account.
    object SeedDisabledOwner extends Migration[Any]:
      val date = java.time.LocalDate.of(2026, 7, 7)
      val slug = "seed_disabled_owner"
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
                email = Email.unsafe("disabled@x.com"),
                isActive = false,
                scopes = organizerScopes
              )
            )
            .draft
        )
    for
      opts <- freshOpts
      result <- Runtime
        .create(opts.copy(migrations = List(SeedDisabledOwner)))
        .use { rt =>
          for
            refused <- rt
              .invoke(
                bootstrapHandler,
                BootstrapFirstAdminCommand(
                  email = Email.unsafe("disabled@x.com"),
                  hashedPassword = Some("owner-hash"),
                  scopes = organizerScopes,
                  claimByScopes = true
                ),
                clientReqId = ClientReqId("rid-1")
              )
              .attempt
            // The disabled holder must NOT count as "already bootstrapped": claiming a fresh
            // email still goes through (this invoke failing would fail the test).
            _ <- rt.invoke(
              bootstrapHandler,
              BootstrapFirstAdminCommand(
                email = Email.unsafe("owner@x.com"),
                hashedPassword = Some("owner-hash"),
                scopes = organizerScopes,
                claimByScopes = true
              ),
              clientReqId = ClientReqId("rid-2")
            )
          yield refused
        }
    yield result match
      case Left(err: CommandRejectedError) =>
        assert(err.errors.map(OperationError.code).contains("USER_DISABLED"))
        FrameworkCatalog.assertRenders(
          OperationError.message(err.errors.head),
          "That email belongs to a disabled account — reactivate it or claim a different email.",
          "Esse e-mail pertence a uma conta desativada — reative-a ou use outro e-mail."
        )
      case other => fail(s"expected USER_DISABLED, got: $other")
