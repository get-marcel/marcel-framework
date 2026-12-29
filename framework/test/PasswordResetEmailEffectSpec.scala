package marcel.test

import cats.effect.IO
import io.circe.Encoder
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.async.*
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
import marcel.appaccess.{AppMembership, MembershipStatus, NewAppMembership, RemovedFrom}
import marcel.auth.{
  EmailProofToken,
  Password,
  PasswordResetProofKey,
  PasswordLinkDelivery,
  PasswordLinks,
  PasswordResetSettings,
  RequestPasswordResetCommand,
  ResettableAccounts
}
import marcel.effects.*
import marcel.i18n.{I18nCatalogs, Locales}
import marcel.testkit.{TestDb, TestRow, row}
import munit.CatsEffectSuite

import java.net.URI
import java.nio.file.Files as JFiles
import java.time.Instant

class PasswordResetEmailEffectSpec extends CatsEffectSuite:

  private val builder = User(
    RefTo("user-builder"),
    Instant.ofEpochMilli(1L),
    Instant.ofEpochMilli(1L),
    Email.unsafe("builder@x.com"),
    true,
    PermissionScopes.empty
  )
  private val expiresAt = Instant.parse("2026-10-21T16:00:00Z")
  private val proofKey = PasswordResetProofKey
    .derive(Array.tabulate[Byte](64)(_.toByte))
    .getOrElse(fail("proof key"))
  private val firstPasswordHandler = new MarcelFirstPasswordEmailHandler(
    PasswordResetSettings.Enabled(
      PasswordLinks(proofKey, AppPublicUrl.forScenarios),
      PasswordLinkDelivery.ByEmail
    )
  )

  private def firstPasswordRequest(expiry: Instant = expiresAt) =
    MarcelFirstPasswordEmailRequested(builder.email, builder.id, expiry)

  private def firstPasswordDb(
      membershipStatus: MembershipStatus = MembershipStatus.Active,
      hashedPassword: Option[String] = None
  ): TypedDb[(credentials: UserCredential)] =
    val membership = AppMembership(
      RefTo("membership-builder"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      None,
      membershipStatus,
      Some(builder.id)
    )
    val credential = hashedPassword.map(password =>
      UserCredential(
        RefTo("credential-builder"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        builder.id,
        Some(password),
        Nil
      )
    )
    val rows: List[TestRow] = List(row(builder), row(membership)) ++ credential.map(row(_))
    TestDb.of[(credentials: UserCredential)](rows*)

  private def effectCtx(startedAt: Instant) =
    EffectCtx(
      trackedEffectId = RefTo("effect-first-password"),
      attemptNumber = 1,
      startedAt = startedAt,
      principal = JobPrincipal.unprivilegedSystem,
      providerIdempotencyKey = Some("effect-first-password"),
      i18n = I18nCatalogs.sourceOnly(Locales.frameworkDefault)
    )

  private object SeedAna extends Migration[Any]:
    val date = java.time.LocalDate.of(2026, 10, 13)
    val slug = "seed_ana"
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] =
      val ana = User.create(NewUser(email = Email.unsafe("ana@x.com"), isActive = true))
      List(
        ana.draft,
        AppMembership
          .create(NewAppMembership(None, MembershipStatus.Active, Some(ana.entity.id)))
          .draft,
        UserCredential
          .create(NewUserCredential(ana.entity.id, Some(Password.hashUnsafe("old-password"))))
          .draft
      )

  private def effectAfterRequest(sender: EmailSender): IO[TrackedEffect] =
    val opts = RuntimeOptions[Unit, Unit, Unit](
      dbPath = JFiles.createTempFile("password-reset-effect-", ".db"),
      entities = Nil,
      commandPorts = CommandPortRegistry(()),
      ports = (),
      frameworkEffects = FrameworkEffects
        .production(FrameworkEffectPorts(sender), AppAccessFixtures.invitationLinks),
      appPublicUrl = AppPublicUrl.forScenarios,
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      migrations = List(SeedAna),
      startJobWorker = false
    )
    Runtime.create(opts).use { runtime =>
      val workers = Runtime.handDrivenWorkers(runtime, opts, WallClock.now)
      for
        _ <- runtime.invokeByName(
          RequestPasswordResetCommand.name,
          Encoder[RequestPasswordResetCommand].apply(
            RequestPasswordResetCommand(
              Email.unsafe("ana@x.com"),
              Instant.now().plus(PasswordResetSettings.LinkLifetime)
            )
          ),
          clientReqId = ClientReqId("request-reset")
        )
        _ <- AuthTestSupport.deliverQueuedEffects(workers)
        state <- runtime.state
      yield state
        .getOrElse(EntityName("trackedEffect"), Map.empty)
        .values
        .toList
        .flatMap(row => TrackedEffectCodec.decodeFromMap(row).toOption)
        .head
    }

  test("a frozen framework-47 reset intent decodes but cannot send an unbound proof"):
    val frozenPayload = """{
      "to": "ana@x.com",
      "resetLink": "https://app.example.com/auth/reset-password#token=old-proof"
    }"""
    val request = decode[MarcelPasswordResetEmailRequested](frozenPayload)
      .fold(error => fail(error.getMessage), identity)
    assertEquals(request.to, Email.unsafe("ana@x.com"))
    assertEquals(request.resetLink, "https://app.example.com/auth/reset-password#token=old-proof")
    assertEquals(request.userId, None)
    given TypedDb[Any] = TypedDb.detached[Any](Map.empty)
    assertEquals(
      new MarcelPasswordResetEmailHandler().currentGuard(request),
      CurrentGuard.Skip("the password reset recipient changed or is unbound")
    )

  test("a reset intent round trips its requested User and checks the current recipient"):
    val user = User(
      RefTo("user-ana"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      Email.unsafe("ana@x.com"),
      true,
      PermissionScopes.empty
    )
    val request = MarcelPasswordResetEmailRequested(
      user.email,
      "https://app.example.com/auth/reset-password#token=proof",
      Some(user.id)
    )
    assertEquals(request.asJson.as[MarcelPasswordResetEmailRequested], Right(request))
    given TypedDb[EmptyTuple] = marcel.testkit.TestDb.of[EmptyTuple](marcel.testkit.row(user))
    val handler = new MarcelPasswordResetEmailHandler
    assertEquals(handler.currentGuard(request), CurrentGuard.Proceed)
    assertEquals(
      handler.currentGuard(request.copy(to = Email.unsafe("someone-else@x.com"))),
      CurrentGuard.Skip("the password reset recipient changed or is unbound")
    )

  test("the reset email is requested for the account and sent through the platform port"):
    val sender = new FakeEmailSender
    for effect <- effectAfterRequest(sender)
    yield
      assertEquals(effect.effectType, "MarcelPasswordResetEmailRequested")
      assert(effect.status.isInstanceOf[EffectStatus.Sent], effect.status.toString)
      assertEquals(sender.sent.map(_.to.value), List("ana@x.com"))

  test("a provider refusal settles the email effect as Failed after one attempt"):
    val sender =
      new ScriptedEmailSender(
        List(Left(PortFailure.Known(EmailError.Other("restricted_api_key", "refused"))))
      )
    for effect <- effectAfterRequest(sender)
    yield
      assertEquals(effect.attempts.size, 1)
      assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)

  test("an idempotency conflict settles the email effect as Failed with an unknown outcome"):
    val sender = new ScriptedEmailSender(
      List(Left(PortFailure.KeyConflict("conflict")))
    )
    for effect <- effectAfterRequest(sender)
    yield
      assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
      assert(
        effect.attempts.lastOption
          .flatMap(_.outcome)
          .exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]),
        effect.attempts.toString
      )

  test("a first-password email skips a changed recipient"):
    given TypedDb[(credentials: UserCredential)] = firstPasswordDb()
    val request = firstPasswordRequest().copy(to = Email.unsafe("changed@x.com"))
    assertEquals(firstPasswordHandler.currentGuard(firstPasswordRequest()), CurrentGuard.Proceed)
    assertEquals(
      firstPasswordHandler.currentGuard(request),
      CurrentGuard.Skip("the first-password recipient changed or already has a password")
    )

  test("a first-password email skips an account that gained a password"):
    given TypedDb[(credentials: UserCredential)] = firstPasswordDb(
      hashedPassword = Some(Password.hashUnsafe("existing-password"))
    )
    assertEquals(
      firstPasswordHandler.currentGuard(firstPasswordRequest()),
      CurrentGuard.Skip("the first-password recipient changed or already has a password")
    )

  test("a first-password email skips an account that can no longer reset its password"):
    given TypedDb[(credentials: UserCredential)] = firstPasswordDb(
      membershipStatus = MembershipStatus.Removed(RemovedFrom.Active)
    )
    assertEquals(
      firstPasswordHandler.currentGuard(firstPasswordRequest()),
      CurrentGuard.Skip("the first-password recipient changed or already has a password")
    )

  test("a first-password email refuses a request that expired before delivery"):
    assertEquals(
      firstPasswordHandler.message(firstPasswordRequest(), effectCtx(expiresAt)),
      Left(FrameworkEmailError.LinkExpired)
    )

  test("a first-password email refuses the fractional remainder lost by its proof"):
    val fractionalExpiry = expiresAt.plusMillis(500)
    assertEquals(
      firstPasswordHandler.message(
        firstPasswordRequest(fractionalExpiry),
        effectCtx(expiresAt.plusMillis(250))
      ),
      Left(FrameworkEmailError.LinkExpired)
    )

  test("a first-password email carries a proof that resolves for the current account"):
    given TypedDb[(credentials: UserCredential)] = firstPasswordDb()
    val startedAt = expiresAt.minusSeconds(1)
    val message = firstPasswordHandler
      .message(firstPasswordRequest(), effectCtx(startedAt))
      .fold(error => fail(error.toString), identity)
    val link = message.text.split("\\s+").find(_.contains("#token=")).getOrElse(fail("link"))
    val token = EmailProofToken(URI.create(link).getRawFragment.stripPrefix("token="))
    assertEquals(message.to, builder.email)
    assertEquals(
      ResettableAccounts.resolveLink(token, startedAt, proofKey),
      Right(builder.id)
    )
