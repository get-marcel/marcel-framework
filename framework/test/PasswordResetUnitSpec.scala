package marcel.test

import cats.effect.IO
import io.circe.Encoder
import marcel.auth.*
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.appaccess.{ApplicationOutcome, LinkCounter, MembershipStatus, RemovedFrom}
import marcel.auth.{
  AuthConfig,
  NewPassword,
  NewPasswordError,
  Password,
  PasswordHash,
  PasswordResetLink,
  PasswordResetSettings,
  PasswordResetCredentialState,
  PasswordResetToken,
  ResetLinkError,
  PasswordResetProofKey,
  ResetLinkRejection,
  EmailProofToken,
  ResettableAccounts
}
import marcel.effects.{
  CommandPortRegistry,
  FakeEmailSender,
  FrameworkEffectPorts,
  FrameworkEffects,
  PasswordResetEmail
}
import marcel.i18n.{I18nCatalogs, Locales, TestMessages}
import marcel.testkit.{TestDb, TestRow, row}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.time.{Duration, Instant}

class PasswordResetUnitSpec extends CatsEffectSuite:

  private def publicUrl(raw: String): AppPublicUrl =
    AppPublicUrl.parse(raw).getOrElse(fail(s"public url $raw"))

  private val resetLink = "https://app.example.com/auth/reset-password#token=abc.def"
  private val linkLifetime = Duration.ofHours(1)

  private val authSecret = Array.tabulate[Byte](64)(index => index.toByte)

  private def linkKey: PasswordResetProofKey =
    PasswordResetProofKey.derive(authSecret).getOrElse(fail("key"))

  private def settingsOf(
      secret: Array[Byte] = authSecret,
      emailPorts: FrameworkEffectPorts = FrameworkEffectPorts(new FakeEmailSender)
  ): PasswordResetSettings =
    PasswordResetSettings.of(
      RuntimeOptions[Unit, Unit, Unit](
        dbPath = JFiles.createTempFile("password-reset-settings-", ".db"),
        entities = Nil,
        commandPorts = CommandPortRegistry(()),
        ports = (),
        frameworkEffects =
          FrameworkEffects.production(emailPorts, AppAccessFixtures.invitationLinks),
        appPublicUrl = publicUrl("https://app.example.com"),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        authConfig = AuthConfig(secret = secret),
        startJobWorker = false
      )
    )

  test("settings are available with a secret and platform email, carrying the public URL"):
    settingsOf() match
      case PasswordResetSettings.Available(_, settingsUrl) =>
        assertEquals(settingsUrl, publicUrl("https://app.example.com"))
      case other => fail(s"expected Available, got $other")

  test("settings are unavailable without a secret, and only link without platform email"):
    assertEquals(settingsOf(secret = Array.emptyByteArray), PasswordResetSettings.Unavailable)
    settingsOf(emailPorts = FrameworkEffectPorts.unconfigured) match
      case PasswordResetSettings.WithoutEmail(_, settingsUrl) =>
        assertEquals(settingsUrl, publicUrl("https://app.example.com"))
      case other => fail(s"expected WithoutEmail, got $other")

  test("the reset link carries the token in the fragment, never the query"):
    val link =
      PasswordResetLink.of(publicUrl("https://app.example.com"), EmailProofToken("abc.def"))
    assertEquals(link, resetLink)
    assertEquals(java.net.URI.create(link).getRawQuery, null)

  test("the reset link keeps a path prefix of the public URL"):
    val link =
      PasswordResetLink.of(publicUrl("https://example.com/apps/salon"), EmailProofToken("t"))
    assertEquals(link, "https://example.com/apps/salon/auth/reset-password#token=t")

  test("every link error round-trips through its rejection"):
    ResetLinkError.values.foreach { linkError =>
      val rejection = ResetLinkRejection.error(linkError)
      assertEquals(OperationError.code(rejection), ResetLinkError.wireName(linkError))
      assertEquals(ResetLinkRejection.linkErrorOf(List(rejection)), Some(linkError))
    }

  test("rejections that are not about a link name no link error"):
    val unrelated = OperationError.Form("OTHER", TestMessages.text("nope"))
    assertEquals(ResetLinkRejection.linkErrorOf(List(unrelated)), None)
    assertEquals(ResetLinkRejection.linkErrorOf(Nil), None)

  test("the email carries the link, the lifetime and the app's language"):
    val english = I18nCatalogs.empty(Locales.frameworkDefault).default
    val email = PasswordResetEmail.render(english, resetLink, linkLifetime)
    assertEquals(email.subject, "Reset your password")
    assert(email.text.contains(resetLink), email.text)
    assert(email.text.contains("valid for 1 h"), email.text)
    assert(email.html.render.contains(s"""href="$resetLink""""), email.html.render)
    assert(email.html.render.contains("valid for 1 h"), email.html.render)

  test("the email states the lifetime it was given"):
    val english = I18nCatalogs.empty(Locales.frameworkDefault).default
    val email = PasswordResetEmail.render(english, resetLink, Duration.ofHours(3))
    assert(email.text.contains("valid for 3 h"), email.text)

  test("the email is translated for a translated app"):
    for
      directory <- IO(JFiles.createTempDirectory("password-reset-email-i18n-"))
      loaded <- I18nCatalogs.load(directory, Locales.frameworkDefault)
    yield
      val catalogs = loaded.fold(error => fail(error.render), identity)
      val email = PasswordResetEmail.render(catalogs.default, resetLink, linkLifetime)
      assertEquals(email.subject, "Redefinir sua senha")
      assert(email.text.contains("válido por 1 h"), email.text)
      assert(email.text.contains(resetLink), email.text)

  test("a new password needs the minimum length and not a character less"):
    val minimum = "a" * NewPassword.MinLength
    assertEquals(NewPassword.parse(minimum).map(_.value), Right(minimum))
    assertEquals(NewPassword.parse(minimum.dropRight(1)), Left(NewPasswordError.TooShort))
    assertEquals(NewPassword.parse(""), Left(NewPasswordError.TooShort))

  test("a new password never prints its text"):
    val password = NewPassword.parse("correct-horse").getOrElse(fail("password"))
    assert(!password.toString.contains("correct-horse"), password.toString)

  test("hashing a new password gives a hash that verifies it and only it"):
    val password = NewPassword.parse("correct-horse").getOrElse(fail("password"))
    val passwordHash = Password.hashed(password)
    assert(Password.verify("correct-horse", passwordHash.value))
    assert(!Password.verify("wrong-horse-x", passwordHash.value))

  private final case class Accounts(
      db: TypedDb[Any],
      active: RefTo[User],
      inactive: RefTo[User],
      passwordless: RefTo[User]
  )

  private def withSeededAccounts[A](use: Accounts => A): IO[A] =
    val opts = RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = JFiles.createTempFile("password-reset-accounts-", ".db"),
      entities = Nil,
      commandPorts = CommandPortRegistry(()),
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      migrations = List(SeededAccounts),
      startJobWorker = false
    )
    Runtime.create(opts).use(_.state.map(rowsInMemory)).map { rawDb =>
      given db: TypedDb[Any] = TypedDb.detached[Any](rawDb)
      def idOf(email: Email): RefTo[User] =
        Users.findByEmail(email).map(_.id).getOrElse(fail(s"no user ${email.value}"))
      use(
        Accounts(
          db,
          idOf(SeededAccounts.activeEmail),
          idOf(SeededAccounts.inactiveEmail),
          idOf(SeededAccounts.passwordlessEmail)
        )
      )
    }

  private val issuedAt = Instant.parse("2026-10-13T10:00:00Z")
  private val expiresAt = issuedAt.plus(linkLifetime)

  private def tokenFor(
      userId: RefTo[User],
      passwordHash: PasswordHash = SeededAccounts.passwordHash,
      expiringAt: Instant = expiresAt
  ): EmailProofToken =
    PasswordResetToken.sign(
      userId,
      SeededAccounts.activeEmail,
      expiringAt,
      PasswordResetCredentialState.WithPassword(passwordHash),
      linkKey
    )

  test("eligible accounts are found with their credential state"):
    withSeededAccounts { accounts =>
      given TypedDb[Any] = accounts.db
      val found = ResettableAccounts.findByEmail(SeededAccounts.activeEmail)
      assertEquals(found.map(_._1.id), Some(accounts.active))
      assertEquals(
        found.map(_._2),
        Some(PasswordResetCredentialState.WithPassword(SeededAccounts.passwordHash))
      )
      assertEquals(
        ResettableAccounts.findByEmail(SeededAccounts.passwordlessEmail).map(_._2),
        Some(PasswordResetCredentialState.WithoutPassword)
      )
    }

  test("inactive and unknown emails find no eligible account"):
    withSeededAccounts { accounts =>
      given TypedDb[Any] = accounts.db
      assertEquals(ResettableAccounts.findByEmail(SeededAccounts.inactiveEmail), None)
      assertEquals(ResettableAccounts.findByEmail(Email.unsafe("nobody@x.com")), None)
    }

  test("a credential state is only known for an eligible account"):
    withSeededAccounts { accounts =>
      given TypedDb[Any] = accounts.db
      assertEquals(
        ResettableAccounts.credentialStateOf(accounts.active),
        Some(PasswordResetCredentialState.WithPassword(SeededAccounts.passwordHash))
      )
      assertEquals(ResettableAccounts.credentialStateOf(accounts.inactive), None)
      assertEquals(
        ResettableAccounts.credentialStateOf(accounts.passwordless),
        Some(PasswordResetCredentialState.WithoutPassword)
      )
      assertEquals(ResettableAccounts.credentialStateOf(RefTo[User]("missing")), None)
    }

  test("an OAuth-only credential is passwordless and a malformed password hash is not"):
    import AppAccessFixtures.*
    val user = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(member))
    )
    def credentialState(hashedPassword: Option[String]): Option[PasswordResetCredentialState] =
      val credential = UserCredential(
        RefTo("credential-sam"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        user.id,
        hashedPassword,
        List(ExternalIdentity("google", "google-sam"))
      )
      given TypedDb[(credentials: UserCredential)] = TestDb.of[(credentials: UserCredential)](
        row(user),
        row(credential),
        row(membershipRow(MembershipStatus.Active))
      )
      ResettableAccounts.credentialStateOf(user.id)
    assertEquals(credentialState(None), Some(PasswordResetCredentialState.WithoutPassword))
    assertEquals(credentialState(Some("not-a-bcrypt-hash")), None)

  test("password reset follows membership standing, not the User's active flag"):
    import AppAccessFixtures.*
    val disabled = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      false,
      PermissionScopes(Set(member))
    )
    val credential = UserCredential(
      RefTo("credential-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      disabled.id,
      Some(SeededAccounts.passwordHash.value),
      Nil
    )
    def resettable(rows: Seq[TestRow]): Boolean =
      given TypedDb[(credentials: UserCredential)] =
        TestDb.of[(credentials: UserCredential)]((row(disabled) :: row(credential) :: rows.toList)*)
      ResettableAccounts.credentialStateOf(disabled.id).isDefined
    def withStatus(status: MembershipStatus): Boolean =
      resettable(List(row(membershipRow(status).copy(email = None, userId = Some(disabled.id)))))
    val invitation =
      MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, appliedAt)
    assertEquals(
      List(
        withStatus(MembershipStatus.Active),
        withStatus(invitation),
        withStatus(MembershipStatus.AwaitingApproval(appliedAt)),
        withStatus(MembershipStatus.Removed(RemovedFrom.Active)),
        resettable(List(row(applicationRow("a1", ApplicationOutcome.Declined(decision))))),
        resettable(List(row(blockedApplication))),
        resettable(Nil)
      ),
      List(true, true, true, false, false, false, false)
    )

  test("password reset eligibility follows User ID after an address change and reuse"):
    import AppAccessFixtures.*
    val changedEmail = Email.unsafe("sam-changed@example.com")
    val original =
      User(
        RefTo("user-sam"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        changedEmail,
        true,
        PermissionScopes(Set(member))
      )
    val successor = User(
      RefTo("user-successor"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes.empty
    )
    val originalMembership = membershipRow(MembershipStatus.Removed(RemovedFrom.Active))
    val successorMembership = membershipRow(MembershipStatus.Active)
      .copy(id = RefTo("membership-successor"), userId = Some(successor.id))
    given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](
      row(original),
      row(successor),
      row(originalMembership),
      row(successorMembership)
    )
    assertEquals(ResettableAccounts.credentialStateOf(original.id), None)
    assertEquals(ResettableAccounts.findByEmail(changedEmail), None)
    assertEquals(
      ResettableAccounts.credentialStateOf(successor.id),
      Some(PasswordResetCredentialState.WithoutPassword)
    )
    assertEquals(ResettableAccounts.findByEmail(sam).map(_._1.id), Some(successor.id))

  test("a link resolves to its user while valid"):
    withSeededAccounts { accounts =>
      assertEquals(
        ResettableAccounts.resolveLink(tokenFor(accounts.active), issuedAt, linkKey)(using
          accounts.db
        ),
        Right(accounts.active)
      )
    }

  test("a link is rejected as invalid, expired or used, in that order of precedence"):
    withSeededAccounts { accounts =>
      def resolved(token: EmailProofToken, now: Instant = issuedAt) =
        ResettableAccounts.resolveLink(token, now, linkKey)(using accounts.db)
      val otherHash =
        PasswordHash.parse(Password.hashUnsafe("another-password")).getOrElse(fail("hash"))
      val foreignKey = PasswordResetProofKey
        .derive(Array.fill[Byte](64)(9))
        .getOrElse(fail("key"))
      assertEquals(
        resolved(
          PasswordResetToken
            .sign(
              accounts.active,
              SeededAccounts.activeEmail,
              expiresAt,
              PasswordResetCredentialState.WithPassword(SeededAccounts.passwordHash),
              foreignKey
            )
        ),
        Left(ResetLinkError.Invalid)
      )
      assertEquals(resolved(EmailProofToken("garbage")), Left(ResetLinkError.Invalid))
      assertEquals(resolved(tokenFor(accounts.inactive)), Left(ResetLinkError.Invalid))
      assertEquals(resolved(tokenFor(accounts.passwordless)), Left(ResetLinkError.Used))
      assertEquals(
        resolved(tokenFor(accounts.inactive), expiresAt.plusSeconds(1)),
        Left(ResetLinkError.Invalid)
      )
      assertEquals(
        resolved(tokenFor(accounts.active), expiresAt.plusSeconds(1)),
        Left(ResetLinkError.Expired)
      )
      assertEquals(
        resolved(tokenFor(accounts.active, passwordHash = otherHash)),
        Left(ResetLinkError.Used)
      )
    }
