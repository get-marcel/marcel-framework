package marcel.test

import cats.effect.IO
import com.auth0.jwt.JWT
import com.auth0.jwt.algorithms.Algorithm
import marcel.auth.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.read.*
import marcel.runtime.*
import marcel.values.*
import marcel.appaccess.{AppMembership, MembershipStatus, NewAppMembership, RemovedFrom}
import marcel.auth.{BrokerConfig, Password, PasswordHash, EmailProofToken}
import marcel.effects.{Clock, ReadEffect, Random, SentEmail}

import java.net.URI
import java.security.KeyPairGenerator
import java.security.interfaces.{RSAPrivateKey, RSAPublicKey}
import java.time.{Instant, LocalDate}

object AuthTestSupport:

  private val brokerKeyPair =
    val generator = KeyPairGenerator.getInstance("RSA")
    generator.initialize(2048)
    generator.generateKeyPair()

  val broker: BrokerConfig =
    BrokerConfig(
      startUrl = "https://auth.test/oauth",
      issuer = "https://auth.test",
      publicKey = brokerKeyPair.getPublic.asInstanceOf[RSAPublicKey],
      expectedAudience = "app-under-test"
    )

  def brokerAssertion(provider: String, subjectId: String, email: String): String =
    JWT
      .create()
      .withIssuer(broker.issuer)
      .withAudience(broker.expectedAudience)
      .withClaim("provider", provider)
      .withClaim("subject", subjectId)
      .withClaim("email", email)
      .withExpiresAt(Instant.now().plusSeconds(60))
      .sign(Algorithm.RSA256(null, brokerKeyPair.getPrivate.asInstanceOf[RSAPrivateKey]))

  def deliverQueuedEffects[Ports](workers: Runtime.HandDrivenWorkers[Ports]): IO[Unit] =
    def ticks(remaining: Int): IO[Unit] =
      if remaining == 0 then IO.unit
      else workers.effectsOnly.tick.flatMap(_.fold(IO.unit)(_ => ticks(remaining - 1)))
    ticks(10)

  def resetTokenIn(mail: SentEmail): EmailProofToken =
    val link = mail.text.split("\\s+").find(_.contains("#token=")).get
    EmailProofToken(URI.create(link).getRawFragment.stripPrefix("token="))

object PasswordHashes:
  private val SaltAndDigestLength = 53

  /** A hash no password verifies against, distinct for each `label` of letters and digits. */
  def labelled(label: String): PasswordHash =
    PasswordHash
      .parse("$2a$12$" + label.padTo(SaltAndDigestLength, '.'))
      .getOrElse(sys.error(s"not a bcrypt label: $label"))

object SeededAccounts extends Migration[Any]:
  val date: LocalDate = LocalDate.of(2026, 10, 13)
  val slug = "seed_reset_accounts"

  val activeEmail: Email = Email.unsafe("seeded@x.com")
  val inactiveEmail: Email = Email.unsafe("gone@x.com")
  val passwordlessEmail: Email = Email.unsafe("shell@x.com")
  val passwordHash: PasswordHash =
    PasswordHash.parse(Password.hashUnsafe("seeded-password")).getOrElse(sys.error("hash"))

  override def run(using
      db: TypedDb[Any],
      clock: Clock,
      random: Random,
      cap: ReadEffect
  ): List[EventDraft] =
    val active = User.create(NewUser(email = activeEmail, isActive = true))
    val inactive = User.create(NewUser(email = inactiveEmail, isActive = false))
    val passwordless = User.create(NewUser(email = passwordlessEmail, isActive = true))
    List(
      active.draft,
      AppMembership
        .create(NewAppMembership(None, MembershipStatus.Active, Some(active.entity.id)))
        .draft,
      UserCredential
        .create(NewUserCredential(active.entity.id, Some(passwordHash.value)))
        .draft,
      inactive.draft,
      AppMembership
        .create(
          NewAppMembership(
            None,
            MembershipStatus.Removed(RemovedFrom.Active),
            Some(inactive.entity.id)
          )
        )
        .draft,
      UserCredential
        .create(NewUserCredential(inactive.entity.id, Some(passwordHash.value)))
        .draft,
      passwordless.draft,
      AppMembership
        .create(
          NewAppMembership(None, MembershipStatus.Active, Some(passwordless.entity.id))
        )
        .draft
    )
