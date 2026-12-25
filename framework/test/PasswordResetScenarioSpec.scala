package marcel.simulator

import io.circe.Encoder
import marcel.auth.*
import marcel.boot.*
import marcel.entity.*
import marcel.policy.*
import marcel.server.*
import marcel.values.*
import marcel.effects.{
  Clock,
  CommandPortRegistry,
  FrameworkEffectPorts,
  FrameworkEffects,
  SystemClock
}
import marcel.auth.{
  Password,
  PasswordHash,
  PasswordResetSettings,
  RequestPasswordResetCommand,
  ResetPasswordCommand
}
import marcel.test.{AppAccessFixtures, AuthTestSupport}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.time.Instant

class PasswordResetScenarioSpec extends CatsEffectSuite:

  case class EmptySchema()

  final case class ClockPorts(clock: Clock = SystemClock)

  private val options: RuntimeOptions[Unit, ClockPorts, ClockPorts] =
    RuntimeOptions[Unit, ClockPorts, ClockPorts](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = JFiles.createTempFile("password-reset-scenario-", ".db"),
      entities = Nil,
      commandPorts = CommandPortRegistry(ClockPorts()),
      ports = ClockPorts(),
      frameworkEffects = FrameworkEffects.production(
        FrameworkEffectPorts.unconfigured,
        AppAccessFixtures.invitationLinks
      ),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      startJobWorker = false
    )

  private val newPassword = "a-brand-new-password"

  test("forgot, mail, reset: the new password is stored and the link is spent"):
    Scenario
      .ofOptions[EmptySchema](options)
      .register("ana@x.com", as = "ana")
      .command(
        "ana",
        RequestPasswordResetCommand(
          Email.unsafe("ana@x.com"),
          Instant.now().plus(PasswordResetSettings.LinkLifetime)
        )
      )
      .drainEffects()
      .expect("one mail went to ana with a fragment link")(world =>
        assertEquals(world.ports.emailSender.sent.map(_.to.value), List("ana@x.com"))
        assert(
          world.ports.emailSender.sent.head.text
            .contains("https://scenario.marcel.test/auth/reset-password#token=")
        )
      )
      .commandWith("ana")(world =>
        ResetPasswordCommand(
          AuthTestSupport.resetTokenIn(world.ports.emailSender.sent.last),
          PasswordHash.parse(Password.hashUnsafe(newPassword)).getOrElse(fail("hash"))
        )
      )
      .expect("the credential now verifies the new password")(world =>
        val user = Users.findByEmail(Email.unsafe("ana@x.com"))(using world.db).get
        val storedHash = UserCredentials.passwordHashOf(user.id)(using world.db).get
        assert(Password.verify(newPassword, storedHash))
      )
      .commandWithExpecting("ana", ExpectedOutcome.RejectedWith("RESET_LINK_USED"))(world =>
        ResetPasswordCommand(
          AuthTestSupport.resetTokenIn(world.ports.emailSender.sent.last),
          PasswordHash.parse(Password.hashUnsafe("another-password")).getOrElse(fail("hash"))
        )
      )
      .run()
      .void
