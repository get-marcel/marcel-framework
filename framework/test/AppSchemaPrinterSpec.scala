package marcel.test

import cats.effect.IO
import marcel.boot.*
import marcel.policy.*
import marcel.schema.*
import marcel.server.*
import marcel.auth.AuthConfig
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

import java.nio.file.Files

class AppSchemaPrinterSpec extends CatsEffectSuite:

  test("withSecretsUnbound marks every secret absent and keeps the rest of the document"):
    val bound = SchemaDoc(
      entities = Nil,
      commands = List(SchemaCommandDoc("AddTask")),
      secrets = List(
        SchemaSecretDoc("API_KEY", "key", present = true, masked = true),
        SchemaSecretDoc("FROM", "from", present = false, masked = false)
      ),
      presenceTimeoutMs = 45000
    )
    assertEquals(
      bound.withSecretsUnbound,
      SchemaDoc(
        entities = Nil,
        commands = List(SchemaCommandDoc("AddTask")),
        secrets = List(
          SchemaSecretDoc("API_KEY", "key", present = false, masked = true),
          SchemaSecretDoc("FROM", "from", present = false, masked = false)
        ),
        presenceTimeoutMs = 45000
      )
    )

  test("document describes the app's declarations with no secret bound"):
    IO.blocking(Files.createTempFile("app-schema-printer-spec-", ".db")).map { dbPath =>
      val opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = dbPath,
        entities = Nil,
        ports = (),
        handlers = Nil,
        queries = Nil,
        authConfig = AuthConfig.randomEphemeral(),
        access = AppAccessFixtures.openSignUpAccess,
        declaredSecrets = List(Secret("API_KEY", "key"))
      )
      assertEquals(
        AppSchemaPrinter.document(opts),
        SchemaDoc(
          entities = Nil,
          commands = Nil,
          secrets = List(SchemaSecretDoc("API_KEY", "key", present = false, masked = true)),
          presenceTimeoutMs = opts.presenceTimeout.toMillis
        )
      )
    }
