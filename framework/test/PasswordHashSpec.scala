package marcel.test

import cats.effect.IO
import io.circe.syntax.*
import io.circe.{Codec, Encoder, Json}
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.auth.{Password, PasswordHash, PasswordHashError}
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles

class PasswordHashSpec extends CatsEffectSuite:

  private val plainPassword = "correct horse battery staple"
  private val encodedHash = Password.hashUnsafe(plainPassword)
  private val saltAndDigest = encodedHash.drop("$2a$12$".length)

  private val passwordHash: PasswordHash =
    PasswordHash.parse(encodedHash).fold(error => fail(error.toString), identity)

  test("parse accepts a real jBCrypt hash that Password.verify checks") {
    assertEquals(passwordHash.value, encodedHash)
    assert(Password.verify(plainPassword, passwordHash.value))
  }

  test("parse accepts costs from 04 to 30") {
    List("04", "10", "30").foreach { cost =>
      val hashWithCost = "$2a$" + cost + "$" + saltAndDigest
      assertEquals(PasswordHash.parse(hashWithCost).map(_.value), Right(hashWithCost))
    }
  }

  test("parse rejects strings that only resemble a bcrypt hash") {
    val lookalikeHashes = List(
      "",
      "hunter2",
      "$2a$12$short",
      "$2b$12$" + saltAndDigest,
      "$2y$12$" + saltAndDigest,
      "$2a$zz$" + saltAndDigest,
      "$2a$+4$" + saltAndDigest,
      "$2a$03$" + saltAndDigest,
      "$2a$31$" + saltAndDigest,
      "$2a$12x" + saltAndDigest,
      "$2a$12$" + "!" * 53,
      "$2a$" + "!" * 56,
      encodedHash + "$",
      encodedHash + "x",
      encodedHash.dropRight(1)
    )
    lookalikeHashes.foreach { lookalikeHash =>
      assertEquals(
        PasswordHash.parse(lookalikeHash),
        Left(PasswordHashError.NotBcrypt),
        lookalikeHash
      )
    }
  }

  test("codec round trips and rejects a non-bcrypt string") {
    assertEquals(passwordHash.asJson, Json.fromString(encodedHash))
    assertEquals(Json.fromString(encodedHash).as[PasswordHash], Right(passwordHash))
    assert(Json.fromString("hunter2").as[PasswordHash].isLeft)
  }

  test("toString never prints the hash") {
    assert(!passwordHash.toString.contains(encodedHash))
  }

  test("a PasswordHash field is declared sensitive") {
    val fields = summon[SensitiveArgFields[ResetArgs]]
    assertEquals(fields.names, Set("newHash"))
    assertEquals(fields.declared, Set("email", "newHash"))
  }

  final case class ResetArgs(email: String, newHash: PasswordHash) derives Codec.AsObject

  private object ResetSpec extends CommandSpec[Any, Unit, ResetArgs, Unit]:
    override val name: CommandName = CommandName("resetPassword")
    def access: AccessRule[Any, Unit, ResetArgs, Unit] = AccessRule.public[Any, ResetArgs]
    def validate(args: ResetArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ResetArgs, db: TypedDb[Any]) = Nil

  private object Reset extends PureHandler[Any, Unit, ResetArgs](ResetSpec)

  test("a PasswordHash command arg is redacted in CommandInvoked.args") {
    for
      databasePath <- IO(JFiles.createTempDirectory("password-hash-spec-").resolve("app.db"))
      options = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        dbPath = databasePath,
        entities = Nil,
        ports = (),
        handlers = List(Reset)
      )
      invokedEvents <- Runtime.create(options).use { runtime =>
        runtime.invoke(
          Reset,
          ResetArgs("a@example.com", passwordHash),
          clientReqId = ClientReqId("reset-1")
        )
      }
      persistedEvents <- EventStore.readAll(databasePath)
    yield
      val invokedArgs = invokedEvents
        .collectFirst { case invoked: Event.CommandInvoked => invoked.args }
        .getOrElse(fail(s"no CommandInvoked in $invokedEvents"))
      assertEquals(invokedArgs.get("email"), Some(Json.fromString("a@example.com")))
      val placeholder = invokedArgs.get("newHash").flatMap(_.asString).getOrElse("")
      assert(placeholder.startsWith("<redacted:") && placeholder.endsWith(">"), placeholder)
      assert(
        !persistedEvents.toString.contains(encodedHash),
        "stored hash leaked into the event log"
      )
  }
