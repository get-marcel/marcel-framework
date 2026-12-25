package marcel.test

import io.circe.{Codec, Encoder}
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.effects.{Clock, CommandPortRegistry}

import java.nio.file.Files as JFiles
import munit.CatsEffectSuite

/** Boot wiring: the runtime's handlers map is built with `toMap` (last wins), so a command-name
  * collision would silently route commands to the wrong handler. Two flavors are guarded at boot:
  *   - an app handler shadowing a framework system handler (RegisterUser / ChangePassword) — the
  *     shadow would lose `system = true` and break auth writes to the `User` entity;
  *   - two app handlers sharing a command name — one of them silently wins.
  *
  * Both must crash `Runtime.create` with a message naming the offending handler(s).
  */
class HandlerNameCollisionSpec extends CatsEffectSuite:

  final case class DummyArgs(value: String) derives Codec.AsObject

  private def specNamed(n: String): CommandSpec[Any, Unit, DummyArgs, Unit] =
    new CommandSpec[Any, Unit, DummyArgs, Unit]:
      override val name: CommandName = CommandName(n)
      def access: AccessRule[Any, Unit, DummyArgs, Unit] = AccessRule.public[Any, DummyArgs]
      def validate(args: DummyArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: DummyArgs, db: TypedDb[Any]) = Nil

  private def handlerNamed(n: String): CommandHandler[Any, Unit, Any, DummyArgs, Any] =
    pureHandler(specNamed(n))

  private def optsWith(
      handlers: List[CommandHandler[Any, Unit, Any, DummyArgs, Any]]
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      dbPath = JFiles.createTempFile("handler-collision-", ".db"),
      entities = Nil,
      ports = (),
      handlers = handlers
    )

  private def assertBootFails(
      opts: RuntimeOptions[Unit, Unit, Unit]
  )(check: String => Unit) =
    Runtime.create(opts).use(_.state).attempt.map {
      case Left(err) =>
        val msg = err.getMessage
        assert(
          msg.contains("command handler name check failed"),
          s"boot error should say the handler name check failed, got: $msg"
        )
        check(msg)
      case Right(_) => fail("boot should have rejected the handler name collision")
    }

  test("boot fails when an app handler shadows the RegisterUser system handler"):
    assertBootFails(optsWith(List(handlerNamed("RegisterUser")))) { msg =>
      assert(msg.contains("'RegisterUser'"), s"boot error should name the handler, got: $msg")
      assert(
        msg.contains("framework system handler"),
        s"boot error should say it collides with a system handler, got: $msg"
      )
    }

  test("boot fails when an app handler shadows the ChangePassword system handler"):
    assertBootFails(optsWith(List(handlerNamed("ChangePassword")))) { msg =>
      assert(msg.contains("'ChangePassword'"), s"boot error should name the handler, got: $msg")
    }

  test("boot fails when two app handlers share a command name"):
    assertBootFails(optsWith(List(handlerNamed("DoThing"), handlerNamed("DoThing")))) { msg =>
      assert(msg.contains("'DoThing'"), s"boot error should name the handler, got: $msg")
      assert(
        msg.contains("registered more than once"),
        s"boot error should say the name is duplicated, got: $msg"
      )
    }

  test("boot reports system shadow and app duplicate together"):
    val handlers =
      List(handlerNamed("RegisterUser"), handlerNamed("DoThing"), handlerNamed("DoThing"))
    assertBootFails(optsWith(handlers)) { msg =>
      assert(msg.contains("'RegisterUser'"), s"boot error should name the shadow, got: $msg")
      assert(msg.contains("'DoThing'"), s"boot error should name the duplicate, got: $msg")
    }

  test("boot succeeds with distinct, non-system handler names"):
    val opts = optsWith(List(handlerNamed("DoThing"), handlerNamed("DoOtherThing")))
    Runtime.create(opts).use(_.state).map(db => assert(db ne null))

  // System-flag provenance gate: `system = true` handlers cannot be app-registered

  // Constructible here because marcel.test sits inside the `private[marcel]` boundary — exactly
  // the situation the gate exists for: visibility seals are package-spoofable, list provenance
  // is not.
  private def systemHandlerNamed(n: String): CommandHandler[Any, Unit, Any, DummyArgs, Any] =
    new CommandHandler[Any, Unit, Any, DummyArgs, Any](specNamed(n)) with SystemHandlerMarker:
      def handle(args: DummyArgs, proof: Any, ports: Any)(using
          db: TypedDb[Any]
      ) = Right(Nil)

  test("boot fails when a system=true handler arrives through RuntimeOptions.handlers"):
    assertBootFails(optsWith(List(systemHandlerNamed("SneakyThing")))) { msg =>
      assert(msg.contains("'SneakyThing'"), s"boot error should name the handler, got: $msg")
      assert(
        msg.contains("system = true"),
        s"boot error should explain the system-flag rejection, got: $msg"
      )
      assert(
        msg.contains("overridesWritePolicy"),
        s"boot error should point at the sanctioned alternative, got: $msg"
      )
    }

  test("boot reports the system-flag violation alongside name collisions"):
    val handlers = List(systemHandlerNamed("SneakyThing"), handlerNamed("RegisterUser"))
    assertBootFails(optsWith(handlers)) { msg =>
      assert(msg.contains("'SneakyThing'"), s"boot error should name the system flag, got: $msg")
      assert(msg.contains("'RegisterUser'"), s"boot error should name the shadow, got: $msg")
    }
