package marcel.test

import marcel.boot.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.handlers.*
import marcel.i18n.TestMessages
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*

import cats.effect.IO
import cats.syntax.all.*
import io.circe.syntax.*
import io.circe.{Codec, Encoder, Json}
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.sql.DriverManager
import scala.util.Using

/** What a client puts in a command must not harm the log that stores it. */
class StoredClientTextSpec extends CatsEffectSuite:

  final case class NameArgs(name: String) derives Codec.AsObject

  private object CreateThing extends CommandSpec[Any, Unit, NameArgs, Unit]:
    override val name: CommandName = CommandName("create_thing")
    def access: AccessRule[Any, Unit, NameArgs, Unit] = AccessRule.public[Any, NameArgs]
    def validate(args: NameArgs, db: TypedDb[Any], clock: Clock): List[OperationError] =
      Option
        .when(args.name.isEmpty)(OperationError.Form("NO_NAME", TestMessages.text("no name")))
        .toList
    def optimisticHint(args: NameArgs, db: TypedDb[Any]): List[EventDraft] =
      List(EventDraft.EntityCreated(thing.name, Map("name" -> args.name.asJson)))

  private val thing =
    EntityDef[Json](EntityName("thing"), Map("name" -> FieldDef.Str(required = true)))

  private def withApp[A](path: Path)(use: Runtime[IO, Unit, Unit, Unit] => IO[A]): IO[A] =
    Runtime
      .create(
        RuntimeOptions[Unit, Unit, Unit](
          appPublicUrl = AppPublicUrl.forScenarios,
          commandPorts = CommandPortRegistry(()),
          readPolicy = ReadPolicy.denyAll,
          authContextEncoder = Encoder.encodeUnit,
          dbPath = path,
          entities = List(thing),
          ports = (),
          handlers = List(pureHandler(CreateThing))
        )
      )
      .use(use)

  private def create(
      app: Runtime[IO, Unit, Unit, Unit],
      id: String,
      args: (String, Json)*
  ): IO[Either[Throwable, List[Event]]] =
    app.invokeByName(CreateThing.name, Json.obj(args*), clientReqId = ClientReqId(id)).attempt

  private def freshPath: IO[Path] = IO(Files.createTempFile("stored-client-text-", ".db"))

  test("halves of surrogate pairs anywhere in a command leave the app able to write"):
    for
      path <- freshPath
      results <- withApp(path) { app =>
        List(
          create(app, "a", "name" -> "x".asJson, "\ud800" -> 1.asJson),
          create(app, "b", "name" -> "\udc00".asJson, "\ud801" -> 1.asJson),
          create(app, "c", "name" -> "".asJson, "\ud802" -> 1.asJson),
          create(app, "d", "name" -> "".asJson, "\ud803" -> 1.asJson, "\ud804" -> 1.asJson),
          create(app, "\ud800", "name" -> "x".asJson),
          create(app, "e", "name" -> "last".asJson)
        ).sequence
      }
      again <- withApp(path)(create(_, "\ud800", "name" -> "x".asJson))
      things <- withApp(path)(_.state.map(_(thing.name).size))
      stored <- EventStore.readAll(path)
    yield
      assertEquals(results.map(_.isRight), List(true, true, false, false, true, true))
      assert(
        results.collect { case Left(error) => error }.forall(_.isInstanceOf[CommandRejectedError]),
        results
      )
      assertEquals(things, 4)
      assertEquals(stored.collect { case rejected: Event.CommandRejected => rejected }.size, 2)
      assertEquals(again.map(_.map(_.envelope.id)), results(4).map(_.map(_.envelope.id)))

  test("an argument is stored up to the nesting that an event can hold, and refused beyond it"):
    // The event and its arguments are two levels.
    val (deepest, tooDeep) =
      (nestedArrays(EventStore.MaxLevels - 2), nestedArrays(EventStore.MaxLevels - 1))
    for
      path <- freshPath
      results <- withApp(path) { app =>
        List(
          create(app, "a", "name" -> "x".asJson, "other" -> deepest),
          create(app, "b", "name" -> "x".asJson, "other" -> tooDeep),
          create(app, "c", "name" -> "".asJson, "other" -> tooDeep),
          create(app, "d", "name" -> "x".asJson)
        ).sequence
      }
      things <- withApp(path)(_.state.map(_(thing.name).size))
      stored <- EventStore.readAll(path)
    yield
      assertEquals(
        results.map(_.leftMap {
          case CommandRejectedError(errors) => errors.map(OperationError.code)
          case other => List(other.toString)
        }.void),
        List(
          Right(()),
          Left(List("EVENT_NESTED_TOO_DEEP")),
          Left(List("EVENT_NESTED_TOO_DEEP")),
          Right(())
        )
      )
      assertEquals(things, 2)
      assertEquals(
        stored.collect { case command: Event.CommandInvoked => command.args.get("other") },
        List(Some(deepest), None)
      )

  test("argument names that no command declares take no place in the names table"):
    val undeclared = (1 to 12_000).map(index => s"undeclared$index" -> index.asJson)
    for
      path <- freshPath
      result <- withApp(path)(create(_, "a", ("name" -> "x".asJson) +: undeclared*))
      stored <- EventStore.readAll(path)
      names <- IO.blocking(
        Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path"))(connection =>
          Using.resource(connection.createStatement())(
            _.executeQuery("SELECT count(*) FROM event_names WHERE name LIKE 'undeclared%'")
              .getInt(1)
          )
        )
      )
    yield
      assert(result.isRight, result)
      assertEquals(
        stored.collect { case command: Event.CommandInvoked => command.args.size },
        List(12_001)
      )
      assertEquals(names, 0)
