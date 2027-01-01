package marcel.test

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import marcel.appaccess.DeclaredAccess
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.sync.{SyncCommandRequest, SyncCoverRequest}
import marcel.transport.{CommandRequest, OperationRejectedResponse}
import marcel.values.SensitiveValue
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files
import scala.concurrent.duration.*

/** What a command answers a page that was built before, or together with, the running app. */
class OutdatedPageCommandSpec extends CatsEffectSuite:
  override val munitIOTimeout: Duration = 30.seconds

  final case class SaveArgs(title: String, amount: Int, note: Option[String]) derives MarcelCodec

  final case class ApiKey(value: String)
  object ApiKey:
    given SensitiveValue[ApiKey] with {}
    given io.circe.Codec[ApiKey] = io.circe.Codec.from(
      io.circe.Decoder[String].map(ApiKey(_)),
      io.circe.Encoder[String].contramap(_.value)
    )
  final case class RotateArgs(key: ApiKey) derives MarcelCodec

  private val expense =
    EntityDef[Json](EntityName("expense"), Map("title" -> FieldDef.Str(required = true)))

  private object SaveSpec extends CommandSpec[Any, Unit, SaveArgs, Unit]:
    override val name = CommandName("save")
    def access: AccessRule[Any, Unit, SaveArgs, Unit] = AccessRule.public[Any, SaveArgs]
    def validate(args: SaveArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: SaveArgs, db: TypedDb[Any]): List[EventDraft] = Nil
  private object Save extends CommandHandler[Any, Unit, Any, SaveArgs, Unit](SaveSpec):
    def handle(args: SaveArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(List(EventDraft.EntityCreated(expense.name, Map("title" -> args.title.asJson))))

  private object RotateSpec extends CommandSpec[Any, Unit, RotateArgs, Unit]:
    override val name = CommandName("rotate")
    def access: AccessRule[Any, Unit, RotateArgs, Unit] = AccessRule.public[Any, RotateArgs]
    def validate(args: RotateArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: RotateArgs, db: TypedDb[Any]): List[EventDraft] = Nil
  private object Rotate extends CommandHandler[Any, Unit, Any, RotateArgs, Unit](RotateSpec):
    def handle(args: RotateArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) = Right(Nil)

  private enum Sender:
    /** A page built from the running command. */
    case CurrentPage

    /** A page built from an earlier version of the command. */
    case OldPage

    /** A page built before pages signed their commands. */
    case UnsignedPage
    case Script

  private final case class App(http: HttpApp[IO], savedTitles: IO[List[String]]):
    def send(
        sender: Sender,
        args: Json,
        spec: CommandSpec[?, ?, ?, ?] = SaveSpec,
        requestId: String = "request-1"
    ): IO[Answer] =
      val signature = sender match
        case Sender.CurrentPage => Some(spec.sensitiveArgFields.signature)
        case Sender.OldPage => Some(ArgsSignature("args-v1:earlier"))
        case Sender.UnsignedPage | Sender.Script => None
      val command = CommandRequest(args, clientReqId = requestId, signature = signature)
      val path = s"/__marcel/commands/${spec.name.value}"
      val request = sender match
        case Sender.Script =>
          Request[IO](Method.POST, Uri.unsafeFromString(path)).withEntity(command.asJson)
        case _ =>
          Request[IO](Method.POST, Uri.unsafeFromString(s"$path?sync=2"))
            .withEntity(SyncCommandRequest(command, SyncCoverRequest(Set.empty)).asJson)
      for
        response <- http.run(request)
        body <- response.as[Json]
        titles <- savedTitles
      yield Answer(
        if response.status.isSuccess then Nil
        else body.as[OperationRejectedResponse].fold(throw _, _.errors),
        body.noSpaces,
        titles
      )

  private final case class Answer(errors: List[OperationError], body: String, saved: List[String])

  private def withApp[A](use: App => IO[A]): IO[A] =
    for
      database <- IO(Files.createTempFile("outdated-page-", ".db"))
      web <- IO(Files.createTempDirectory("outdated-page-web-"))
      options = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.unsafeUnfiltered,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = database,
        entities = List(expense),
        ports = (),
        handlers = List(Save, Rotate)
      )
      result <- Runtime.create(options).use { runtime =>
        WebSocketBuilder2[IO].flatMap { sockets =>
          val routes = MarcelServer.routes(
            runtime,
            MarcelServer.schemaDoc(options),
            ReadPolicy.unsafeUnfiltered,
            io.circe.Encoder.encodeUnit,
            Runtime.entityDefsByName(List(expense)),
            access = DeclaredAccess.inviteOnly,
            scopeRegistry = ScopeRegistry.empty,
            adminJobsEnabled = false,
            webDir = fs2.io.file.Path.fromNioPath(web),
            ws = sockets,
            servedIndex = TestServedIndex.of(web)
          )
          val savedTitles = runtime.currentDb.map(
            _.rawDb
              .getOrElse(expense.name, Map.empty)
              .values
              .toList
              .flatMap(_("title").asString)
          )
          use(App(routes.orNotFound, savedTitles))
        }
      }
    yield result

  private val whole =
    Json.obj("title" -> "Rent".asJson, "amount" -> 10.asJson, "note" -> Json.Null)

  private def assertAsksToReload(answer: Answer, hiddenField: String): Unit =
    assertEquals(answer.errors.map(OperationError.code), List("OUTDATED_PAGE"))
    assert(answer.body.contains("This page was updated. Reload to continue."), answer.body)
    assert(!answer.body.contains(hiddenField), answer.body)
    assertEquals(answer.saved, Nil)

  List(Sender.OldPage, Sender.UnsignedPage).foreach { sender =>
    test(s"$sender: a missing optional field saves"):
      withApp(_.send(sender, whole.hcursor.downField("note").delete.top.get)).map(answer =>
        assertEquals((answer.errors, answer.saved), (Nil, List("Rent")))
      )

    test(s"$sender: a missing required field asks to reload, without naming it"):
      withApp(_.send(sender, Json.obj("title" -> "Rent".asJson)))
        .map(assertAsksToReload(_, "amount"))

    test(s"$sender: a value that cannot be read asks to reload"):
      withApp(_.send(sender, whole.deepMerge(Json.obj("amount" -> "ten".asJson))))
        .map(assertAsksToReload(_, "amount"))

    test(s"$sender: a field that no longer exists asks to reload instead of losing its value"):
      withApp(_.send(sender, whole.deepMerge(Json.obj("payee" -> "Ada".asJson))))
        .map(assertAsksToReload(_, "payee"))

    test(s"$sender: a field that no longer exists and was left empty saves"):
      withApp(_.send(sender, whole.deepMerge(Json.obj("payee" -> Json.Null))))
        .map(answer => assertEquals(answer.saved, List("Rent")))

    test(s"$sender: a command with a secret asks to reload for a field that no longer exists"):
      withApp(_.send(sender, Json.obj("key" -> "k".asJson, "pin" -> "p".asJson), RotateSpec))
        .map(assertAsksToReload(_, "pin"))
  }

  test(
    "a current page whose arguments cannot be read has a defect, and the answer hides the field"
  ):
    withApp(_.send(Sender.CurrentPage, Json.obj("title" -> "Rent".asJson))).map { answer =>
      assertEquals(answer.errors, List(OperationError.Defect(DefectCode.InvalidArgs, None)))
      assert(!answer.body.contains("amount"), answer.body)
    }

  test("a current page saves"):
    withApp(_.send(Sender.CurrentPage, whole))
      .map(answer => assertEquals((answer.errors, answer.saved), (Nil, List("Rent"))))

  test("a script still learns which field is wrong, and may send one that does not exist"):
    withApp { app =>
      for
        missing <- app.send(Sender.Script, Json.obj("title" -> "Rent".asJson))
        extra <- app.send(
          Sender.Script,
          whole.deepMerge(Json.obj("payee" -> "Ada".asJson)),
          requestId = "request-2"
        )
      yield
        assertEquals(
          missing.errors.collect { case OperationError.Field(field, code, _, _) => field -> code },
          List("amount" -> "INVALID_ARGS")
        )
        assertEquals(extra.saved, List("Rent"))
    }

  test("a command saved before the app changed keeps its answer when an old page sends it again"):
    val args = whole.deepMerge(Json.obj("payee" -> "Ada".asJson))
    withApp { app =>
      for
        first <- app.send(Sender.Script, args)
        again <- app.send(Sender.OldPage, args)
      yield
        assertEquals(first.errors, Nil)
        assertEquals((again.errors, again.saved), (Nil, List("Rent")))
    }
