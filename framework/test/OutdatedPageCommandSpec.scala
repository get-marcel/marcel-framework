package marcel.test

import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.appaccess.DeclaredAccess
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.handlers.*
import marcel.i18n.TestMessages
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

import java.io.PrintStream
import java.nio.file.Files
import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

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

  final case class PlanArgs(title: String, costCenter: Option[String]) derives MarcelCodec

  private val plan = EntityDef[Json](
    EntityName("plan"),
    Map("title" -> FieldDef.Str(required = true), "costCenter" -> FieldDef.Str(required = true))
  )

  private object PlanSpec extends CommandSpec[Any, Unit, PlanArgs, Unit]:
    override val name = CommandName("plan")
    def access: AccessRule[Any, Unit, PlanArgs, Unit] = AccessRule.public[Any, PlanArgs]
    def validate(args: PlanArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: PlanArgs, db: TypedDb[Any]): List[EventDraft] = Nil
  private object PlanHandler extends CommandHandler[Any, Unit, Any, PlanArgs, Unit](PlanSpec):
    def handle(args: PlanArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      val columns = Map("title" -> args.title.asJson) ++
        args.costCenter.map(costCenter => "costCenter" -> costCenter.asJson)
      Right(List(EventDraft.EntityCreated(plan.name, columns)))

  private enum Sender:
    case CurrentPage, OldPage, UnsignedPage, Script

  private final case class App(http: HttpApp[IO], savedTitles: IO[List[String]]):
    def send(
        sender: Sender,
        args: Json,
        spec: CommandSpec[?, ?, ?, ?] = SaveSpec,
        requestId: String = "request-1"
    ): IO[Answer] =
      val signature = sender match
        case Sender.CurrentPage => spec.argsSignature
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
        entities = List(expense, plan),
        ports = (),
        handlers = List(Save, Rotate, PlanHandler)
      )
      result <- Runtime.create(options).use { runtime =>
        WebSocketBuilder2[IO].flatMap { sockets =>
          val routes = MarcelServer.routes(
            runtime,
            MarcelServer.schemaDoc(options),
            ReadPolicy.unsafeUnfiltered,
            io.circe.Encoder.encodeUnit,
            Runtime.entityDefsByName(List(expense, plan)),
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

    test(s"$sender: a refusal for a field that it did not send asks to reload"):
      withApp(_.send(sender, Json.obj("title" -> "Rent".asJson), PlanSpec))
        .map(assertAsksToReload(_, "costCenter"))

    test(s"$sender: a refusal for a field that it sent empty names the field"):
      val args = Json.obj("title" -> "Rent".asJson, "costCenter" -> Json.Null)
      withApp(_.send(sender, args, PlanSpec))
        .map(answer => assertEquals(refusedFields(answer), List("costCenter")))
  }

  private def refusedFields(answer: Answer): List[String] =
    answer.errors.collect { case OperationError.Field(field, _, _, _) => field }

  List(Sender.CurrentPage, Sender.Script).foreach { sender =>
    test(s"$sender: a refusal for a field that it did not send names the field"):
      withApp(_.send(sender, Json.obj("title" -> "Rent".asJson), PlanSpec))
        .map(answer => assertEquals(refusedFields(answer), List("costCenter")))
  }

  private val oldPage = ArgsSender.Page(Some(ArgsSignature("args-v1:earlier")))

  private def codesFor(sender: ArgsSender, spec: CommandSpec[?, ?, ?, ?])(
      args: Json,
      fields: String*
  ): List[String] =
    val errors = fields.toList.map(OperationError.Field(_, "REFUSED", TestMessages.text("No")))
    sender.refusalsOf(errors, args, spec).map(OperationError.code)

  test("an old page reads a refusal for a field that it sent at any depth"):
    val limit = Json.obj("ref" -> "b1".asJson, "fields" -> Json.obj("limit" -> 5.asJson))
    val edit = Json.obj("budget" -> limit)
    val order = Json.obj("items" -> Json.arr(Json.obj("sku" -> 1.asJson)))
    def codes(args: Json, field: String) = codesFor(oldPage, SaveSpec)(args, field)
    assertEquals(codes(edit, "budget/limit"), List("REFUSED"))
    assertEquals(codes(limit, "args/limit"), List("REFUSED"))
    assertEquals(codes(order, "items[0].sku"), List("REFUSED"))
    assertEquals(codes(edit, "budget/owner"), List("OUTDATED_PAGE"))
    assertEquals(codes(order, "items[0].gift"), List("OUTDATED_PAGE"))

  test("an old page is asked to reload once, and keeps the refusals that it can show"):
    assertEquals(
      codesFor(oldPage, SaveSpec)(whole, "title", "payee", "owner"),
      List("OUTDATED_PAGE", "REFUSED")
    )

  test("a command without a signature keeps its refusals, since the page may be current"):
    abstract class GenericSpec[A: Encoder: Decoder] extends CommandSpec[Any, Unit, A, Unit]:
      def access: AccessRule[Any, Unit, A, Unit] = AccessRule.public[Any, A]
      def validate(args: A, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
      def optimisticHint(args: A, db: TypedDb[Any]): List[EventDraft] = Nil
    object HiddenSave extends GenericSpec[SaveArgs]
    assertEquals(codesFor(ArgsSender.Page(None), HiddenSave)(whole, "payee"), List("REFUSED"))
    assertEquals(
      ArgsSender
        .Page(None)
        .read(whole.deepMerge(Json.obj("payee" -> "Ada".asJson)), HiddenSave)
        .left
        .map(OperationError.code),
      Left("OUTDATED_PAGE")
    )

  test("the log says why a command with a secret was refused"):
    val terminal = System.out
    val lines = ConcurrentLinkedQueue[String]()
    val recording = new PrintStream(terminal, true):
      override def println(line: String): Unit =
        lines.add(line): Unit
        super.println(line)
    val args = Json.obj("key" -> "k".asJson, "pin" -> "1234".asJson)
    IO(System.setOut(recording))
      .bracket(_ => withApp(_.send(Sender.OldPage, args, RotateSpec)))(_ =>
        IO(System.setOut(terminal))
      )
      .map { _ =>
        val refusals = lines.asScala.toList.filter(_.contains("cmd.refused name=rotate"))
        assertEquals(refusals.size, 1)
        assert(refusals.head.contains("OUTDATED_PAGE"), refusals)
        assert(refusals.head.contains("pin"), refusals)
        assert(!refusals.head.contains("1234"), refusals)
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
