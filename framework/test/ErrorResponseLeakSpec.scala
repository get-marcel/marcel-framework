package marcel.test

import cats.effect.{Deferred, IO}
import io.circe.Json
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.Shipper
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.i18n.Messages
import marcel.transport.{CommandRequest, QueryRequest}
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

class ErrorResponseLeakSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private val leakedClass = "NoSuchElementException"
  private val leakedText = "s3://marcel-events/secret-key-material"

  private val thingDef = EntityDef[Json](
    name = EntityName("thing"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  final case class ExplodeArgs(note: String) derives MarcelCodec

  private object ExplodeSpec extends CommandSpec[Any, Unit, ExplodeArgs, Unit]:
    override val name: CommandName = CommandName("explode")
    def access: AccessRule[Any, Unit, ExplodeArgs, Unit] = AccessRule.public[Any, ExplodeArgs]
    def validate(args: ExplodeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ExplodeArgs, db: TypedDb[Any]) = Nil

  private object ExplodeHandler
      extends CommandHandler[Any, Unit, Any, ExplodeArgs, Unit](ExplodeSpec):
    def handle(args: ExplodeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      throw new NoSuchElementException(leakedText)

  final case class BoomArgs(note: String) derives MarcelCodec
  final case class BoomResult(value: String) derives MarcelCodec

  private object BoomQuerySpec extends QuerySpec[Any, Unit, BoomArgs, Unit, BoomResult]:
    override val name: QueryName = QueryName("boom")
    def access: AccessRule[Any, Unit, BoomArgs, Unit] = AccessRule.public[Any, BoomArgs]

  private object BoomQuery
      extends ServerQueryHandler[Any, Unit, Any, BoomArgs, Unit, BoomResult](BoomQuerySpec):
    def run(args: BoomArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      throw new NoSuchElementException(leakedText)

  private val schema = SchemaDoc(
    entities = List(SchemaEntityDoc.fromEntityDef(thingDef, Version(1))),
    commands = List(SchemaCommandDoc("explode")),
    secrets = Nil,
    crons = Nil,
    queries = List(SchemaQueryDoc("boom"))
  )

  private val appDefs: Map[EntityName, EntityDef[?]] =
    (Runtime.systemEntities ++ List(thingDef)).map(e => e.name -> e).toMap

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("client-facing-errors-spec-", ".db")).map { path =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.unsafeUnfiltered,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = path,
        entities = List(thingDef),
        ports = (),
        handlers = List(ExplodeHandler),
        queries = List(BoomQuery)
      )
    }

  /** Drive one request through the real routes. The whole exchange runs INSIDE the runtime's
    * `Resource` scope, so the SQLite handle and the background fibers are released per test.
    *
    * `beforeRequest` runs against the live runtime first: the only way to reach the
    * unmapped-throwable branch is to put the runtime in a state whose writes raise something that
    * is neither a `CommandRejectedError`, a `WriterError`, nor a `MarcelError`.
    */
  /** Options whose ship step always fails. The first write trips the runtime's one-way write
    * poison, and every later write raises `Runtime.WritePoisonedException` — a plain
    * `RuntimeException`, NOT a `MarcelError`, so it lands in the routes' unmapped-throwable branch.
    * Its message embeds the underlying failure's, which is precisely the leak this guards.
    */
  private def poisonedOpts(fatal: Deferred[IO, Throwable]): IO[RuntimeOptions[Unit, Unit, Unit]] =
    val failingShipper = new Shipper:
      def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
        IO.raiseError(new RuntimeException(leakedText))
    freshOpts.map(_.copy(shipperOverride = Some(failingShipper), fatalWriteSignal = Some(fatal)))

  private def respond(
      request: Request[IO],
      options: IO[RuntimeOptions[Unit, Unit, Unit]] = freshOpts,
      beforeRequest: Runtime[IO, Unit, Unit, Unit] => IO[Unit] = _ => IO.unit
  ): IO[(Status, Json)] =
    options.flatMap { opts =>
      Runtime.create(opts).use { runtime =>
        for
          _ <- beforeRequest(runtime)
          webDir <- IO(JFiles.createTempDirectory("client-facing-errors-web-"))
          ws <- WebSocketBuilder2[IO]
          app = MarcelServer
            .routes(
              runtime,
              schema,
              ReadPolicy.unsafeUnfiltered,
              io.circe.Encoder.encodeUnit,
              appDefs,
              access = DeclaredAccess.inviteOnly,
              scopeRegistry = ScopeRegistry.empty,
              adminJobsEnabled = false,
              webDir = fs2.io.file.Path.fromNioPath(webDir),
              ws = ws,
              servedIndex = TestServedIndex.of(webDir)
            )
            .orNotFound
          response <- app.run(request)
          body <- response.as[Json]
        yield (response.status, body)
      }
    }

  private def assertNoDiagnostics(body: String): Unit =
    assert(!body.contains(leakedClass), s"response leaked the exception class: $body")
    assert(!body.contains(leakedText), s"response leaked the exception message: $body")

  test("a handler that throws answers HANDLER_THREW with no exception class or message"):
    val request = Request[IO](Method.POST, uri"/__marcel/commands/explode")
      .withEntity(
        CommandRequest(
          args = Json.obj("note" -> "n".asJson),
          clientReqId = "rid-explode"
        ).asJson
      )
    respond(request).map { case (status, json) =>
      val body = json.noSpaces
      assertEquals(status, Status.UnprocessableContent)
      assert(body.contains("HANDLER_THREW"), body)
      assert(body.contains(Messages.source(ClientFacingErrors.PublicMessage)), body)
      assertNoDiagnostics(body)
    }

  test("a query that throws answers QUERY_THREW with no exception class or message"):
    val request = Request[IO](Method.POST, uri"/__marcel/queries/boom")
      .withEntity(QueryRequest(args = Json.obj("note" -> "n".asJson)).asJson)
    respond(request).map { case (status, json) =>
      val body = json.noSpaces
      assertEquals(status, Status.UnprocessableContent)
      assert(body.contains("QUERY_THREW"), body)
      assert(body.contains(Messages.source(ClientFacingErrors.PublicMessage)), body)
      assertNoDiagnostics(body)
    }

  private val invalidArgsResponse = Json.obj(
    "errors" -> Json.arr(
      Json.obj(
        "kind" -> "field".asJson,
        "field" -> "note".asJson,
        "code" -> "INVALID_ARGS".asJson,
        "message" -> Json.obj("kind" -> "text".asJson, "source" -> "Invalid value".asJson),
        "text" -> "Invalid value".asJson
      )
    )
  )

  List(
    "missing field" -> Json.obj(),
    "wrong type" -> Json.obj("note" -> Json.obj("privateValue" -> "submitted value".asJson))
  ).foreach { (failure, args) =>
    test(s"a command with a $failure returns only the generic invalid-value sentence"):
      val request = Request[IO](Method.POST, uri"/__marcel/commands/explode")
        .withEntity(CommandRequest(args = args, clientReqId = "rid-invalid-args").asJson)
      respond(request).map { case (status, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertEquals(body, invalidArgsResponse)
      }

    test(s"a query with a $failure returns only the generic invalid-value sentence"):
      val request = Request[IO](Method.POST, uri"/__marcel/queries/boom")
        .withEntity(QueryRequest(args = args).asJson)
      respond(request).map { case (status, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertEquals(body, invalidArgsResponse)
      }
  }

  test("an unmapped throwable answers a 500 INTERNAL_ERROR carrying nothing about the failure"):
    // The other half of the fix: not every failure arrives as an OperationError. A durability
    // fail-stop raises `WritePoisonedException`, whose message quotes the underlying storage error
    // (bucket names, paths, provider text) — it used to be handed to the caller verbatim.
    val request = Request[IO](Method.POST, uri"/__marcel/commands/explode")
      .withEntity(
        CommandRequest(args = Json.obj("note" -> "n".asJson), clientReqId = "rid-poison").asJson
      )
    for
      fatal <- Deferred[IO, Throwable]
      result <- respond(
        request,
        options = poisonedOpts(fatal),
        // Trip the poison first: the write fails its ship, and the fence closes before we ask the
        // route for a response.
        beforeRequest = runtime =>
          runtime
            .append(
              EventDraft.EntityCreated(EntityName("thing"), Map("name" -> Json.fromString("t")))
            )
            .attempt *>
            fatal.get.timeout(10.seconds).void
      )
    yield
      val (status, json) = result
      val body = json.noSpaces
      assertEquals(status, Status.InternalServerError)
      assert(body.contains("INTERNAL_ERROR"), body)
      assert(body.contains(Messages.source(ClientFacingErrors.PublicMessage)), body)
      assertNoDiagnostics(body)
