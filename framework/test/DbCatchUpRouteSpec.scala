package marcel.test

import cats.effect.{IO, Resource}
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.auth.{AuthMiddleware, Session}
import marcel.transport.CommandRequest
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

class DbCatchUpRouteSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  final case class CreateMember(name: String) derives MarcelCodec

  private object CreateMemberSpec extends CommandSpec[Any, Unit, CreateMember, Unit]:
    override val name = CommandName("create_member")
    def access: AccessRule[Any, Unit, CreateMember, Unit] = AccessRule.public[Any, CreateMember]
    def validate(args: CreateMember, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateMember, db: TypedDb[Any]) = Nil

  private object CreateMemberHandler
      extends CommandHandler[Any, Unit, Any, CreateMember, Unit](CreateMemberSpec):
    def handle(args: CreateMember, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.EntityCreated(EntityName("member"), Map("name" -> args.name.asJson))
        )
      )

  private val schema = SchemaDoc(
    entities = List(SchemaEntityDoc.fromEntityDef(memberDef, Version(1))),
    commands = List(SchemaCommandDoc("create_member")),
    secrets = Nil,
    crons = Nil
  )

  private val appDefs: Map[EntityName, EntityDef[?]] =
    (Runtime.systemEntities ++ List(memberDef)).map(e => e.name -> e).toMap

  /** Resource-shaped so each test releases the runtime (log FileChannel, sidecar writer, job worker
    * fiber) on completion. Use as `stand().use { (rt, app) => ... }`.
    */
  private def stand(): Resource[IO, (Runtime[IO, Unit, Unit, Unit], HttpApp[IO])] =
    stand(ReadPolicy.unsafeUnfiltered, Encoder.encodeUnit)

  private def stand[A](
      readPolicy: ReadPolicy.Aux[?, A],
      authContextEncoder: Encoder[A]
  ): Resource[IO, (Runtime[IO, Unit, Unit, Unit], HttpApp[IO])] =
    for
      logPath <- Resource.eval(IO(JFiles.createTempFile("catchup-spec-", ".db")))
      opts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        // Matches the route-level default below (and PartialEntitySyncSpec's fixture):
        // RuntimeOptions.readPolicy drives the WS patch stream, so a denyAll here would
        // silently starve any WS client a future test adds. (Custom policies with non-Unit
        // AuthContext can still ride the route-level param only.)
        readPolicy = ReadPolicy.unsafeUnfiltered,
        authContextEncoder = Encoder.encodeUnit,
        dbPath = logPath,
        entities = List(memberDef),
        ports = (),
        handlers = List(CreateMemberHandler)
      )
      rt <- Runtime.create(opts)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("catchup-spec-web-")))
      _ <- Resource.eval(IO.blocking {
        JFiles.writeString(webDir.resolve("index.html"), "<!doctype html><body>hi</body>")
      })
      ws <- Resource.eval(WebSocketBuilder2[IO])
      routes = MarcelServer
        .routes(
          rt,
          schema,
          readPolicy,
          authContextEncoder,
          appDefs,
          access = DeclaredAccess.inviteOnly,
          scopeRegistry = ScopeRegistry.empty,
          adminJobsEnabled = false,
          webDir = fs2.io.file.Path.fromNioPath(webDir),
          ws = ws,
          servedIndex = TestServedIndex.of(webDir)
        )
      app = HttpApp[IO](request =>
        routes.orNotFound.run(
          AuthMiddleware.withSession(request, Session.Admitted(RefTo[User]("catch-up-reader")))
        )
      )
    yield (rt, app)

  private def createMember(app: HttpApp[IO], name: String, rid: String): IO[Unit] =
    val body = CommandRequest(args = Json.obj("name" -> name.asJson), clientReqId = rid)
    app
      .run(Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson))
      .void

  private def getDb(app: HttpApp[IO], since: Option[String] = None): IO[Json] =
    val uri = since match
      case None => uri"/__marcel/db"
      case Some(c) => Uri.unsafeFromString(s"/__marcel/db?since=$c")
    app.run(Request[IO](Method.GET, uri)).flatMap(_.as[Json])

  private def cursorOf(snapshot: Json): String =
    snapshot.hcursor.downField("cursor").as[String].toOption.get

  test("GET /__marcel/db without since returns a snapshot flagged isSnapshot=true"):
    stand().use { (_, app) =>
      for
        _ <- createMember(app, "Alice", "rid-1")
        json <- getDb(app)
      yield
        assertEquals(json.hcursor.downField("isSnapshot").as[Boolean], Right(true))
        assert(cursorOf(json).nonEmpty)
    }

  test("GET /__marcel/db?since=<current> returns an empty delta without reading the log"):
    stand().use { (_, app) =>
      for
        _ <- createMember(app, "Alice", "rid-2")
        snap <- getDb(app)
        delta <- getDb(app, since = Some(cursorOf(snap)))
      yield
        assertEquals(delta.hcursor.downField("isSnapshot").as[Boolean], Right(false))
        val patch = delta.hcursor.downField("patch")
        assertEquals(patch.downField("baseCursor").as[String], Right(cursorOf(snap)))
        assertEquals(patch.downField("cursor").as[String], Right(cursorOf(snap)))
        assertEquals(
          patch.downField("upserts").focus.flatMap(_.asObject).map(_.isEmpty),
          Some(true)
        )
    }

  test("GET /__marcel/db?since= ships only rows committed after the cursor"):
    stand().use { (_, app) =>
      for
        _ <- createMember(app, "Alice", "rid-3a")
        snap <- getDb(app)
        base = cursorOf(snap)
        _ <- createMember(app, "Bob", "rid-3b")
        delta <- getDb(app, since = Some(base))
      yield
        assertEquals(delta.hcursor.downField("isSnapshot").as[Boolean], Right(false))
        val patch = delta.hcursor.downField("patch")
        val members = patch
          .downField("upserts")
          .downField("member")
          .focus
          .flatMap(_.asObject)
          .map(_.toMap)
          .getOrElse(Map.empty)
        val names = members.values.flatMap(_.hcursor.downField("name").as[String].toOption).toSet
        assertEquals(names, Set("Bob"), s"only Bob was committed after the cursor: $delta")
        assertEquals(patch.downField("baseCursor").as[String], Right(base))
        assertEquals(patch.downField("clientReqIds").as[List[String]], Right(List("rid-3b")))
        assert(cursorOf(snap) != patch.downField("cursor").as[String].toOption.get)
    }

  test("GET /__marcel/db?since=<unknown cursor> falls back to a full snapshot"):
    stand().use { (_, app) =>
      for
        _ <- createMember(app, "Alice", "rid-4")
        json <- getDb(app, since = Some("not-a-cursor-from-this-log"))
      yield
        assertEquals(json.hcursor.downField("isSnapshot").as[Boolean], Right(true))
        val members =
          json.hcursor.downField("db").downField("member").focus.flatMap(_.asObject)
        assert(members.exists(_.nonEmpty), s"snapshot fallback must carry the rows: $json")
    }

  test("rows deleted while offline arrive as deletes"):
    stand().use { (rt, app) =>
      for
        _ <- createMember(app, "Alice", "rid-5")
        db <- rt.state
        ref = db(EntityName("member")).keys.head
        snap <- getDb(app)
        base = cursorOf(snap)
        _ <- rt.append(EventDraft.EntityDeleted(EntityName("member"), ref))
        delta <- getDb(app, since = Some(base))
      yield
        assertEquals(delta.hcursor.downField("isSnapshot").as[Boolean], Right(false))
        val deletes = delta.hcursor
          .downField("patch")
          .downField("deletes")
          .downField("member")
          .as[Set[String]]
        assertEquals(deletes, Right(Set(ref.value)))
    }

  test("catch-up patch hides rows the read policy denies"):
    val hideMembers = new ReadPolicy[Any]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
      def rules: ReadRules[Any, Unit] =
        ReadRules.unsafePartial[Any, Unit](
          ReadRuleEntry(memberDef, ReadRule.hidden[Any, Unit, Json])
        )

    stand(hideMembers, Encoder.encodeUnit).use { (_, app) =>
      for
        _ <- createMember(app, "Visible-Setup", "rid-6a")
        snap <- getDb(app)
        base = cursorOf(snap)
        _ <- createMember(app, "Hidden", "rid-6b")
        delta <- getDb(app, since = Some(base))
      yield
        assertEquals(delta.hcursor.downField("isSnapshot").as[Boolean], Right(false))
        val upserts = delta.hcursor
          .downField("patch")
          .downField("upserts")
          .focus
          .flatMap(_.asObject)
          .map(_.toMap)
          .getOrElse(Map.empty)
        assert(
          !upserts.contains("member"),
          s"hidden rows must not leak through catch-up: $delta"
        )
    }

  test("touching an entity the AuthContext reads forces the snapshot fallback"):
    // AuthContext reads the `member` entity — a member write while the client is offline means
    // the auth facts may have changed, so the route must refuse the delta.
    val policy = new ReadPolicy[Any]:
      type AuthContext = Int
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Int =
        db.rawDb.getOrElse(EntityName("member"), Map.empty).size
      def rules: ReadRules[Any, Int] =
        ReadRules.unsafePartial[Any, Int](
          ReadRuleEntry(memberDef, ReadRule.public[Any, Int, Json])
        )

    stand(policy, Encoder.encodeInt).use { (_, app) =>
      for
        _ <- createMember(app, "Alice", "rid-7a")
        snap <- getDb(app)
        base = cursorOf(snap)
        _ <- createMember(app, "Bob", "rid-7b")
        resp <- getDb(app, since = Some(base))
      yield assertEquals(
        resp.hcursor.downField("isSnapshot").as[Boolean],
        Right(true),
        s"AuthContext reads `member`; a member write while offline must force a snapshot: $resp"
      )
    }

  test("runtime.eventsSince returns the tail after a known cursor and None for unknown"):
    stand().use { (rt, app) =>
      for
        _ <- createMember(app, "Alice", "rid-8a")
        (_, cursor) <- rt.snapshot
        _ <- createMember(app, "Bob", "rid-8b")
        tail <- rt.eventsSince(cursor)
        unknown <- rt.eventsSince(EventId("nope"))
        empty <- rt.eventsSince(EventId(""))
      yield
        assert(tail.exists(_.nonEmpty), s"expected events after $cursor")
        assert(
          tail.get.forall(_.envelope.id.value > cursor.value),
          "tail must be strictly after the cursor"
        )
        assertEquals(unknown, None)
        assertEquals(empty, None)
    }
