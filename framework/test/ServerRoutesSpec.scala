package marcel.test

import java.time.Instant

import marcel.effects.TestOnlyEffectCapabilities.given

import cats.data.OptionT
import cats.effect.{Deferred, IO, Resource}
import cats.effect.std.{Dispatcher, Queue, Semaphore}
import cats.syntax.foldable.*
import cats.syntax.traverse.*
import com.comcast.ip4s.{ipv4, port}
import io.circe.{Codec, Decoder, Encoder, Json, JsonObject}
import io.circe.parser.{decode, parse}
import io.circe.syntax.*
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.jobs.*
import marcel.native.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.schema.*
import marcel.server.*
import marcel.values.*
import marcel.test.AppAccessFixtures.seedMember
import marcel.appaccess.{AppMembership, DeclaredAccess, MembershipStatus, RemovedFrom}
import marcel.transport.{ClientWebSocketFrame, CommandRequest, ServerWebSocketFrame}
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec}
import marcel.effects.{
  CommandPortRegistry,
  EffectCtx,
  PortFailure,
  EffectHandler,
  FileStorageBackend,
  FileStorageError,
  IdempotentWriteEffect,
  InMemoryFileStorage,
  ReadEffect,
  LocalFileStorage,
  MovableClock,
  PresenceDelta,
  ReconciliationRequired,
  S3FileStorage,
  S3FileStorageConfig,
  TerminalFailure
}
import marcel.effects.FileStorageBackend.WriteMode
import marcel.jobs.{CronExecution, DelayedEmission, JobCtx, JobError, SingleStepJobHandler}
import marcel.effects.Clock
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.ci.CIString
import fs2.Stream

import java.net.http.{HttpClient, WebSocket}
import java.util.concurrent.{CompletableFuture, CompletionStage, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.nio.file.{Files as JFiles, Path as JPath}
import scala.collection.immutable.AbstractMap
import scala.concurrent.duration.*
import marcel.test.ProviderPhase.withConstantCompletion
import marcel.i18n.TestMessages

/** Covers `MarcelServer.routes` end-to-end via direct HttpRoutes invocation. The WebSocket route is
  * exercised through a live server for frame-level assertions. The non-WS routes are still driven
  * directly through HttpRoutes.
  */
class ServerRoutesSpec extends CatsEffectSuite:
  private case class RejectionError(code: String) derives Decoder
  private case class RejectionBody(errors: Vector[RejectionError]) derives Decoder

  private def rejectionCodes(json: Json): Vector[String] =
    json
      .as[RejectionBody]
      .fold(failure => fail(s"invalid rejection body: ${failure.getMessage}"), _.errors.map(_.code))

  override val munitIOTimeout: Duration = 10.seconds

  test("outer server maps stop-drain failures from non-command write routes to retryable 503"):
    val inner = HttpRoutes.of[IO] { case _ => IO.raiseError(Runtime.StopDrainingException) }
    for
      response <- MarcelServer
        .secureApp(inner, HttpSecurityEnv.parse(Map.empty))
        .run(Request[IO](Method.POST, uri"/__marcel/auth/register"))
      json <- response.as[Json]
    yield
      assertEquals(response.status, Status.ServiceUnavailable)
      assertEquals(json.hcursor.get[String]("error"), Right("STOPPING"))

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  final case class CreateMember(name: String) derives Codec.AsObject

  private object CreateMemberSpec extends CommandSpec[Any, Unit, CreateMember, Unit]:
    override val name = CommandName("create_member")
    def access: AccessRule[Any, Unit, CreateMember, Unit] = AccessRule.public[Any, CreateMember]
    def validate(args: CreateMember, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateMember, db: TypedDb[Any]) =
      List(
        EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(args.name)))
      )

  private object CreateMemberHandler
      extends CommandHandler[Any, Unit, Any, CreateMember, Unit](CreateMemberSpec):
    def handle(args: CreateMember, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ) =
      if args.name.isEmpty then
        Left(
          OperationError.Field("name", "EMPTY_NAME", TestMessages.text("name empty"))
        )
      else
        Right(
          List(
            EventDraft.EntityCreated(
              EntityName("member"),
              Map("name" -> Json.fromString(args.name))
            )
          )
        )

  // Second fixture: an entity with an enum field, plus a handler that intentionally writes a
  // non-string JSON value into that field. Mimics the real-world failure mode where a Scala 3
  // enum derived `Codec.AsObject` instead of a string codec — the entity macro maps the field to
  // FieldDef.Enum (string-shaped), but the encoder emits an object, so structural validation
  // raises InvalidEnumValue at write time.
  private val messageDef = EntityDef[Json](
    name = EntityName("message"),
    fields = Map(
      "role" -> FieldDef
        .Enum(required = true, enumName = EnumName("Role"), values = List("Member", "Assistant")),
      "content" -> FieldDef.Str(required = true)
    )
  )

  private val documentDef = EntityDef[Json](
    name = EntityName("document"),
    fields = Map("file" -> FieldDef.File(required = true))
  )

  final case class AttachDocument(content: FileContent) derives Codec.AsObject

  private object AttachDocumentSpec extends CommandSpec[Any, Unit, AttachDocument, Unit]:
    override val name = CommandName("attach_document")
    def access: AccessRule[Any, Unit, AttachDocument, Unit] =
      AccessRule.public[Any, AttachDocument]
    def validate(args: AttachDocument, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: AttachDocument, db: TypedDb[Any]) = Nil

  private object AttachDocumentHandler
      extends CommandHandler[Any, Unit, Any, AttachDocument, Unit](AttachDocumentSpec):
    def handle(args: AttachDocument, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      val document = StoredFileRef.upload(args.content)
      Right(
        List(
          document.draft,
          EventDraft.EntityCreated(documentDef.name, Map("file" -> document.file.asJson))
        )
      )

  final case class SendMessage(content: String) derives Codec.AsObject

  private object SendMessageSpec extends CommandSpec[Any, Unit, SendMessage, Unit]:
    override val name = CommandName("send_message")
    def access: AccessRule[Any, Unit, SendMessage, Unit] = AccessRule.public[Any, SendMessage]
    def validate(args: SendMessage, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: SendMessage, db: TypedDb[Any]) = Nil

  private object SendMessageHandler
      extends CommandHandler[Any, Unit, Any, SendMessage, Unit](SendMessageSpec):
    def handle(args: SendMessage, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ) =
      // role encoded as an object — reproduces the Codec.AsObject-on-enum mistake.
      Right(
        List(
          EventDraft.EntityCreated(
            EntityName("message"),
            Map(
              "role" -> Json.obj("Member" -> Json.obj()),
              "content" -> Json.fromString(args.content)
            )
          )
        )
      )

  final case class CreatePrivateMember(name: String, ownerId: RefTo[User]) derives Codec.AsObject

  private object CreatePrivateMemberSpec extends CommandSpec[Any, Unit, CreatePrivateMember, User]:
    override val name = CommandName("create_private_member")
    private val rule: AccessRule[Any, Unit, CreatePrivateMember, User] =
      AccessRule
        .authenticated[Any, CreatePrivateMember]
        .and(
          AccessRule.when(
            (args, ctx) => ctx.actor.exists(_.id == args.ownerId),
            OperationError.Permission(
              "FORBIDDEN",
              TestMessages.text("only the owner can create this member")
            )
          )
        )
    def access: AccessRule[Any, Unit, CreatePrivateMember, User] = rule
    def validate(args: CreatePrivateMember, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreatePrivateMember, db: TypedDb[Any]) = Nil

  private object CreatePrivateMemberHandler
      extends CommandHandler[Any, Unit, Any, CreatePrivateMember, User](CreatePrivateMemberSpec):
    def handle(args: CreatePrivateMember, actor: User, ports: Any)(using
        db: TypedDb[Any]
    ) =
      Right(
        List(
          EventDraft.EntityCreated(
            EntityName("member"),
            Map("name" -> Json.fromString(args.name))
          )
        )
      )

  final case class PingArgs(msg: String) derives Codec.AsObject
  final case class PongResult(reply: String) derives Codec.AsObject

  private object PingQuerySpec extends QuerySpec[Any, Unit, PingArgs, Unit, PongResult]:
    override val name: QueryName = QueryName("ping")
    def access: AccessRule[Any, Unit, PingArgs, Unit] = AccessRule.public[Any, PingArgs]

  private object PingQuery
      extends ServerQueryHandler[Any, Unit, Any, PingArgs, Unit, PongResult](PingQuerySpec):
    def run(args: PingArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(PongResult(s"pong:${args.msg}"))

  private case class EmptyAdminJob() derives Codec.AsObject

  private final class EmptyAdminJobHandler(handlerType: String)
      extends SingleStepJobHandler[Any, Unit, EmptyAdminJob](handlerType):
    def handle(job: EmptyAdminJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

  final case class AdminEffectRequested(note: String) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[AdminEffectRequested] =
    EffectRequested.captured[AdminEffectRequested](EffectDeliveryMode.AtMostOnce)

  private object AdminEffectHandler
      extends EffectHandler[Any, Unit, AdminEffectRequested, TestRefusal]:
    def callProvider(req: AdminEffectRequested, ctx: EffectCtx, ports: Unit)(using
        cap: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] = withConstantCompletion(
      Right(Nil)
    )
    def onTerminalFailure(
        req: AdminEffectRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: AdminEffectRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  private object SeedStatsMember extends Migration[Any]:
    val date = java.time.LocalDate.of(2026, 10, 8)
    val slug = "seed_stats_member"
    override def run(using
        db: TypedDb[Any],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft.EntityCreated(
          EntityName("member"),
          Map("name" -> Json.fromString("created during boot"))
        )
      )

  private val opts0: IO[(RuntimeOptions[Unit, ClockPorts, Unit], java.nio.file.Path)] =
    IO(JFiles.createTempFile("server-spec-", ".db")).map { p =>
      val opts = RuntimeOptions[Unit, ClockPorts, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(ClockPorts()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(memberDef, messageDef),
        ports = (),
        handlers = List(CreateMemberHandler, SendMessageHandler, CreatePrivateMemberHandler),
        queries = List(PingQuery),
        effectHandlers = List(AdminEffectHandler),
        jobHandlers = List(
          new EmptyAdminJobHandler("QueuedJob"),
          new EmptyAdminJobHandler("FailedJob")
        )
      )
      (opts, p)
    }

  private val schema = SchemaDoc(
    entities = List(
      SchemaEntityDoc.fromEntityDef(memberDef, Version(1)),
      SchemaEntityDoc.fromEntityDef(messageDef, Version(1))
    ),
    commands = List(
      SchemaCommandDoc("create_member"),
      SchemaCommandDoc("send_message"),
      SchemaCommandDoc("create_private_member")
    ),
    secrets = Nil,
    crons = Nil,
    queries = List(SchemaQueryDoc("ping"))
  )

  private val appDefs: Map[EntityName, EntityDef[?]] =
    (Runtime.systemEntities ++ List(memberDef, messageDef)).map(e => e.name -> e).toMap

  private val activityDef = EntityDef[Json](
    name = EntityName("activity"),
    fields = Map("label" -> FieldDef.Str(required = true)),
    unbounded = true
  )

  private object HideMembersReadPolicy extends ReadPolicy[Any]:
    type AuthContext = Unit
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
    def rules: ReadRules[Any, Unit] =
      ReadRules.unsafePartial[Any, Unit](
        ReadRuleEntry(memberDef, ReadRule.hidden[Any, Unit, Json]),
        ReadRuleEntry(messageDef, ReadRule.public[Any, Unit, Json])
      )

  /** Stands up the routes with a temp webDir containing index.html, and a real WebSocketBuilder2
    * (only the non-WS routes are tested). Returns the runtime, the http app, the temp webDir, and
    * the path of the JSONL log so tests can assert what was persisted.
    */
  private def stand(
      readPolicy: ReadPolicy.Aux[?, Unit] = ReadPolicy.unsafeUnfiltered,
      defs: Map[EntityName, EntityDef[?]] = appDefs,
      fileStorage: Option[FileStorageBackend] = None,
      withDocuments: Boolean = false
  ): IO[(Runtime[IO, Unit, ClockPorts, Unit], HttpApp[IO], fs2.io.file.Path, java.nio.file.Path)] =
    for
      (opts, logPath) <- opts0
      documented =
        if withDocuments then
          opts.copy(
            entities = opts.entities :+ documentDef,
            handlers = opts.handlers :+ AttachDocumentHandler
          )
        else opts
      rtRes = Runtime.create(documented.copy(fileStorage = fileStorage))
      webDir <- IO(JFiles.createTempDirectory("server-spec-web-"))
      _ <- IO.blocking {
        JFiles.writeString(webDir.resolve("index.html"), "<!doctype html><body>hi</body>")
        JFiles.writeString(webDir.resolve("app.js"), "console.log('hi');")
        JFiles.writeString(
          webDir.resolve("app.js.map"),
          """{"version":3,"sources":["App.scala"],"sourcesContent":["private source code"]}"""
        )
      }
      ws <- WebSocketBuilder2[IO]
      runtime <- rtRes.allocated.map(_._1) // leak fiber resource for test authContext
      app = MarcelServer
        .routes(
          runtime,
          schema,
          readPolicy,
          io.circe.Encoder.encodeUnit,
          defs,
          access = DeclaredAccess.inviteOnly,
          scopeRegistry = ScopeRegistry.empty,
          adminJobsEnabled = false,
          webDir = fs2.io.file.Path.fromNioPath(webDir),
          ws = ws,
          servedIndex = TestServedIndex.of(webDir)
        )
        .orNotFound
    yield (runtime, app, fs2.io.file.Path.fromNioPath(webDir), logPath)

  // GET /__marcel/files/*

  private def getStoredFile(storage: FileStorageBackend, uri: Uri): IO[Response[IO]] =
    stand(fileStorage = Some(storage)).flatMap((_, app, _, _) =>
      app.run(Request[IO](Method.GET, uri))
    )

  test("GET /__marcel/files/content/* serves local user content with no-cache headers") {
    val storage = LocalFileStorage(JFiles.createTempDirectory("server-spec-files-"))
    for
      _ <- IO.fromEither(
        storage
          .put_!(fileAt("uploads/site logo.txt"), "logo".getBytes, None, WriteMode.Replace)
          .left
          .map(failure => new RuntimeException(failure.toString))
      )
      resp <- getStoredFile(storage, uri"/__marcel/files/content/uploads/site%20logo.txt")
      body <- resp.as[String]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "logo")
      assertEquals(
        resp.headers.get[headers.`Cache-Control`].map(_.value),
        Some("no-cache")
      )
  }

  test("GET /__marcel/files/content/* proxies bytes from an S3-backed FileStorage") {
    val pngBytes = Array[Byte](1, 2, 3, 4)
    val stub = StubS3Client(objects = Map("app-1/uploads/site logo.png" -> pngBytes))
    val storage = S3FileStorage(stub, S3FileStorageConfig(bucket = "b", keyPrefix = "app-1"))
    for
      resp <- getStoredFile(storage, uri"/__marcel/files/content/uploads/site%20logo.png")
      body <- resp.body.compile.to(Array)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body.toList, pngBytes.toList)
      assertEquals(
        resp.headers.get[headers.`Cache-Control`].map(_.value),
        Some("no-cache")
      )
      assertEquals(
        resp.headers.get[headers.`Content-Type`].map(_.mediaType),
        Some(MediaType.image.png)
      )
  }

  test("GET /__marcel/files/content/* serves a key as it is, on disk and from S3 alike") {
    val root = JFiles.createTempDirectory("server-spec-keys-")
    JFiles.createDirectories(root.resolve("user-content/avatars"))
    JFiles.write(root.resolve("user-content/avatars/a.png"), Array[Byte](1))
    JFiles.write(root.resolve("user-content/ b.png"), Array[Byte](2))
    JFiles.write(root.resolve("user-content/c+d.png"), Array[Byte](3))
    val local = LocalFileStorage(root)
    val s3 = S3FileStorage(
      StubS3Client(objects =
        Map(
          "app-1/avatars/a.png" -> Array[Byte](1),
          "app-1/ b.png" -> Array[Byte](2),
          "app-1/c+d.png" -> Array[Byte](3)
        )
      ),
      S3FileStorageConfig(bucket = "b", keyPrefix = "app-1")
    )
    val uris = List(
      uri"/__marcel/files/content/avatars/a.png",
      uri"/__marcel/files/content/%20b.png",
      uri"/__marcel/files/content/b.png",
      uri"/__marcel/files/content/avatars//a.png",
      uri"/__marcel/files/content/./avatars/a.png",
      uri"/__marcel/files/content/c%2Bd.png",
      uri"/__marcel/files/content/c+d.png",
      Uri(path = Uri.Path.unsafeFromString("/__marcel/files/content/c%G1d.png"))
    )
    val expected = List(
      Status.Ok,
      Status.Ok,
      Status.NotFound,
      Status.NotFound,
      Status.NotFound,
      Status.Ok,
      Status.Ok,
      Status.NotFound
    )
    List(local, s3)
      .traverse(storage => uris.traverse(getStoredFile(storage, _).map(_.status)))
      .map(statuses => assertEquals(statuses, List(expected, expected)))
  }

  private final case class Served(
      name: String,
      status: Status,
      body: Vector[Byte],
      mediaType: Option[String],
      disposition: Option[String]
  )

  private def localStorage(): FileStorageBackend =
    LocalFileStorage(JFiles.createTempDirectory("server-spec-uploads-"))

  private def s3Storage(): FileStorageBackend =
    S3FileStorage(StubS3Client(), S3FileStorageConfig(bucket = "b", keyPrefix = "app-1"))

  private def servedUpload(storage: FileStorageBackend, content: FileContent): IO[Served] =
    for
      (runtime, app, _, _) <- stand(fileStorage = Some(storage), withDocuments = true)
      _ <- runtime.invoke(
        AttachDocumentHandler,
        AttachDocument(content),
        clientReqId = ClientReqId(java.util.UUID.randomUUID().toString)
      )
      db <- runtime.state
      key = db
        .getOrElse(documentDef.name, Map.empty)
        .values
        .flatMap(_.get("file").flatMap(_.asString))
        .headOption
        .getOrElse(fail(s"no document committed: $db"))
      resp <- app.run(
        Request[IO](
          Method.GET,
          Uri.unsafeFromString("/" + StoredFileRoute.contentUrl(StoredFileRoute.Mount, key))
        )
      )
      body <- resp.body.compile.to(Vector)
    yield Served(
      key.split('/').last,
      resp.status,
      body,
      resp.headers
        .get[headers.`Content-Type`]
        .map(found => s"${found.mediaType.mainType}/${found.mediaType.subType}"),
      resp.headers.get[headers.`Content-Disposition`].map(_.dispositionType)
    )

  test("GET /__marcel/files/content/* serves a committed upload under its file name and type") {
    val pdf = FileContent("nota fiscal", Some("application/pdf"), Vector[Byte](37, 80, 68, 70))
    val docx = FileContent(
      "contrato.docx",
      Some("application/vnd.openxmlformats-officedocument.wordprocessingml.document"),
      Vector[Byte](80, 75)
    )
    val text = FileContent("Relatório 50% ç.txt", Some("text/plain"), Vector[Byte](104, 105))
    List(() => localStorage(), () => s3Storage(), () => InMemoryFileStorage())
      .traverse_(storage =>
        for
          servedPdf <- servedUpload(storage(), pdf)
          servedDocx <- servedUpload(storage(), docx)
          servedText <- servedUpload(storage(), text)
        yield
          assertEquals(
            servedPdf,
            Served("nota fiscal.pdf", Status.Ok, pdf.bytes, Some("application/pdf"), None)
          )
          assertEquals(
            servedDocx,
            Served("contrato.docx", Status.Ok, docx.bytes, docx.mediaType, Some("attachment"))
          )
          assertEquals(
            servedText,
            Served("Relatório 50 ç.txt", Status.Ok, text.bytes, Some("text/plain"), None)
          )
      )
  }

  test("GET /__marcel/files/content/* downloads an upload a browser could run, shows an image") {
    val uploads = List(
      FileContent("page.html", Some("text/html"), Vector[Byte](60)),
      FileContent("logo.svg", Some("image/svg+xml"), Vector[Byte](60)),
      FileContent("photo.png", Some("image/png"), Vector[Byte](1))
    )
    List(() => localStorage(), () => s3Storage(), () => InMemoryFileStorage())
      .traverse_(storage =>
        uploads.traverse(servedUpload(storage(), _)).map { served =>
          assertEquals(
            served.map(found => (found.name, found.mediaType, found.disposition)),
            List(
              ("page.html", Some("text/html"), Some("attachment")),
              ("logo.svg", Some("image/svg+xml"), Some("attachment")),
              ("photo.png", Some("image/png"), None)
            )
          )
        }
      )
  }

  test("GET /__marcel/files/content/* answers the type S3 stored, else the name's type") {
    val scan = FileContent("scan", Some("image/x-marcel-scan"), Vector[Byte](1, 2))
    val drawing = FileContent("drawing", Some("image/x-marcel+xml"), Vector[Byte](60))
    for
      fromS3 <- servedUpload(s3Storage(), scan)
      xmlFromS3 <- servedUpload(s3Storage(), drawing)
      fromDisk <- servedUpload(localStorage(), scan)
    yield
      assertEquals(
        fromS3,
        Served("scan", Status.Ok, scan.bytes, Some("image/x-marcel-scan"), None)
      )
      assertEquals(
        xmlFromS3,
        Served("drawing", Status.Ok, drawing.bytes, Some("image/x-marcel+xml"), Some("attachment"))
      )
      assertEquals(fromDisk.disposition, Some("attachment"))
  }

  test(
    "GET /__marcel/files/content/* serves an upload declared octet-stream with its name's type"
  ) {
    val report = FileContent("report.pdf", Some("application/octet-stream"), Vector[Byte](37, 80))
    servedUpload(s3Storage(), report).map(served =>
      assertEquals(
        served,
        Served("report.pdf", Status.Ok, report.bytes, Some("application/pdf"), None)
      )
    )
  }

  test(
    "GET /__marcel/files/content/* types a name that starts with its dot alike on every backend"
  ) {
    val root = JFiles.createTempDirectory("server-spec-dotted-")
    JFiles.createDirectories(root.resolve("user-content/legacy"))
    JFiles.write(root.resolve("user-content/legacy/.png"), Array[Byte](1))
    val memory = InMemoryFileStorage()
    memory.put_!(fileAt("legacy/.png"), Array[Byte](1), None, WriteMode.Replace): Unit
    val s3 = S3FileStorage(
      StubS3Client(objects = Map("legacy/.png" -> Array[Byte](1))),
      S3FileStorageConfig(bucket = "b")
    )
    List(LocalFileStorage(root), memory, s3)
      .traverse(storage =>
        getStoredFile(storage, uri"/__marcel/files/content/legacy/.png")
          .map(_.headers.get[headers.`Content-Type`].map(_.mediaType))
      )
      .map(types => assertEquals(types, List.fill(3)(Some(MediaType.image.png))))
  }

  test("GET /__marcel/files/content/* downloads a stored file outside the upload prefix too") {
    val storage = S3FileStorage(
      StubS3Client(objects = Map("uploads/page.html" -> Array[Byte](60))),
      S3FileStorageConfig(bucket = "b")
    )
    getStoredFile(storage, uri"/__marcel/files/content/uploads/page.html").map(resp =>
      assertEquals(
        resp.headers.get[headers.`Content-Disposition`].map(_.dispositionType),
        Some("attachment")
      )
    )
  }

  test("GET /__marcel/files/content/* shows only images but SVG, audio, video, PDF, plain text") {
    val stored = List(
      ("image/png", "image/png", None),
      ("image/jpeg", "image/jpeg", None),
      ("image/webp", "image/webp", None),
      ("audio/mpeg", "audio/mpeg", None),
      ("video/mp4", "video/mp4", None),
      ("application/pdf", "application/pdf", None),
      ("text/plain", "text/plain", None),
      ("text/plain; charset=utf-8", "text/plain", None),
      ("image/svg+xml", "image/svg+xml", Some("attachment")),
      ("Image/SVG+XML", "image/svg+xml", Some("attachment")),
      ("image/svg+xml; charset=utf-8", "image/svg+xml", Some("attachment")),
      ("image/x-marcel+xml", "image/x-marcel+xml", Some("attachment")),
      ("audio/x-marcel+xml", "audio/x-marcel+xml", Some("attachment")),
      ("video/x-marcel+xml", "video/x-marcel+xml", Some("attachment")),
      ("text/xml", "text/xml", Some("attachment")),
      ("application/xml", "application/xml", Some("attachment")),
      ("application/xhtml+xml", "application/xhtml+xml", Some("attachment")),
      ("text/html", "text/html", Some("attachment")),
      ("text/javascript", "text/javascript", Some("attachment")),
      ("application/json", "application/json", Some("attachment"))
    )
    val untyped = List(
      "photo.png" -> ("image/png", None),
      "notes" -> ("application/octet-stream", Some("attachment"))
    )
    val storage = s3Storage()
    stored.zipWithIndex.foreach { case ((mediaType, _, _), index) =>
      storage.put_!(
        fileAt(s"uploads/f$index"),
        Array[Byte](1),
        Some(MediaType.unsafeParse(mediaType)),
        WriteMode.Replace
      ): Unit
    }
    untyped.foreach((name, _) =>
      storage.put_!(fileAt(s"uploads/$name"), Array[Byte](1), None, WriteMode.Replace): Unit
    )
    val keys = stored.indices.map(index => s"uploads/f$index") ++ untyped.map("uploads/" + _._1)
    for
      (_, app, _, _) <- stand(fileStorage = Some(storage))
      served <- keys.toList.traverse(key =>
        app
          .run(Request[IO](Method.GET, Uri.unsafeFromString(s"/__marcel/files/content/$key")))
          .map(resp =>
            (
              resp.headers
                .get[headers.`Content-Type`]
                .map(found => s"${found.mediaType.mainType}/${found.mediaType.subType}"),
              resp.headers.get[headers.`Content-Disposition`].map(_.dispositionType)
            )
          )
      )
    yield assertEquals(
      served,
      (stored.map((_, served, disposition) => served -> disposition) ++ untyped.map(_._2))
        .map((mediaType, disposition) => (Some(mediaType), disposition))
    )
  }

  private val storedFileUri = uri"/__marcel/files/content/uploads/a.png"
  private val backendDetail = "s3://fleet-bucket/app-1/secret-key"

  test("GET /__marcel/files/content/* answers 404 for a file the backend lacks") {
    getStoredFile(FailingFileStorage(PortFailure.Known(FileStorageError.NotFound)), storedFileUri)
      .map(resp => assertEquals(resp.status, Status.NotFound))
  }

  test("GET /__marcel/files/content/* answers 404 when S3 refuses a read with AccessDenied") {
    val storage = S3FileStorage(
      StubS3Client.refusing(403, "AccessDenied"),
      S3FileStorageConfig(bucket = "b")
    )
    getStoredFile(storage, storedFileUri).map(resp => assertEquals(resp.status, Status.NotFound))
  }

  test("GET /__marcel/files/content/* answers any other backend failure with an opaque 502") {
    List(
      PortFailure.Known(FileStorageError.Other("SignatureDoesNotMatch", backendDetail)),
      PortFailure.NotSent(backendDetail),
      PortFailure.OutcomeUnknown(backendDetail),
      PortFailure.KeyConflict(backendDetail)
    ).traverse_(failure =>
      for
        resp <- getStoredFile(FailingFileStorage(failure), storedFileUri)
        body <- resp.as[String]
      yield
        assertEquals(resp.status, Status.BadGateway, failure.toString)
        assert(body.contains(FrameworkErrors.InternalError), body)
        assert(!body.contains(backendDetail), s"the 502 body leaked the backend detail: $body")
        assert(
          !body.contains("SignatureDoesNotMatch"),
          s"the 502 body leaked the backend code: $body"
        )
    )
  }

  private final class FailingFileStorage(failure: PortFailure[FileStorageError])
      extends FileStorageBackend:

    def read_!(file: StoredFileRef)(using
        ReadEffect
    ): Either[PortFailure[FileStorageError], Array[Byte]] = Left(failure)

    override private[marcel] def put_!(
        file: StoredFileRef,
        bytes: Array[Byte],
        contentType: Option[MediaType],
        mode: WriteMode
    )(using IdempotentWriteEffect): Either[PortFailure[FileStorageBackend.WriteError], Unit] =
      Left(PortFailure.OutcomeUnknown("a failing storage never writes"))

    override private[marcel] def delete_!(file: StoredFileRef)(using
        IdempotentWriteEffect
    ): Either[PortFailure[FileStorageBackend.CleanupError], Unit] = Left(
      PortFailure.NotSent("unused")
    )

    override private[marcel] def listUploads_!(using
        ReadEffect
    ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]] = Left(
      PortFailure.NotSent("unused")
    )

    def url(file: StoredFileRef): String = "unused"

  test("POST /__marcel/commands/:name happy path -> 200 + {txn, clientReqId, patch}") {
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(
        args = Json.obj("name" -> "Alice".asJson),
        clientReqId = "rid-1"
      )
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      // clientReqId echoed so the frontend can correlate response -> its dispatched action without
      // peeking inside the patch payload.
      assertEquals(
        json.hcursor.downField("clientReqId").as[String].toOption,
        Some("rid-1")
      )
      // txn at top level is the watermark anchor. The authorized patch carries the actual
      // client-visible Db changes for this actor.
      val txn = json.hcursor.downField("txn").as[String].toOption
      assert(txn.exists(_.nonEmpty), s"missing or empty txn in response: $json")
      assertEquals(
        json.hcursor
          .downField("patch")
          .downField("baseCursor")
          .as[String]
          .toOption,
        Some("")
      )
      assertEquals(
        json.hcursor
          .downField("patch")
          .downField("clientReqIds")
          .as[Vector[String]]
          .toOption,
        Some(Vector("rid-1"))
      )
      val memberUpserts = json.hcursor
        .downField("patch")
        .downField("upserts")
        .downField("member")
        .focus
        .flatMap(_.asObject)
        .getOrElse(JsonObject.empty)
      assert(memberUpserts.nonEmpty, s"expected member upsert in authorized patch; got $json")
  }

  test("POST /__marcel/queries/:name happy path -> 200 + {result}") {
    for
      (_, app, _, _) <- stand()
      body = Json.obj("args" -> Json.obj("msg" -> "hi".asJson))
      req = Request[IO](Method.POST, uri"/__marcel/queries/ping").withEntity(body)
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(
        json.hcursor.downField("result").downField("reply").as[String].toOption,
        Some("pong:hi")
      )
  }

  test("POST /__marcel/queries/:name unknown -> 404 UNKNOWN_QUERY") {
    for
      (_, app, _, _) <- stand()
      req = Request[IO](Method.POST, uri"/__marcel/queries/nope")
        .withEntity(Json.obj("args" -> Json.obj()))
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.NotFound)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("UNKNOWN_QUERY"))
  }

  test(
    "POST /__marcel/commands/:name refuses framework system handlers -> 404 (token bypass guard)"
  ) {
    // RegisterUser/ChangePassword/BootstrapFirstAdmin are reachable only via /auth/...; exposing
    // them on the generic command route would let an attacker invoke them with chosen args (e.g.
    // mint a superuser via BootstrapFirstAdmin, bypassing the bootstrap token). They must be
    // invisible here.
    def systemReq(name: String): Request[IO] =
      Request[IO](Method.POST, Uri.unsafeFromString(s"/__marcel/commands/$name"))
        .withEntity(
          CommandRequest(
            args = Json.obj("email" -> "x@y.com".asJson),
            clientReqId = "rid-sys"
          ).asJson
        )
    def assert404(name: String, resp: Response[IO]): IO[Unit] =
      resp.as[Json].map { json =>
        assertEquals(resp.status, Status.NotFound, s"$name should be 404, got ${resp.status}")
        assertEquals(
          json.hcursor.downField("error").as[String].toOption,
          Some("UNKNOWN_COMMAND"),
          s"$name body: $json"
        )
      }
    for
      (_, app, _, _) <- stand()
      r1 <- app.run(systemReq("RegisterUser"))
      _ <- assert404("RegisterUser", r1)
      r2 <- app.run(systemReq("ChangePassword"))
      _ <- assert404("ChangePassword", r2)
      r3 <- app.run(systemReq("BootstrapFirstAdmin"))
      _ <- assert404("BootstrapFirstAdmin", r3)
    yield ()
  }

  test("POST /__marcel/commands/:name filters response patch through ReadPolicy") {
    for
      (rt, app, _, _) <- stand(HideMembersReadPolicy)
      body = CommandRequest(
        args = Json.obj("name" -> "Hidden".asJson),
        clientReqId = "rid-hidden-post"
      )
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      resp <- app.run(req)
      json <- resp.as[Json]
      raw <- rt.state
    yield
      assertEquals(resp.status, Status.Ok)
      assert(raw.get(EntityName("member")).exists(_.nonEmpty), "command should still persist")
      assertEquals(
        json.hcursor.downField("patch").downField("upserts").downField("member").focus,
        None
      )
      assertEquals(
        json.hcursor.downField("patch").downField("deletes").downField("member").focus,
        None
      )
  }

  test("POST /__marcel/commands/:name with rejection -> 422 with errors[].code") {
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(args = Json.obj("name" -> "".asJson), clientReqId = "rid-2")
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(rejectionCodes(json), Vector("EMPTY_NAME"))
  }

  test("POST /__marcel/commands/:name blocked by authenticated command rule -> 401") {
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(
        args = Json.obj("name" -> "Private".asJson, "ownerId" -> owner.value.asJson),
        clientReqId = "rid-auth-rule-login"
      )
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_private_member").withEntity(
        body.asJson
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(rejectionCodes(json), Vector("REQUIRES_LOGIN"))
  }

  test("POST /__marcel/commands/:name blocked by command owner rule -> 403") {
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    val actor = RefTo[User]("019e2188-aaaa-7000-8000-other000001")
    val secret = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(secret)
    val cfg = AuthConfig(secret = secret)
    for
      (opts, _) <- opts0
      _ <- seedMember(opts.dbPath, userWithScopes(actor))
      runtime <- Runtime.create(opts).allocated.map(_._1)
      webDir <- IO(JFiles.createTempDirectory("server-spec-command-auth-web-"))
      ws <- WebSocketBuilder2[IO]
      app = AuthMiddleware(cfg, runtime.currentDb)(
        MarcelServer.routes(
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
      ).orNotFound
      token = JwtCodec.sign(secret, actor, Instant.now(), 1.hour)
      body = CommandRequest(
        args = Json.obj("name" -> "Private".asJson, "ownerId" -> owner.value.asJson),
        clientReqId = "rid-auth-rule-owner"
      )
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_private_member")
        .withEntity(body.asJson)
        .withHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(rejectionCodes(json), Vector("FORBIDDEN"))
  }

  test("POST /__marcel/commands/:name unknown command -> 404") {
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(args = Json.obj(), clientReqId = "rid-3")
      req = Request[IO](Method.POST, uri"/__marcel/commands/ghost").withEntity(body.asJson)
      resp <- app.run(req)
    yield assertEquals(resp.status, Status.NotFound)
  }

  test("POST /__marcel/commands/:name with args that fail decoder -> 422 INVALID_ARGS") {
    for
      (_, app, _, _) <- stand()
      // Missing required `name` field — handler's argsDecoder will fail.
      body = CommandRequest(args = Json.obj(), clientReqId = "rid-4")
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      assertEquals(rejectionCodes(json), Vector("INVALID_ARGS"))
  }

  test("a command nested beyond the level limit is refused with 400") {
    val nested =
      (1 to RequestJson.MaxLevels).foldLeft(Json.obj())((inner, _) => Json.obj("name" -> inner))
    for
      (_, app, _, logPath) <- stand()
      response <- app.run(
        Request[IO](Method.POST, uri"/__marcel/commands/create_member")
          .withEntity(CommandRequest(args = nested, clientReqId = "rid-nested").asJson)
      )
      events <- EventStore.readAll(logPath)
    yield
      assertEquals(response.status, Status.BadRequest)
      assertEquals(events, Nil)
  }

  test("POST /__marcel/commands/:name rejects non-object args as 422 INVALID_ARGS") {
    for
      (_, app, _, _) <- stand()
      responses <- List(Json.Null, Json.arr(), Json.fromString("args")).zipWithIndex.traverse {
        case (args, index) =>
          val body = CommandRequest(args = args, clientReqId = s"rid-shape-$index")
          val request =
            Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
          app.run(request).flatMap(response => response.as[Json].map(response.status -> _))
      }
    yield responses.foreach { case (status, json) =>
      assertEquals(status, Status.UnprocessableContent)
      assertEquals(rejectionCodes(json), Vector("INVALID_ARGS"))
    }
  }

  test("POST /__marcel/commands/:name with WriterError -> 422 errors[].code (INVALID_ENUM_VALUE)") {
    // The handler emits a non-string value for an enum field.
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(args = Json.obj("content" -> "hi".asJson), clientReqId = "rid-enum")
      req = Request[IO](Method.POST, uri"/__marcel/commands/send_message").withEntity(body.asJson)
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      val errors = json.hcursor
        .downField("errors")
        .as[Vector[Json]]
        .toOption
        .getOrElse(Vector.empty)
      assertEquals(errors.size, 1)
      val first = errors.head.hcursor
      assertEquals(first.get[String]("code"), Right("INVALID_ENUM_VALUE"))
      assertEquals(first.get[String]("kind"), Right("field"))
      assertEquals(first.get[String]("field"), Right("role"))
      assert(
        first.get[String]("text").toOption.exists(_.contains("Member, Assistant")),
        s"expected message to enumerate allowed values, got: $json"
      )
  }

  test("a rejection body carries the locale-independent error next to the rendered sentence") {
    // Both halves, and neither is redundant: the browser shell re-renders `message` itself when
    // the reader switches language, while a script or a webhook consumer has no catalog and needs
    // `text`. The rendering happens at the HTTP boundary — the shared codec also writes the event
    // log, which must stay locale-independent forever.
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(args = Json.obj("content" -> "hi".asJson), clientReqId = "rid-text")
      req = Request[IO](Method.POST, uri"/__marcel/commands/send_message").withEntity(body.asJson)
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.UnprocessableContent)
      val first = json.hcursor.downField("errors").downArray
      val message = first
        .get[marcel.i18n.Message]("message")
        .fold(failure => fail(s"no Message on the wire: ${failure.getMessage}"), identity)
      assertEquals(
        message,
        marcel.i18n.Message(
          marcel.i18n.FrameworkCopy.fieldMustBeOneOf,
          "field" -> "role",
          "allowed" -> "Member, Assistant"
        )
      )
      // `text` is that same message rendered once, for this request's language.
      assertEquals(
        first.get[String]("text"),
        Right(marcel.i18n.Messages.source(message))
      )
  }

  test("POST /__marcel/commands/:name with WriterError persists CommandRejected to the log") {
    // Verifies the second half of the fix: the rejection is durable. Replay must see a
    // CommandRejected, not the original (invalid) EntityCreated draft.
    for
      (_, app, _, logPath) <- stand()
      body = CommandRequest(args = Json.obj("content" -> "hi".asJson), clientReqId = "rid-enum-log")
      req = Request[IO](Method.POST, uri"/__marcel/commands/send_message").withEntity(body.asJson)
      _ <- app.run(req)
      events <- EventStore.readAll(logPath)
    yield
      assertEquals(events.size, 1, s"expected exactly one event, got: $events")
      events.head match
        case rej: Event.CommandRejected =>
          assertEquals(rej.errors.map(OperationError.code), List("INVALID_ENUM_VALUE"))
          assertEquals(rej.clientReqId, ClientReqId("rid-enum-log"))
        case other => fail(s"expected CommandRejected, got: $other")
  }

  test("POST /__marcel/commands/:name with WriterError dedupes by clientReqId on retry") {
    // Two POSTs with the same clientReqId must both return 422 with the same body — the second
    // hit is served from the dedup cache without re-running the handler.
    for
      (_, app, _, logPath) <- stand()
      body = CommandRequest(args = Json.obj("content" -> "hi".asJson), clientReqId = "rid-dedup")
      req = Request[IO](Method.POST, uri"/__marcel/commands/send_message").withEntity(body.asJson)
      r1 <- app.run(req)
      j1 <- r1.as[Json]
      r2 <- app.run(req)
      j2 <- r2.as[Json]
      events <- EventStore.readAll(logPath)
    yield
      assertEquals(r1.status, Status.UnprocessableContent)
      assertEquals(r2.status, Status.UnprocessableContent)
      assertEquals(j1, j2, "dedup must return identical body")
      // Crucially: the rejection is recorded only once, not duplicated.
      assertEquals(events.size, 1, s"expected one persisted rejection, got: $events")
  }

  test(
    "POST /__marcel/commands/:name retried with same clientReqId confirms without replaying raw events"
  ) {
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(args = Json.obj("name" -> "Bob".asJson), clientReqId = "rid-cache")
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      r1 <- app.run(req)
      j1 <- r1.as[Json]
      r2 <- app.run(req)
      j2 <- r2.as[Json]
    yield
      assertEquals(r1.status, Status.Ok)
      assertEquals(r2.status, Status.Ok)
      assertEquals(j1.hcursor.downField("clientReqId").as[String], Right("rid-cache"))
      assertEquals(j2.hcursor.downField("clientReqId").as[String], Right("rid-cache"))
      assertEquals(
        j1.hcursor.downField("patch").downField("clientReqIds").as[Vector[String]],
        Right(Vector("rid-cache"))
      )
      assertEquals(
        j2.hcursor.downField("patch").downField("clientReqIds").as[Vector[String]],
        Right(Vector("rid-cache"))
      )
      val firstUpserts = j1.hcursor
        .downField("patch")
        .downField("upserts")
        .downField("member")
        .focus
        .flatMap(_.asObject)
        .getOrElse(JsonObject.empty)
      val retryUpserts = j2.hcursor
        .downField("patch")
        .downField("upserts")
        .downField("member")
        .focus
        .flatMap(_.asObject)
        .getOrElse(JsonObject.empty)
      assert(firstUpserts.nonEmpty, s"first response should include committed member: $j1")
      assertEquals(
        retryUpserts.toMap,
        firstUpserts.toMap,
        s"retry response should replay the original visible patch: $j2"
      )
  }

  test("GET /__marcel/db returns {db, cursor} after a command was committed") {
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(args = Json.obj("name" -> "Dora".asJson), clientReqId = "rid-db")
      _ <- app.run(
        Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      )
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/db"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      val users = json.hcursor.downField("db").downField("member").focus.flatMap(_.asObject)
      assert(users.exists(_.nonEmpty), s"expected at least 1 member in /__marcel/db, got $json")
      val cursor = json.hcursor.downField("cursor").as[String].toOption
      assert(cursor.exists(_.nonEmpty), "cursor should be a non-empty event id")
  }

  test("GET /__marcel/db/:entity returns just that entity's instances") {
    for
      (_, app, _, _) <- stand()
      body = CommandRequest(args = Json.obj("name" -> "Eli".asJson), clientReqId = "rid-e")
      _ <- app.run(
        Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      )
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/db/member"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assert(json.asObject.exists(_.nonEmpty), "expected at least one member")
  }

  test("GET /__marcel/db/:entity/:ref returns the instance or 404") {
    for
      (rt, app, _, _) <- stand()
      _ <- rt.append(
        EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("F")))
      )
      // grab the ref via state
      db <- rt.state
      ref = db(EntityName("member")).keys.head
      ok <- app.run(
        Request[IO](Method.GET, Uri.unsafeFromString(s"/__marcel/db/member/${ref.value}"))
      )
      okJson <- ok.as[Json]
      missing <- app.run(Request[IO](Method.GET, uri"/__marcel/db/member/does-not-exist"))
    yield
      assertEquals(ok.status, Status.Ok)
      assertEquals(okJson.hcursor.downField("name").as[String].toOption, Some("F"))
      assertEquals(missing.status, Status.NotFound)
  }

  test("GET /__marcel/db filters the initial snapshot through ReadPolicy") {
    for
      (rt, app, _, _) <- stand(HideMembersReadPolicy)
      _ <- rt.append(
        EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("Hidden")))
      )
      _ <- rt.append(
        EventDraft.EntityCreated(
          EntityName("message"),
          Map(
            "role" -> Json.fromString("Member"),
            "content" -> Json.fromString("Visible")
          )
        )
      )
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/db"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.hcursor.downField("db").downField("member").focus, None)
      val messages = json.hcursor.downField("db").downField("message").focus.flatMap(_.asObject)
      assert(messages.exists(_.nonEmpty), s"expected visible message rows, got $json")
  }

  test("GET /__marcel/db/:entity and /__marcel/db/:entity/:ref hide rows denied by ReadPolicy") {
    for
      (rt, app, _, _) <- stand(HideMembersReadPolicy)
      _ <- rt.append(
        EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("Hidden")))
      )
      db <- rt.state
      ref = db(EntityName("member")).keys.head
      listResp <- app.run(Request[IO](Method.GET, uri"/__marcel/db/member"))
      listJson <- listResp.as[Json]
      refResp <- app.run(
        Request[IO](Method.GET, Uri.unsafeFromString(s"/__marcel/db/member/${ref.value}"))
      )
    yield
      assertEquals(listResp.status, Status.Ok)
      assertEquals(listJson.asObject.map(_.isEmpty), Some(true))
      assertEquals(refResp.status, Status.NotFound)
  }

  test("GET /__marcel/db hides system User rows even with ReadPolicy.unsafeUnfiltered") {
    for
      (rt, app, _, _) <- stand(ReadPolicy.unsafeUnfiltered)
      userEntity = MarcelEntity.of[User].name
      _ <- rt.invokeByName(
        CommandName("RegisterUser"),
        Json.obj(
          "email" -> "hidden-user@example.com".asJson,
          "hashedPassword" -> "hashed-password".asJson
        ),
        actor = None,
        causation = None,
        clientReqId = ClientReqId("rid-system-user")
      )
      raw <- rt.state
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/db"))
      json <- resp.as[Json]
    yield
      assert(raw.contains(userEntity), s"test setup should create a raw User row: $raw")
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.hcursor.downField("db").downField(userEntity.value).focus, None)
  }

  test("GET /__marcel/db uses RuntimeOptions.denyAll when no readPolicy is configured") {
    for
      (opts, _) <- opts0
      rt <- Runtime.create(opts).allocated.map(_._1)
      webDir <- IO(JFiles.createTempDirectory("server-spec-default-policy-web-"))
      ws <- WebSocketBuilder2[IO]
      app = MarcelServer
        .routes(
          rt,
          schema,
          opts.readPolicy,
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
      _ <- rt.append(
        EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("Denied")))
      )
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/db"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.hcursor.downField("db").downField("member").focus, None)
  }

  test("GET /__marcel/schema returns SchemaDoc with all FieldDef kinds correctly encoded") {
    val richDef = EntityDef[Json](
      name = EntityName("rich"),
      fields = Map(
        "s" -> FieldDef.Str(required = true),
        "money" -> FieldDef.Money(required = true, currency = "USD", default = Some(0L)),
        "status" -> FieldDef
          .Enum(required = true, enumName = EnumName("Status"), values = List("a", "b")),
        "owner" -> FieldDef.Ref(required = false, entity = EntityName("member"))
      )
    )

    val richSchema = SchemaDoc(
      entities = List(SchemaEntityDoc.fromEntityDef(richDef, Version(2))),
      commands = Nil,
      secrets = Nil,
      crons = Nil
    )

    for
      (opts, _) <- opts0
      rt <- Runtime.create(opts).allocated.map(_._1)
      ws <- WebSocketBuilder2[IO]
      app = MarcelServer
        .routes(
          rt,
          richSchema,
          ReadPolicy.unsafeUnfiltered,
          io.circe.Encoder.encodeUnit,
          Map(richDef.name -> richDef),
          access = DeclaredAccess.inviteOnly,
          scopeRegistry = ScopeRegistry.empty,
          adminJobsEnabled = false,
          webDir = fs2.io.file.Path("./web"),
          ws = ws,
          servedIndex = TestServedIndex.of(JPath.of("./web"))
        )
        .orNotFound
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/schema"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      // Drill into rich.fields.money
      val fields = json.hcursor
        .downField("entities")
        .downArray
        .downField("fields")

      val money = fields.downField("money")
      assertEquals(money.downField("kind").as[String].toOption, Some("money"))
      assertEquals(money.downField("currency").as[String].toOption, Some("USD"))

      val status = fields.downField("status")
      assertEquals(status.downField("kind").as[String].toOption, Some("enum"))
      assertEquals(
        status.downField("values").as[List[String]].toOption,
        Some(List("a", "b"))
      )

      val owner = fields.downField("owner")
      assertEquals(owner.downField("kind").as[String].toOption, Some("ref"))
      assertEquals(owner.downField("entity").as[String].toOption, Some("member"))
  }

  // Static assets

  // Plain-text decoder needed because the file imports CirceEntityCodec which would override
  // the default String decoder. Used only for the static-asset assertions below.
  private given textDecoder: EntityDecoder[IO, String] =
    EntityDecoder.text[IO]

  test("GET / returns webDir/index.html with no-cache header") {
    for
      (_, app, _, _) <- stand()
      resp <- app.run(Request[IO](Method.GET, uri"/"))
      body <- resp.as[String](using IO.asyncForIO, textDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assert(body.contains("<body>hi</body>"), s"unexpected body: $body")
      val cacheCtrl = resp.headers.get(org.typelevel.ci.CIString("Cache-Control"))
      assert(
        cacheCtrl.exists(_.head.value.contains("no-cache")),
        "Cache-Control: no-cache expected"
      )
  }

  test("GET /__marcel/app.js returns the bundle") {
    for
      (_, app, _, _) <- stand()
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/app.js"))
      body <- resp.as[String](using IO.asyncForIO, textDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assert(body.contains("console.log"), s"unexpected app.js content: $body")
  }

  test("GET /__marcel/ does not expose source maps or other web files") {
    for
      (_, app, _, _) <- stand()
      sourceMap <- app.run(Request[IO](Method.GET, uri"/__marcel/app.js.map"))
      sourceMapBody <- sourceMap.as[String](using IO.asyncForIO, textDecoder)
      index <- app.run(Request[IO](Method.GET, uri"/__marcel/index.html"))
    yield
      assertEquals(sourceMap.status, Status.NotFound)
      assert(!sourceMapBody.contains("private source code"))
      assertEquals(index.status, Status.NotFound)
  }

  test("GET /assets/* serves a promoted asset with Content-Type and no-cache") {
    for
      (_, app, webDir, _) <- stand()
      _ <- IO.blocking {
        val assets = webDir.toNioPath.resolve("assets")
        JFiles.createDirectories(assets)
        JFiles.writeString(assets.resolve("logo.png"), "PNGDATA")
      }
      resp <- app.run(Request[IO](Method.GET, uri"/assets/logo.png"))
      body <- resp.as[String](using IO.asyncForIO, textDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "PNGDATA")
      assertEquals(resp.contentType.map(_.mediaType), Some(MediaType.image.png))
      assertEquals(
        resp.headers.get(org.typelevel.ci.CIString("Cache-Control")).map(_.head.value),
        Some("no-cache")
      )
  }

  test("GET /assets/* serves nested paths") {
    for
      (_, app, webDir, _) <- stand()
      _ <- IO.blocking {
        val nested = webDir.toNioPath.resolve("assets").resolve("img")
        JFiles.createDirectories(nested)
        JFiles.writeString(nested.resolve("hero.svg"), "<svg/>")
      }
      resp <- app.run(Request[IO](Method.GET, uri"/assets/img/hero.svg"))
      body <- resp.as[String](using IO.asyncForIO, textDecoder)
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(body, "<svg/>")
  }

  test("GET /assets/* rejects path traversal out of the assets dir") {
    for
      (_, app, webDir, _) <- stand()
      _ <- IO.blocking {
        // A sibling of assets/ that must never be reachable via /assets/..
        JFiles.writeString(webDir.toNioPath.resolve("index.html"), "SECRET-SHELL")
      }
      // %2F so the URI doesn't normalize the `..` before our handler sees it.
      resp <- app.run(Request[IO](Method.GET, Uri.unsafeFromString("/assets/..%2Findex.html")))
    yield assertEquals(resp.status, Status.NotFound)
  }

  test("GET /assets/* returns 404 for a missing asset") {
    for
      (_, app, _, _) <- stand()
      resp <- app.run(Request[IO](Method.GET, uri"/assets/nope.png"))
    yield assertEquals(resp.status, Status.NotFound)
  }

  test("a page, an asset and a stored file read nobody, and an endpoint for admins does") {
    val storage = InMemoryFileStorage()
    val upload = Array[Byte](1, 2, 3)
    val _ = storage.put_!(fileAt("uploads/a.png"), upload, None, WriteMode.Replace)
    val secret = Array.fill[Byte](64)(1)
    val cookie = JwtCodec.sign(secret, RefTo[User]("ana"), Instant.now(), 1.hour)
    for
      (runtime, app, webDir, _) <- stand(fileStorage = Some(storage))
      _ <- IO.blocking {
        val assets = JFiles.createDirectories(webDir.toNioPath.resolve("assets"))
        JFiles.writeString(assets.resolve("logo.png"), "PNGDATA")
      }
      entitiesRead = AtomicReference(Set.empty[EntityName])
      currentDb = runtime.currentDb.map(db =>
        TypedDb.detached[Any](
          RecordingDb(db.rawDb, entity => entitiesRead.updateAndGet(_ + entity): Unit)
        )
      )
      signedIn = AuthMiddleware(AuthConfig(secret), currentDb)(app.mapK(OptionT.liftK)).orNotFound
      answers <- List(
        uri"/",
        uri"/assets/logo.png",
        storedFileUri,
        uri"/__marcel/admin/access"
      ).traverse(uri =>
        signedIn
          .run(Request[IO](Method.GET, uri).addCookie(AuthMiddleware.SessionCookieName, cookie))
          .map(response => (response.status, entitiesRead.getAndSet(Set.empty)))
      )
    yield assertEquals(
      answers,
      List(
        (Status.Ok, Set.empty),
        (Status.Ok, Set.empty),
        (Status.Ok, Set.empty),
        (Status.Unauthorized, Set(MarcelEntity.of[User].name, MarcelEntity.of[AppMembership].name))
      )
    )
  }

  private final class RecordingDb(rows: RawDb, onRead: EntityName => Unit)
      extends AbstractMap[EntityName, Map[Ref, EntityInstance]]:
    def get(entity: EntityName): Option[Map[Ref, EntityInstance]] =
      onRead(entity)
      rows.get(entity)
    def iterator: Iterator[(EntityName, Map[Ref, EntityInstance])] =
      rows.iterator.tapEach((entity, _) => onRead(entity))
    def removed(entity: EntityName): RawDb = rows.removed(entity)
    def updated[V >: Map[Ref, EntityInstance]](entity: EntityName, value: V): Map[EntityName, V] =
      rows.updated(entity, value)

  test("schemaDoc(opts) filters out entities with system = true") {
    val regularDef = EntityDef[Json](
      name = EntityName("regular"),
      fields = Map("name" -> FieldDef.Str(required = true))
    )
    val systemDef = EntityDef[Json](
      name = EntityName("hidden_marker"),
      fields = Map("name" -> FieldDef.Str(required = true)),
      system = true
    )
    val tmp = JFiles.createTempFile("schemadoc-spec-", ".db")
    val opts = RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = tmp,
      entities = List(regularDef, systemDef),
      ports = ()
    )
    val doc = MarcelServer.schemaDoc(opts)
    val names = doc.entities.map(_.name)
    assertEquals(names, List(EntityName("regular")))
    assert(
      !names.contains(EntityName("hidden_marker")),
      "system entity must not appear in schemaDoc"
    )
  }

  test("GET /__marcel/ws/commits without auth streams patches allowed by ReadPolicy") {
    for
      (opts, _) <- opts0
      text <- withLiveAuthApp(opts.copy(readPolicy = HideMembersReadPolicy), schema) {
        (runtime, _, baseUri) =>
          val wsUri = java.net.URI.create(
            s"ws://127.0.0.1:${baseUri.authority.flatMap(_.port).get}/__marcel/ws/commits"
          )
          firstWsText(wsUri) {
            runtime
              .appendBatch(
                List(
                  EventDraft.EntityCreated(
                    EntityName("member"),
                    Map("name" -> Json.fromString("Hidden"))
                  ),
                  EventDraft.EntityCreated(
                    EntityName("message"),
                    Map(
                      "role" -> Json.fromString("Member"),
                      "content" -> Json.fromString("Visible")
                    )
                  )
                )
              )
              .void
          }
      }
      json <- IO.fromEither(parse(text))
    yield
      assertEquals(json.hcursor.downField("events").focus, None)
      val patch = json.hcursor.downField("patch")
      val messageRows = patch.downField("upserts").downField("message").focus.flatMap(_.asObject)
      assert(messageRows.exists(_.nonEmpty), s"expected visible message upsert, got $json")
      assertEquals(patch.downField("upserts").downField("member").focus, None)
      assertEquals(patch.downField("deletes").downField("member").focus, None)
  }

  test("GET /__marcel/ws/commits with auth streams authorized patches, never raw events") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-wsactor001")
    val actorUser = User(
      actorRef,
      Instant.EPOCH,
      Instant.EPOCH,
      Email.unsafe("ws@x.com"),
      true,
      PermissionScopes.empty
    )
    for
      (opts, _) <- opts0
      _ <- seedMember(opts.dbPath, actorUser)
      text <- withLiveAuthApp(opts.copy(readPolicy = HideMembersReadPolicy), schema) {
        (runtime, secret, baseUri) =>
          val token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          val wsUri = java.net.URI.create(
            s"ws://127.0.0.1:${baseUri.authority.flatMap(_.port).get}/__marcel/ws/commits"
          )
          firstWsText(wsUri, cookie = Some(s"${AuthMiddleware.SessionCookieName}=$token")) {
            runtime
              .appendBatch(
                List(
                  EventDraft.EntityCreated(
                    EntityName("member"),
                    Map("name" -> Json.fromString("Hidden"))
                  ),
                  EventDraft.EntityCreated(
                    EntityName("message"),
                    Map(
                      "role" -> Json.fromString("Member"),
                      "content" -> Json.fromString("Visible")
                    )
                  )
                )
              )
              .void
          }
      }
      json <- IO.fromEither(parse(text))
    yield
      assertEquals(json.hcursor.downField("events").focus, None)
      val patch = json.hcursor.downField("patch")
      val messageRows = patch.downField("upserts").downField("message").focus.flatMap(_.asObject)
      assert(messageRows.exists(_.nonEmpty), s"expected visible message upsert, got $json")
      assertEquals(patch.downField("upserts").downField("member").focus, None)
      assertEquals(patch.downField("deletes").downField("member").focus, None)
  }

  test(
    "GET /__marcel/ws/commits accepts inbound slice subscriptions on a presence-enabled socket"
  ) {
    for
      (opts, _) <- opts0
      presenceOpts = opts.copy(
        entities = opts.entities :+ activityDef,
        readPolicy = ReadPolicy.unsafeUnfiltered
      )
      presenceSchema = schema.copy(
        entities = schema.entities :+ SchemaEntityDoc.fromEntityDef(activityDef, Version(1))
      )
      _ <- withLivePresenceApp(presenceOpts, presenceSchema) { (runtime, baseUri) =>
        for
          _ <- runtime
            .append(
              EventDraft.EntityCreated(
                activityDef.name,
                Map("label" -> Json.fromString("opened"))
              )
            )
            .void
          frames <- bidirectionalWsSession(wsUri(baseUri)) { session =>
            for
              snapshot <- session.next
              _ <- session.send(
                Json
                  .obj(
                    "subscribe" -> (CoveringKey.Latest(
                      activityDef.name,
                      1
                    ): CoveringKey).asJson
                  )
                  .noSpaces
              )
              hydration <- session.next
            yield (snapshot, hydration)
          }
          snapshotJson <- IO.fromEither(parse(frames._1))
          hydrationJson <- IO.fromEither(parse(frames._2))
        yield
          assertEquals(
            snapshotJson.hcursor.downField("presence").downField("online").as[List[String]],
            Right(Nil)
          )
          val rows = hydrationJson.hcursor
            .downField("hydration")
            .downField("upserts")
            .downField(activityDef.name.value)
            .focus
            .flatMap(_.asObject)
            .map(_.values.toList)
            .getOrElse(Nil)
          assertEquals(rows.flatMap(_.hcursor.get[String]("label").toOption), List("opened"))
      }
    yield ()
  }

  test("GET /__marcel/ws/commits answers an application heartbeat on the same socket") {
    for
      (opts, _) <- opts0
      _ <- withLivePresenceApp(opts, schema) { (_, baseUri) =>
        bidirectionalWsSession(wsUri(baseUri)) { session =>
          for
            _ <- session.next
            _ <- session.send(ClientWebSocketFrame.Ping.asJson.noSpaces)
            pong <- session.next
          yield assertEquals(
            decode[ServerWebSocketFrame](pong),
            Right(ServerWebSocketFrame.Pong)
          )
        }
      }
    yield ()
  }

  test("GET /__marcel/ws/commits skips a frame nested beyond the level limit") {
    val nested =
      (1 to RequestJson.MaxLevels).foldLeft(Json.obj())((inner, _) => Json.obj("label" -> inner))
    val nestedPing = Json.obj("ping" -> Json.True, "extra" -> nested).noSpaces
    for
      (opts, _) <- opts0
      _ <- withLivePresenceApp(opts, schema) { (_, baseUri) =>
        bidirectionalWsSession(wsUri(baseUri)) { session =>
          for
            _ <- session.next
            _ <- session.send(nestedPing)
            _ <- session.send(ClientWebSocketFrame.PresenceAnnounce("unknown").asJson.noSpaces)
            answer <- session.next
          yield
            assertEquals(decode[ClientWebSocketFrame](nestedPing), Right(ClientWebSocketFrame.Ping))
            assertEquals(
              decode[ServerWebSocketFrame](answer),
              Right(ServerWebSocketFrame.PresenceRejected)
            )
        }
      }
    yield ()
  }

  test(
    "GET /__marcel/ws/commits applies presence announce, rebind, leave, reject, and close transitions"
  ) {
    val firstSubject = "presence-subject-a"
    val secondSubject = "presence-subject-b"
    for
      (opts, _) <- opts0
      _ <- withLivePresenceApp(opts, schema) { (_, baseUri) =>
        val now = System.currentTimeMillis()
        for
          _ <- IO {
            marcel.effects.PresenceRegistry.register(
              "secret-a",
              firstSubject,
              Instant.ofEpochMilli(now)
            )
            marcel.effects.PresenceRegistry.register(
              "secret-b",
              secondSubject,
              Instant.ofEpochMilli(now)
            )
          }
          rejectedFrame <- bidirectionalWsSession(wsUri(baseUri)) { session =>
            for
              _ <- session.next // initial online snapshot proves the receive stream is live
              _ <- session.send(Json.obj("presence" -> Json.fromString("secret-a")).noSpaces)
              _ <- waitForPresence(
                marcel.effects.PresenceRegistry.isOnline(firstSubject),
                "first announce did not bind its subject"
              )
              // Repeating an announce for the same subject is a no-op. Rebinding below must fully
              // take the old subject offline; a duplicate count would leave it stranded online.
              _ <- session.send(Json.obj("presence" -> Json.fromString("secret-a")).noSpaces)
              _ <- session.send(Json.obj("presence" -> Json.fromString("secret-b")).noSpaces)
              _ <- waitForPresence(
                !marcel.effects.PresenceRegistry.isOnline(firstSubject) &&
                  marcel.effects.PresenceRegistry.isOnline(secondSubject),
                "rebind did not move the connection to the second subject"
              )
              _ <- session.send(Json.obj("presenceLeave" -> Json.True).noSpaces)
              _ <- waitForPresence(
                !marcel.effects.PresenceRegistry.isOnline(secondSubject),
                "explicit leave did not unbind the second subject"
              )
              // A second leave covers the already-unbound path. The unrecognized frame must be
              // ignored, so the next response belongs to the following unknown-secret announce.
              _ <- session.send(Json.obj("presenceLeave" -> Json.True).noSpaces)
              _ <- session.send(Json.obj("unrecognized" -> Json.True).noSpaces)
              _ <- session.send(Json.obj("presence" -> Json.fromString("unknown")).noSpaces)
              rejected <- session.next
              _ <- session.send(Json.obj("presence" -> Json.fromString("secret-b")).noSpaces)
              _ <- waitForPresence(
                marcel.effects.PresenceRegistry.isOnline(secondSubject),
                "announce after leave did not rebind the connection"
              )
            yield rejected
          }
          rejectedJson <- IO.fromEither(parse(rejectedFrame))
          _ = assertEquals(
            rejectedJson.hcursor.downField("presence").downField("rejected").as[Boolean],
            Right(true)
          )
          _ <- waitForPresence(
            !marcel.effects.PresenceRegistry.isOnline(secondSubject),
            "socket close did not unbind the final subject"
          )
        yield ()
      }
    yield ()
  }

  test("GET /__marcel/admin/jobs without auth returns 401 REQUIRES_LOGIN") {
    for
      (app, _, _) <- standWithAuth(adminJobsEnabled = true)
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/jobs"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("REQUIRES_LOGIN"))
  }

  test("GET /__marcel/admin/jobs is disabled by default") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00000")
    for
      (app, secret, _) <- standWithAuth()
      token = JwtCodec.sign(
        secret,
        actorRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
    yield assertEquals(resp.status, Status.NotFound)
  }

  test("GET /__marcel/admin/jobs with the marcel:admin scope returns jobs debug payload") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00001")
    for
      (app, secret, _) <- standWithAuth(
        adminJobsEnabled = true,
        seedUsers = List(adminUser(actorRef))
      )
      token = JwtCodec.sign(
        secret,
        actorRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assert(json.hcursor.downField("jobs").focus.exists(_.isArray), s"missing jobs: $json")
      assert(json.hcursor.downField("crons").focus.exists(_.isArray), s"missing crons: $json")
      assert(
        json.hcursor.downField("appEvents").focus.exists(_.isArray),
        s"missing appEvents: $json"
      )
  }

  test(
    "GET /__marcel/admin/jobs with the internal-admin subject returns jobs without any User row"
  ) {
    // No User row is seeded: the grant rests on the verified subject alone.
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (app, secret, _) <- standWithAuth(adminJobsEnabled = true)
      token = JwtCodec.sign(
        secret,
        internalRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Ok)
      assert(json.hcursor.downField("jobs").focus.exists(_.isArray), s"missing jobs: $json")
  }

  test(
    "operator data routes bypass app read policy but keep authentication and system boundaries"
  ) {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (app, secret, _) <- standWithAuth(readPolicy = HideMembersReadPolicy)
      createRequest = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(
        CommandRequest(
          args = Json.obj("name" -> "Private".asJson),
          clientReqId = "admin-data-route"
        ).asJson
      )
      createResponse <- app.run(createRequest)
      publicResponse <- app.run(Request[IO](Method.GET, uri"/__marcel/db/member"))
      publicRows <- publicResponse.as[Json]
      anonymousAdmin <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/db/member"))
      token = JwtCodec.sign(
        secret,
        internalRef,
        Instant.now(),
        1.hour
      )
      auth = Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      adminResponse <- app.run(
        Request[IO](Method.GET, uri"/__marcel/admin/db/member").withHeaders(auth)
      )
      adminRows <- adminResponse.as[Json]
      eventsResponse <- app.run(
        Request[IO](Method.GET, uri"/__marcel/admin/events?limit=10").withHeaders(auth)
      )
      events <- eventsResponse.as[Json]
      statsResponse <- app.run(
        Request[IO](Method.GET, uri"/__marcel/admin/stats").withHeaders(auth)
      )
      stats <- statsResponse.as[Json]
      systemResponse <- app.run(
        Request[IO](Method.GET, uri"/__marcel/admin/db/user").withHeaders(auth)
      )
    yield
      assertEquals(createResponse.status, Status.Ok)
      assertEquals(publicRows, Json.obj())
      assertEquals(anonymousAdmin.status, Status.Unauthorized)
      assertEquals(adminResponse.status, Status.Ok)
      assertEquals(adminRows.hcursor.get[Int]("total"), Right(1))
      assertEquals(
        adminRows.hcursor.downField("rows").downN(0).downField("row").get[String]("name"),
        Right("Private")
      )
      assertEquals(eventsResponse.status, Status.Ok)
      assert(events.hcursor.downField("events").focus.exists(_.asArray.exists(_.nonEmpty)))
      assertEquals(statsResponse.status, Status.Ok)
      assertEquals(stats.hcursor.get[Long]("eventCount"), Right(2L))
      assert(stats.hcursor.get[Long]("dbBytes").exists(_ > 0L))
      assertEquals(systemResponse.status, Status.NotFound)
  }

  test("GET /__marcel/admin/db windows rows by last change, follows its cursor and reads as of") {
    val internalRef = RefTo[User](AuthMiddleware.InternalAdminSubject)
    val clock = new MovableClock(Instant.parse("2026-01-01T00:00:00Z"))
    def created(name: String): EventDraft =
      EventDraft.EntityCreated(EntityName("member"), Map("name" -> name.asJson))
    def namesIn(window: Json): List[String] =
      window.hcursor
        .downField("rows")
        .as[List[Json]]
        .toOption
        .toList
        .flatten
        .flatMap(_.hcursor.downField("row").get[String]("name").toOption)
    for
      (opts, _) <- opts0
      reads <- withAuthApp(
        opts.copy(commandPorts = CommandPortRegistry(ClockPorts(clock))),
        schema
      ) { (app, secret, runtime) =>
        val token = JwtCodec.sign(secret, internalRef, Instant.now(), 1.hour)
        val auth = Header.Raw(CIString("Authorization"), s"Bearer $token")
        def read(query: String): IO[(Status, Json)] =
          app
            .run(
              Request[IO](Method.GET, Uri.unsafeFromString(s"/__marcel/admin/db/member$query"))
                .withHeaders(auth)
            )
            .flatMap(response => response.as[Json].map(response.status -> _))
        def append(draft: EventDraft): IO[Event] =
          runtime.append(draft) <* IO(clock.advanceBy(1.second))
        for
          ana <- append(created("Ana"))
          bia <- append(created("Bia"))
          _ <- append(created("Caio"))
          _ <- append(
            EventDraft.FieldUpdated(
              EntityName("member"),
              ana.refOf,
              Map("name" -> "Ana M".asJson)
            )
          )
          (_, firstWindow) <- read("?limit=2")
          cursor = firstWindow.hcursor.get[String]("nextCursor").getOrElse("")
          (_, lastWindow) <- read(s"?limit=2&cursor=${Uri.encode(cursor)}")
          (_, pastWindow) <- read(s"?at=${bia.envelope.id.value}")
          (invalidStatus, invalidBody) <- read("?cursor=not-a-cursor")
        yield (firstWindow, lastWindow, pastWindow, invalidStatus, invalidBody)
      }
      (firstWindow, lastWindow, pastWindow, invalidStatus, invalidBody) = reads
    yield
      assertEquals(namesIn(firstWindow), List("Ana M", "Caio"))
      assertEquals(firstWindow.hcursor.get[Int]("total"), Right(3))
      assertEquals(namesIn(lastWindow), List("Bia"))
      assertEquals(lastWindow.hcursor.downField("nextCursor").focus, Some(Json.Null))
      assertEquals(namesIn(pastWindow), List("Bia", "Ana"))
      assertEquals(pastWindow.hcursor.get[Int]("total"), Right(2))
      assertEquals(invalidStatus, Status.BadRequest)
      assertEquals(invalidBody, Json.obj("error" -> "INVALID_CURSOR".asJson))
  }

  test("GET /__marcel/admin/stats requires authentication and reports an empty event history") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (opts, _) <- opts0
      _ <- withAuthApp(opts, schema) { (app, secret, _) =>
        val token = JwtCodec.sign(
          secret,
          internalRef,
          Instant.now(),
          1.hour
        )
        val authenticatedRequest = Request[IO](Method.GET, uri"/__marcel/admin/stats").withHeaders(
          Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
        )
        for
          anonymousResponse <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/stats"))
          authenticatedResponse <- app.run(authenticatedRequest)
          authenticatedStats <- authenticatedResponse.as[Json]
        yield
          assertEquals(anonymousResponse.status, Status.Unauthorized)
          assertEquals(authenticatedResponse.status, Status.Ok)
          assertEquals(authenticatedStats.hcursor.get[Long]("eventCount"), Right(0L))
      }
    yield ()
  }

  test("GET /__marcel/admin/stats counts history, boot migration events, and live appends") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (opts, _) <- opts0
      _ <- withAuthApp(opts, schema) { (_, _, runtime) =>
        runtime
          .append(
            EventDraft.EntityCreated(
              EntityName("member"),
              Map("name" -> Json.fromString("before reboot"))
            )
          )
          .void
      }
      _ <- withAuthApp(opts.copy(migrations = List(SeedStatsMember)), schema) {
        (app, secret, runtime) =>
          val token = JwtCodec.sign(
            secret,
            internalRef,
            Instant.now(),
            1.hour
          )
          val request = Request[IO](Method.GET, uri"/__marcel/admin/stats").withHeaders(
            Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
          )
          for
            bootResponse <- app.run(request)
            bootStats <- bootResponse.as[Json]
            _ <- runtime
              .append(
                EventDraft.EntityCreated(
                  EntityName("member"),
                  Map("name" -> Json.fromString("after reboot"))
                )
              )
              .void
            liveResponse <- app.run(request)
            liveStats <- liveResponse.as[Json]
          yield
            assertEquals(bootResponse.status, Status.Ok)
            assertEquals(bootStats.hcursor.get[Long]("eventCount"), Right(3L))
            assertEquals(liveResponse.status, Status.Ok)
            assertEquals(liveStats.hcursor.get[Long]("eventCount"), Right(4L))
            assert(liveStats.hcursor.get[Long]("dbBytes").exists(_ > 0L))
      }
    yield ()
  }

  test("GET /__marcel/admin/effect-traces serves the newest trace lines to marcel:admin only") {
    val memberRef = RefTo[User]("019e2188-aaaa-7000-8000-plain00077")
    val traceFileText = """{"n":1}""" + "\nnot-json\n" + """{"n":3}""" + "\n"
    for
      opts <- traceOpts
      _ <- seedMember(opts.dbPath, userWithScopes(memberRef))
      _ <- IO.blocking(
        JFiles.writeString(opts.dbPath.resolveSibling("effect-traces.jsonl"), traceFileText)
      )
      responses <- withAuthApp(opts, schema) { (app, secret, _) =>
        val readTraces = adminTraceRead(app, secret)
        List(
          readTraces("", None),
          readTraces("", Some(memberRef)),
          readTraces("?limit=2", Some(RefTo[User](AuthMiddleware.InternalAdminSubject))),
          readTraces("?limit=0", Some(RefTo[User](AuthMiddleware.InternalAdminSubject)))
        ).sequence
      }
    yield
      val traceLine =
        (offset: Long, text: String) => Json.obj("offset" -> offset.asJson, "text" -> text.asJson)
      assertEquals(
        responses,
        List(
          Status.Unauthorized -> Json.obj("error" -> "REQUIRES_LOGIN".asJson),
          Status.Forbidden -> Json.obj(
            "error" -> "MISSING_SCOPE".asJson,
            "scope" -> "marcel:admin".asJson
          ),
          Status.Ok -> Json.arr(traceLine(17L, """{"n":3}"""), traceLine(8L, "not-json")),
          Status.Ok -> Json.arr(
            traceLine(17L, """{"n":3}"""),
            traceLine(8L, "not-json"),
            traceLine(0L, """{"n":1}""")
          )
        )
      )
  }

  test("GET /__marcel/admin/effect-traces answers an app that traced nothing with no lines") {
    for
      opts <- traceOpts
      response <- withAuthApp(opts, schema) { (app, secret, _) =>
        adminTraceRead(app, secret)("", Some(RefTo[User](AuthMiddleware.InternalAdminSubject)))
      }
    yield assertEquals(response, Status.Ok -> Json.arr())
  }

  private val traceOpts: IO[RuntimeOptions[Unit, ClockPorts, Unit]] =
    for
      (opts, _) <- opts0
      dbPath <- IO.blocking(JFiles.createTempDirectory("server-spec-traces-").resolve("app.db"))
    yield opts.copy(dbPath = dbPath)

  private def adminTraceRead(app: HttpApp[IO], secret: Array[Byte])(
      query: String,
      actor: Option[RefTo[User]]
  ): IO[(Status, Json)] =
    val authorization = actor.map(actorRef =>
      Header.Raw(
        CIString("Authorization"),
        s"Bearer ${JwtCodec.sign(secret, actorRef, Instant.now(), 1.hour)}"
      )
    )
    app
      .run(
        Request[IO](Method.GET, Uri.unsafeFromString(s"/__marcel/admin/effect-traces$query"))
          .withHeaders(Headers(authorization.toList))
      )
      .flatMap(response => response.as[Json].map(response.status -> _))

  test(
    "POST /__marcel/admin/jobs/drain-for-stop is internal-admin gated and returns a held ready permit"
  ) {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (app, secret, _) <- standWithAuth()
      token = JwtCodec.sign(
        secret,
        internalRef,
        Instant.now(),
        1.hour
      )
      body = Json.obj(
        "waitMs" -> Json.fromLong(50L),
        "holdMs" -> Json.fromLong(1000L),
        "imminentHorizonMs" -> Json.fromLong(0L)
      )
      req = Request[IO](Method.POST, uri"/__marcel/admin/jobs/drain-for-stop")
        .withHeaders(
          Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
        )
        .withEntity(body)
      resp <- app.run(req)
      json <- resp.as[Json]
      stoppedReq = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(
        CommandRequest(
          args = Json.obj("name" -> Json.fromString("Held")),
          clientReqId = "rid-stop-hold"
        ).asJson
      )
      stoppedResp <- app.run(stoppedReq)
      stoppedJson <- stoppedResp.as[Json]
      resetReq = Request[IO](Method.POST, uri"/__marcel/admin/jobs/wake-reset").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resetResp <- app.run(resetReq)
      resumedResp <- app.run(
        stoppedReq.withEntity(
          CommandRequest(
            args = Json.obj("name" -> Json.fromString("Resumed")),
            clientReqId = "rid-stop-resumed"
          ).asJson
        )
      )
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(json.asObject.map(_.keys.toSet), Some(Set("status", "nextWakeAt", "holdUntil")))
      assertEquals(json.hcursor.get[String]("status").toOption, Some("ready"))
      assertEquals(json.hcursor.get[Option[Long]]("nextWakeAt").toOption, Some(None))
      assert(json.hcursor.get[Long]("holdUntil").toOption.exists(_ > 0L))
      assertEquals(stoppedResp.status, Status.ServiceUnavailable)
      assertEquals(stoppedJson.hcursor.get[String]("error"), Right("STOPPING"))
      assertEquals(resetResp.status, Status.NoContent)
      assertEquals(resumedResp.status, Status.Ok)
  }

  test("POST /__marcel/admin/jobs/drain-for-stop rejects malformed bounds") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (app, secret, _) <- standWithAuth()
      token = JwtCodec.sign(
        secret,
        internalRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.POST, uri"/__marcel/admin/jobs/drain-for-stop")
        .withHeaders(
          Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
        )
        .withEntity(
          Json.obj(
            "waitMs" -> Json.fromLong(-1L),
            "holdMs" -> Json.fromLong(0L),
            "imminentHorizonMs" -> Json.fromLong(0L)
          )
        )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.BadRequest)
      assertEquals(
        json,
        Json.obj(
          "error" -> Json.fromString("INVALID_DRAIN_REQUEST"),
          "message" -> Json.fromString("invalid waitMs")
        )
      )
  }

  test("GET /__marcel/admin/jobs with the internal-admin subject but a forged secret is rejected") {
    // Signature must verify against the app secret. A token signed with a different key never sets
    // the actor attribute, so the request is treated as anonymous → 401.
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    val wrongSecret = "not-the-app-secret-xxxxxxxxxxxxxx".getBytes("UTF-8")
    for
      (app, _, _) <- standWithAuth(adminJobsEnabled = true)
      token = JwtCodec.sign(
        wrongSecret,
        internalRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("REQUIRES_LOGIN"))
  }

  test(
    "POST /__marcel/admin/presence/wake-reset with the internal-admin subject returns 204 and keeps the secret map"
  ) {
    // Keeps secretToSubject, so a reconnecting client is not rejected.
    marcel.effects.PresenceRegistry.clear()
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (app, secret, _) <- standWithAuth()
      _ = marcel.effects.PresenceRegistry.register("secretA", "ana", Instant.EPOCH)
      _ = marcel.effects.PresenceRegistry.bind("ana")
      _ = assert(marcel.effects.PresenceRegistry.isOnline("ana"), "bound: online before the reset")
      token = JwtCodec.sign(
        secret,
        internalRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.POST, uri"/__marcel/admin/presence/wake-reset").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
    yield
      assertEquals(resp.status, Status.NoContent)
      assert(!marcel.effects.PresenceRegistry.isOnline("ana"), "counts cleared after wake-reset")
      // Secret preserved: the old secret still resolves — a re-announce re-binds, no presence-rejected.
      assertEquals(marcel.effects.PresenceRegistry.claim("secretA", Instant.EPOCH), Some("ana"))
  }

  test("POST /__marcel/client-error records a bounded incident and returns 204") {
    for
      (runtime, app, _, _) <- stand()
      body = Json.obj(
        "message" -> Json.fromString("view threw: kaboom"),
        "stack" -> Json.fromString("s" * 100_000),
        "url" -> Json.fromString("http://localhost/apps/x/#/home")
      )
      resp <- app.run(Request[IO](Method.POST, uri"/__marcel/client-error").withEntity(body))
      (cursor, incidents) = runtime.incidents.since(0L)
    yield
      assertEquals(resp.status, Status.NoContent)
      assertEquals(cursor, 1L)
      assertEquals(
        incidents.map(i => (i.kind, i.name)),
        List(("client", "http://localhost/apps/x/#/home"))
      )
      assertEquals(incidents.head.message, "view threw: kaboom")
      assert(incidents.head.detail.exists(_.length <= 4000), "detail must be truncated on record")
  }

  test(
    "POST /__marcel/client-error with a malformed/empty body is a 204 no-op (never a retry loop)"
  ) {
    for
      (runtime, app, _, _) <- stand()
      respBad <- app.run(
        Request[IO](Method.POST, uri"/__marcel/client-error").withEntity("not json")
      )
      respEmpty <- app.run(
        Request[IO](Method.POST, uri"/__marcel/client-error").withEntity(Json.obj())
      )
    yield
      assertEquals(respBad.status, Status.NoContent)
      assertEquals(respEmpty.status, Status.NoContent)
      assertEquals(runtime.incidents.since(0L)._2, Nil)
  }

  test("GET /__marcel/admin/incidents without auth returns 401 REQUIRES_LOGIN") {
    for
      (app, _, _) <- standWithAuth()
      resp <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/incidents"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("REQUIRES_LOGIN"))
  }

  test(
    "GET /__marcel/admin/incidents with the internal-admin subject reads the feed, since-cursor filters"
  ) {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    def report(msg: String) =
      Request[IO](Method.POST, uri"/__marcel/client-error")
        .withEntity(Json.obj("message" -> Json.fromString(msg), "url" -> Json.fromString("page")))
    for
      (app, secret, _) <- standWithAuth()
      _ <- app.run(report("first"))
      _ <- app.run(report("second"))
      token = JwtCodec.sign(
        secret,
        internalRef,
        Instant.now(),
        1.hour
      )
      authed = Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      respAll <- app.run(
        Request[IO](Method.GET, uri"/__marcel/admin/incidents").withHeaders(authed)
      )
      jsonAll <- respAll.as[Json]
      cursor = jsonAll.hcursor.downField("cursor").as[Long].toOption.getOrElse(-1L)
      respSince <- app.run(
        Request[IO](Method.GET, Uri.unsafeFromString(s"/__marcel/admin/incidents?since=$cursor"))
          .withHeaders(authed)
      )
      jsonSince <- respSince.as[Json]
    yield
      assertEquals(respAll.status, Status.Ok)
      assert(
        jsonAll.hcursor.downField("bootId").as[String].toOption.exists(_.nonEmpty),
        s"missing bootId: $jsonAll"
      )
      assertEquals(cursor, 2L)
      val messages = jsonAll.hcursor
        .downField("incidents")
        .as[List[Json]]
        .toOption
        .getOrElse(Nil)
        .flatMap(_.hcursor.downField("message").as[String].toOption)
      assertEquals(messages, List("first", "second"))
      assertEquals(respSince.status, Status.Ok)
      assertEquals(
        jsonSince.hcursor.downField("incidents").as[List[Json]].toOption.map(_.size),
        Some(0)
      )
  }

  test("GET /__marcel/admin/next-wake gives the supervisor the earliest pending job deadline") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    for
      (opts, _) <- opts0
      _ <- withAuthApp(opts, schema) { (app, secret, runtime) =>
        val token = JwtCodec.sign(
          secret,
          internalRef,
          Instant.now(),
          1.hour
        )
        val nextWakeRequest = Request[IO](Method.GET, uri"/__marcel/admin/next-wake").withHeaders(
          Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
        )
        for
          idle <- app.run(nextWakeRequest).flatMap(_.as[Json])
          runAt <- IO.realTime.map(_.toMillis + 1.day.toMillis)
          _ <- runtime.append(
            EventDraft.JobRequested("QueuedJob", Json.obj(), Nil, Instant.ofEpochMilli(runAt))
          )
          pending <- app.run(nextWakeRequest).flatMap(_.as[Json])
          anonymous <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/next-wake"))
          anonymousBody <- anonymous.as[Json]
        yield
          assertEquals(idle, Json.obj("nextWakeAt" -> Json.Null, "activeAttempts" -> 0.asJson))
          assertEquals(
            pending,
            Json.obj("nextWakeAt" -> runAt.asJson, "activeAttempts" -> 0.asJson)
          )
          assertEquals(anonymous.status, Status.Unauthorized)
          assertEquals(anonymousBody, Json.obj("error" -> "REQUIRES_LOGIN".asJson))
      }
    yield ()
  }

  test("GET /__marcel/next-job tells anyone how long until the next job, and nothing else") {
    val nextJobRequest = Request[IO](Method.GET, uri"/__marcel/next-job")
    for
      (opts, _) <- opts0
      _ <- withAuthApp(opts, schema) { (app, _, runtime) =>
        for
          idle <- app.run(nextJobRequest).flatMap(_.as[Json])
          runAt <- IO.realTime.map(_.toMillis + 1.day.toMillis)
          _ <- runtime.append(
            EventDraft.JobRequested("QueuedJob", Json.obj(), Nil, Instant.ofEpochMilli(runAt))
          )
          pending <- app.run(nextJobRequest).flatMap(_.as[Json])
        yield
          assertEquals(idle, Json.obj("secondsUntilNextJob" -> Json.Null))
          assertEquals(pending.hcursor.keys.map(_.toList), Some(List("secondsUntilNextJob")))
          val seconds = pending.hcursor.get[Long]("secondsUntilNextJob").toOption.get
          assert(seconds > 1.day.toSeconds - 60 && seconds <= 1.day.toSeconds, seconds)
      }
    yield ()
  }

  test("GET /__marcel/next-job holds its answer while a job runs") {
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val blockingHandler = new SingleStepJobHandler[Any, Unit, Json]("BlockingJob"):
      def handle(job: Json, ctx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: marcel.effects.IdempotentWriteEffect
      ): Either[JobError, List[EventDraft]] =
        started.countDown()
        if release.await(10L, TimeUnit.SECONDS) then Right(Nil)
        else Left(JobError.Permanent("test release timed out"))
    for
      (opts, _) <- opts0
      _ <- withAuthApp(
        opts.copy(jobHandlers = opts.jobHandlers :+ blockingHandler, startJobWorker = true),
        schema
      ) { (app, _, runtime) =>
        (for
          now <- IO.realTimeInstant
          _ <- runtime.append(EventDraft.JobRequested("BlockingJob", Json.obj(), Nil, now))
          didStart <- IO.blocking(started.await(5L, TimeUnit.SECONDS))
          answer <- app
            .run(Request[IO](Method.GET, uri"/__marcel/next-job"))
            .flatMap(_.as[Json])
            .start
          whileRunning <- answer.join.timeout(2.seconds).attempt
          _ <- IO(release.countDown())
          afterwards <- answer.joinWithNever.timeout(5.seconds)
        yield
          assert(didStart, "the job did not start")
          assert(whileRunning.isLeft, s"answered while the job ran: $whileRunning")
          assertEquals(afterwards, Json.obj("secondsUntilNextJob" -> Json.Null))
        ).guarantee(IO(release.countDown()))
      }
    yield ()
  }

  List(
    (Method.GET, uri"/__marcel/admin/access", "SUPERVISOR_ONLY"),
    (Method.GET, uri"/__marcel/admin/next-wake", "MISSING_SCOPE"),
    (Method.GET, uri"/__marcel/admin/promotion", "MISSING_SCOPE"),
    (Method.POST, uri"/__marcel/admin/promote", "MISSING_SCOPE"),
    (Method.POST, uri"/__marcel/admin/jobs/wake-reset", "MISSING_SCOPE")
  ).foreach { (method, uri, refusal) =>
    test(s"$method $uri refuses a request without a login and a plain logged-in user") {
      val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-plain00099")
      for
        (app, secret, _) <- standWithAuth(seedUsers = List(userWithScopes(actorRef)))
        cookie = JwtCodec.sign(secret, actorRef, Instant.now(), 1.hour)
        request = Request[IO](method, uri)
        anonymous <- app.run(request)
        anonymousError <- anonymous.as[Json].map(_.hcursor.get[String]("error"))
        signedIn <- app.run(request.addCookie(AuthMiddleware.SessionCookieName, cookie))
        signedInError <- signedIn.as[Json].map(_.hcursor.get[String]("error"))
      yield
        assertEquals(
          (anonymous.status, anonymousError),
          (Status.Unauthorized, Right("REQUIRES_LOGIN"))
        )
        assertEquals((signedIn.status, signedInError), (Status.Forbidden, Right(refusal)))
    }
  }

  test("POST /__marcel/admin/presence/wake-reset without auth returns 401 REQUIRES_LOGIN") {
    for
      (app, _, _) <- standWithAuth()
      resp <- app.run(Request[IO](Method.POST, uri"/__marcel/admin/presence/wake-reset"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("REQUIRES_LOGIN"))
  }

  test(
    "POST /__marcel/admin/presence/wake-reset with a plain logged-in user returns 403 MISSING_SCOPE"
  ) {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-plain00099")
    for
      (app, secret, _) <- standWithAuth(seedUsers = List(userWithScopes(actorRef)))
      token = JwtCodec.sign(
        secret,
        actorRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.POST, uri"/__marcel/admin/presence/wake-reset").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("MISSING_SCOPE"))
      assertEquals(json.hcursor.downField("scope").as[String].toOption, Some("marcel:admin"))
  }

  test("GET /__marcel/admin/jobs with a plain logged-in user returns 403 MISSING_SCOPE") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-plain00001")
    for
      (app, secret, _) <- standWithAuth(
        adminJobsEnabled = true,
        seedUsers = List(userWithScopes(actorRef)) // registered, but no marcel:admin scope
      )
      token = JwtCodec.sign(
        secret,
        actorRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("MISSING_SCOPE"))
      assertEquals(json.hcursor.downField("scope").as[String].toOption, Some("marcel:admin"))
  }

  test(
    "POST /__marcel/admin/jobs/:id/retry with a plain logged-in user returns 403 MISSING_SCOPE"
  ) {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-plain00002")
    for
      (app, secret, _) <- standWithAuth(
        adminJobsEnabled = true,
        seedUsers = List(userWithScopes(actorRef))
      )
      token = JwtCodec.sign(
        secret,
        actorRef,
        Instant.now(),
        1.hour
      )
      req = Request[IO](Method.POST, uri"/__marcel/admin/jobs/job-1/retry").withHeaders(
        Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
      )
      resp <- app.run(req)
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Forbidden)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("MISSING_SCOPE"))
  }

  test("POST /__marcel/admin/jobs/:id/retry without auth returns 401 REQUIRES_LOGIN") {
    for
      (app, _, _) <- standWithAuth(adminJobsEnabled = true)
      resp <- app.run(Request[IO](Method.POST, uri"/__marcel/admin/jobs/job-1/retry"))
      json <- resp.as[Json]
    yield
      assertEquals(resp.status, Status.Unauthorized)
      assertEquals(json.hcursor.downField("error").as[String].toOption, Some("REQUIRES_LOGIN"))
  }

  test("POST /__marcel/admin/jobs/:id/cancel with valid Bearer JWT appends durable cancellation") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00002")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(opts.copy(adminJobsEnabled = true), schema) { (app, secret, runtime) =>
        for
          now <- IO.realTime.map(_.toMillis)
          event <- runtime.append(
            EventDraft.JobRequested(
              "QueuedJob",
              Json.obj(),
              Nil,
              Instant.ofEpochMilli(now + 60000L)
            )
          )
          jobId = event.asInstanceOf[Event.JobRequested].trackedJobId.value
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          req = Request[IO](
            Method.POST,
            Uri.unsafeFromString(s"/__marcel/admin/jobs/$jobId/cancel")
          ).withHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
          resp <- app.run(req)
          json <- resp.as[Json]
          state <- runtime.state
        yield
          assertEquals(resp.status, Status.Ok)
          assertEquals(json.hcursor.downField("jobId").as[String].toOption, Some(jobId))
          val job = state.trackedJobs.all.find(_.id.value == jobId).get
          assert(job.status.isInstanceOf[JobStatus.Cancelled], s"expected cancelled, got $job")
      }
      replayed <- Runtime.create(opts.copy(adminJobsEnabled = true)).use(_.state.map(rowsInMemory))
    yield assert(
      replayed.trackedJobs.all.exists(_.status.isInstanceOf[JobStatus.Cancelled]),
      s"cancel event should replay from $logPath"
    )
  }

  test(
    "POST /__marcel/admin/jobs/:id/cancel via internal-admin records the stable 'admin:studio' reason"
  ) {
    // The reserved subject must NOT leak into the append-only log: requireAdminScope returns the
    // stable InternalAdminActor, so JobCancelled.reason is `admin:studio`, not the raw sentinel.
    for
      (opts, _) <- opts0
      _ <- withAuthApp(opts.copy(adminJobsEnabled = true), schema) { (app, secret, runtime) =>
        for
          now <- IO.realTime.map(_.toMillis)
          event <- runtime.append(
            EventDraft.JobRequested(
              "QueuedJob",
              Json.obj(),
              Nil,
              Instant.ofEpochMilli(now + 60000L)
            )
          )
          jobId = event.asInstanceOf[Event.JobRequested].trackedJobId.value
          token = JwtCodec.sign(
            secret,
            RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject),
            Instant.now(),
            1.hour
          )
          req = Request[IO](
            Method.POST,
            Uri.unsafeFromString(s"/__marcel/admin/jobs/$jobId/cancel")
          ).withHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
          resp <- app.run(req)
          state <- runtime.state
        yield
          assertEquals(resp.status, Status.Ok)
          val job = state.trackedJobs.all.find(_.id.value == jobId).get
          job.status match
            case JobStatus.Cancelled(reason, _) => assertEquals(reason, "admin:studio")
            case other => fail(s"expected cancelled, got $other")
      }
    yield ()
  }

  test("POST /__marcel/admin/jobs/:id/cancel rejects a queued tracked-effect carrier") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00022")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          requested <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(EffectRequested.toDraft(AdminEffectRequested("queued-charge"))),
            principal = JobPrincipal.anonymous
          )
          effectId = requested.collectFirst { case event: Event.EffectRequested =>
            event.trackedEffectId
          }.get
          carrierId = requested.collectFirst { case event: Event.JobRequested =>
            event.trackedJobId
          }.get
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          response <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/jobs/${carrierId.value}/cancel")
            ).withHeaders(
              Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
            )
          )
          json <- response.as[Json]
          state <- runtime.state
          events <- EventStore.readAll(logPath)
          effect = state.trackedEffects[AdminEffectRequested].all.find(_.id == effectId).get
          carrier = state.trackedJobs.all.find(_.id == carrierId).get
        yield
          assertEquals(response.status, Status.Conflict)
          assertEquals(
            json.hcursor.downField("error").as[String].toOption,
            Some("EFFECT_EXECUTION_USE_EFFECT_RECONCILIATION")
          )
          assertEquals(effect.status, EffectStatus.Queued)
          assertEquals(carrier.status, JobStatus.Queued)
          assertEquals(events.count(_.isInstanceOf[Event.JobCancelled]), 0)
      }
    yield ()
  }

  test("POST /__marcel/admin/jobs/:id/cancel cannot overwrite a completed job") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00023")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          now <- IO.realTime.map(_.toMillis)
          requested <- runtime.append(
            EventDraft.JobRequested("QueuedJob", Json.obj(), Nil, Instant.ofEpochMilli(now))
          )
          jobId = requested.asInstanceOf[Event.JobRequested].trackedJobId
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                jobId,
                1,
                Some("worker-a"),
                Instant.ofEpochMilli(now),
                Some(Instant.ofEpochMilli(now + 1000L))
              ),
              EventDraft.JobSucceeded(jobId, 1, Instant.ofEpochMilli(now + 1L))
            ),
            principal = JobPrincipal.unprivilegedSystem
          )
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          response <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/jobs/${jobId.value}/cancel")
            ).withHeaders(
              Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
            )
          )
          json <- response.as[Json]
          state <- runtime.state
          events <- EventStore.readAll(logPath)
          job = state.trackedJobs.all.find(_.id == jobId).get
        yield
          assertEquals(response.status, Status.Conflict)
          assertEquals(
            json.hcursor.downField("error").as[String].toOption,
            Some("JOB_ALREADY_TERMINAL")
          )
          assert(job.status.isInstanceOf[JobStatus.Succeeded], job.status.toString)
          assertEquals(events.count(_.isInstanceOf[Event.JobCancelled]), 0)
      }
    yield ()
  }

  test("admin cancellation loses atomically when success commits after its initial read") {
    for
      (opts, logPath) <- opts0
      _ <- Runtime.create(opts.copy(startJobWorker = false)).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          requested <- runtime.append(
            EventDraft.JobRequested("QueuedJob", Json.obj(), Nil, Instant.ofEpochMilli(now))
          )
          jobId = requested.asInstanceOf[Event.JobRequested].trackedJobId
          result <- MarcelServer.cancelAdminJob(
            runtime,
            jobId.value,
            RefTo[User]("studio"),
            Instant.ofEpochMilli(now + 2L),
            beforeWriterFence = runtime
              .appendInternalWithDrafts(
                builders = Nil,
                drafts = List(
                  EventDraft.JobAttempted(
                    jobId,
                    1,
                    Some("worker-a"),
                    Instant.ofEpochMilli(now),
                    Some(Instant.ofEpochMilli(now + 1000L))
                  ),
                  EventDraft.JobSucceeded(jobId, 1, Instant.ofEpochMilli(now + 1L))
                ),
                principal = JobPrincipal.unprivilegedSystem
              )
              .void
          )
          state <- runtime.state
          events <- EventStore.readAll(logPath)
          job = state.trackedJobs.all.find(_.id == jobId).get
        yield
          assertEquals(result, MarcelServer.AdminJobCancellation.AlreadyTerminal)
          assert(job.status.isInstanceOf[JobStatus.Succeeded], job.status.toString)
          assertEquals(events.count(_.isInstanceOf[Event.JobSucceeded]), 1)
          assertEquals(events.count(_.isInstanceOf[Event.JobCancelled]), 0)
      }
    yield ()
  }

  test("POST /__marcel/admin/jobs/:id/cancel cannot race an in-flight synchronous handler") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00025")
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val blockingHandler = new SingleStepJobHandler[Any, Unit, Json]("BlockingAdminJob"):
      def handle(job: Json, ctx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: marcel.effects.IdempotentWriteEffect
      ): Either[JobError, List[EventDraft]] =
        started.countDown()
        if release.await(5L, TimeUnit.SECONDS) then Right(Nil)
        else Left(JobError.Permanent("test release timed out"))

    def awaitSucceeded(
        runtime: Runtime[IO, ?, ?, ?],
        jobId: RefTo[TrackedJob],
        remaining: Int = 1000
    ): IO[TrackedJob] =
      runtime.state.flatMap { state =>
        state.trackedJobs.all.find(_.id == jobId) match
          case Some(job) if job.status.isInstanceOf[JobStatus.Succeeded] => IO.pure(job)
          case other if remaining <= 0 =>
            IO.raiseError(new RuntimeException(s"job did not succeed: $other"))
          case _ => IO.sleep(5.millis) *> awaitSucceeded(runtime, jobId, remaining - 1)
      }

    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(
        opts.copy(
          adminJobsEnabled = true,
          startJobWorker = true,
          jobHandlers = opts.jobHandlers :+ blockingHandler
        ),
        schema
      ) { (app, secret, runtime) =>
        (for
          now <- IO.realTime.map(_.toMillis)
          requested <- runtime.append(
            EventDraft.JobRequested("BlockingAdminJob", Json.obj(), Nil, Instant.ofEpochMilli(now))
          )
          jobId = requested.asInstanceOf[Event.JobRequested].trackedJobId
          didStart <- IO.blocking(started.await(5L, TimeUnit.SECONDS))
          _ <- IO.raiseUnless(didStart)(new RuntimeException("handler did not start"))
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          response <- app
            .run(
              Request[IO](
                Method.POST,
                Uri.unsafeFromString(s"/__marcel/admin/jobs/${jobId.value}/cancel")
              ).withHeaders(
                Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
              )
            )
            .guarantee(IO(release.countDown()))
          json <- response.as[Json]
          completed <- awaitSucceeded(runtime, jobId)
          events <- EventStore.readAll(logPath)
        yield
          assertEquals(response.status, Status.Conflict)
          assertEquals(
            json.hcursor.downField("error").as[String].toOption,
            Some("JOB_ATTEMPT_IN_PROGRESS")
          )
          assert(completed.status.isInstanceOf[JobStatus.Succeeded], completed.status.toString)
          assertEquals(completed.attempts.size, 1)
          assert(
            completed.attempts.head.outcome.exists(
              _.isInstanceOf[JobAttemptOutcome.Succeeded]
            ),
            completed.attempts.head.toString
          )
          assertEquals(events.count(_.isInstanceOf[Event.JobCancelled]), 0)
          assertEquals(events.count(_.isInstanceOf[Event.JobSucceeded]), 1)
        ).guarantee(IO(release.countDown()))
      }
    yield ()
  }

  test(
    "POST /__marcel/admin/jobs/:id/retry rejects a failed tracked-effect carrier and stays boot-safe"
  ) {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00024")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          now <- IO.realTime.map(_.toMillis)
          requested <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(EffectRequested.toDraft(AdminEffectRequested("failed-charge"))),
            principal = JobPrincipal.anonymous
          )
          effectId = requested.collectFirst { case event: Event.EffectRequested =>
            event.trackedEffectId
          }.get
          carrierId = requested.collectFirst { case event: Event.JobRequested =>
            event.trackedJobId
          }.get
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                carrierId,
                1,
                Some("test-worker"),
                Instant.ofEpochMilli(now),
                Some(Instant.ofEpochMilli(now + 1000L))
              ),
              EventDraft.EffectAttempted(effectId, 1, carrierId, 1, Instant.ofEpochMilli(now)),
              EventDraft.EffectAttemptFailed(
                effectId,
                1,
                "provider rejected",
                Instant.ofEpochMilli(now + 1L),
                None,
                outcomeUnknown = false,
                carrierClose = Some(CarrierClose.ProducedBy(CarrierAttempt(carrierId, 1)))
              )
            ),
            principal = JobPrincipal.anonymous
          )
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          response <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/jobs/${carrierId.value}/retry")
            ).withHeaders(
              Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
            )
          )
          json <- response.as[Json]
          state <- runtime.state
          events <- EventStore.readAll(logPath)
          effect = state.trackedEffects[AdminEffectRequested].all.find(_.id == effectId).get
        yield
          assertEquals(response.status, Status.Conflict)
          assertEquals(
            json.hcursor.downField("error").as[String].toOption,
            Some("EFFECT_EXECUTION_USE_EFFECT_RECONCILIATION")
          )
          assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
          assertEquals(events.count(_.isInstanceOf[Event.JobRequested]), 1)
      }
      reboot <- Runtime
        .create(opts.copy(adminJobsEnabled = true, startJobWorker = false))
        .use(_.state.map(rowsInMemory))
        .attempt
    yield assert(reboot.isRight, reboot.left.toOption.map(_.getMessage).getOrElse(""))
  }

  test("admin retry cannot clone an effect carrier that terminalizes before its writer fence") {
    for
      (opts, logPath) <- opts0
      _ <- Runtime.create(opts.copy(startJobWorker = false)).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          requested <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(EffectRequested.toDraft(AdminEffectRequested("racing-charge"))),
            principal = JobPrincipal.anonymous
          )
          effectId = requested.collectFirst { case event: Event.EffectRequested =>
            event.trackedEffectId
          }.get
          carrierId = requested.collectFirst { case event: Event.JobRequested =>
            event.trackedJobId
          }.get
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                carrierId,
                1,
                Some("test-worker"),
                Instant.ofEpochMilli(now),
                Some(Instant.ofEpochMilli(now + 1000L))
              ),
              EventDraft.EffectAttempted(effectId, 1, carrierId, 1, Instant.ofEpochMilli(now))
            ),
            principal = JobPrincipal.anonymous
          )
          result <- MarcelServer.retryAdminJob(
            runtime,
            carrierId.value,
            beforeWriterFence = runtime
              .appendInternalWithDrafts(
                builders = Nil,
                drafts = List(
                  EventDraft.EffectAttemptFailed(
                    effectId,
                    1,
                    "provider rejected",
                    Instant.ofEpochMilli(now + 2L),
                    None,
                    outcomeUnknown = false,
                    carrierClose = Some(CarrierClose.ProducedBy(CarrierAttempt(carrierId, 1)))
                  )
                ),
                principal = JobPrincipal.anonymous
              )
              .void
          )
          state <- runtime.state
          events <- EventStore.readAll(logPath)
          effect = state.trackedEffects[AdminEffectRequested].all.find(_.id == effectId).get
        yield
          assertEquals(result, MarcelServer.AdminJobRetry.EffectJobProtected)
          assert(effect.status.isInstanceOf[EffectStatus.Failed], effect.status.toString)
          assertEquals(events.count(_.isInstanceOf[Event.JobRequested]), 1)
      }
      reboot <- Runtime
        .create(opts.copy(startJobWorker = false))
        .use(_.state.map(rowsInMemory))
        .attempt
    yield assert(reboot.isRight, reboot.left.toOption.map(_.getMessage).getOrElse(""))
  }

  test("POST /__marcel/admin/jobs/:id/retry re-enqueues a failed job and replays") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00003")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      retryJobId <- withAuthApp(opts.copy(adminJobsEnabled = true), schema) {
        (app, secret, runtime) =>
          for
            now <- IO.realTime.map(_.toMillis)
            event <- runtime.append(
              EventDraft.JobRequested(
                "FailedJob",
                Json.obj(),
                Nil,
                Instant.ofEpochMilli(now + 60000L)
              )
            )
            originalId = event.asInstanceOf[Event.JobRequested].trackedJobId
            _ <- runtime.appendInternalWithDrafts(
              builders = Nil,
              drafts = List(
                EventDraft.JobAttempted(
                  originalId,
                  1,
                  Some("test-worker"),
                  Instant.ofEpochMilli(now),
                  Some(Instant.ofEpochMilli(now + 1000L))
                ),
                EventDraft.JobFailed(originalId, 1, "boom", Instant.ofEpochMilli(now + 1L), None)
              ),
              principal = JobPrincipal.unprivilegedSystem
            )
            token = JwtCodec.sign(
              secret,
              actorRef,
              Instant.now(),
              1.hour
            )
            req = Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/jobs/${originalId.value}/retry")
            ).withHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
            resp <- app.run(req)
            json <- resp.as[Json]
          yield
            assertEquals(resp.status, Status.Ok)
            val retried = json.hcursor.downField("retriedJobId").as[String].toOption
            assert(retried.exists(_ != originalId.value), s"expected new job id, got $json")
            retried.get
      }
      replayed <- Runtime.create(opts.copy(adminJobsEnabled = true)).use(_.state.map(rowsInMemory))
    yield
      val jobs = replayed.trackedJobs.all
      assertEquals(jobs.size, 2)
      assert(jobs.exists(_.id.value == retryJobId))
  }

  test("POST /__marcel/admin/jobs/:id/retry safely re-enqueues a reserved built-in job") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00033")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(opts.copy(adminJobsEnabled = true), schema) { (app, secret, runtime) =>
        for
          now <- IO.realTime.map(_.toMillis)
          originalEvents <- runtime.appendInternal(
            List(envelope =>
              Event.JobRequested(
                envelope,
                RefTo[TrackedJob](envelope.id.value),
                BuiltInJobTypes.DelayedEmission,
                DelayedEmission(Nil).asJson,
                List(Ref("context-1")),
                Instant.ofEpochMilli(now + 60000L),
                "reserved-retry-group",
                7,
                principal = JobPrincipal.unprivilegedSystem
              )
            ),
            principal = JobPrincipal.unprivilegedSystem
          )
          original = originalEvents.head.asInstanceOf[Event.JobRequested]
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                original.trackedJobId,
                1,
                Some("test-worker"),
                Instant.ofEpochMilli(now),
                Some(Instant.ofEpochMilli(now + 1000L))
              ),
              EventDraft
                .JobFailed(original.trackedJobId, 1, "boom", Instant.ofEpochMilli(now + 1L), None)
            ),
            principal = JobPrincipal.unprivilegedSystem
          )
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          req = Request[IO](
            Method.POST,
            Uri.unsafeFromString(s"/__marcel/admin/jobs/${original.trackedJobId.value}/retry")
          ).withHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
          resp <- app.run(req)
          json <- resp.as[Json]
          state <- runtime.state
        yield
          assertEquals(resp.status, Status.Ok)
          val retriedId = json.hcursor.downField("retriedJobId").as[String].toOption.get
          val retried = state.trackedJobs.all.find(_.id.value == retriedId).get
          assertEquals(retried.jobType, BuiltInJobTypes.DelayedEmission)
          assertEquals(retried.payload, original.payload)
          assertEquals(retried.context, original.context)
          assertEquals(retried.groupKey, original.groupKey)
          assertEquals(retried.priority, original.priority)
          assertEquals(retried.principal, original.principal)
          assertEquals(retried.createdAt, retried.runAt)
      }
    yield ()
  }

  test("POST /__marcel/admin/jobs/:id/retry rejects an app job whose handler was removed") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00034")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      originalId <- Runtime.create(opts).use { runtime =>
        for
          now <- IO.realTime.map(_.toMillis)
          requested <- runtime.append(
            EventDraft
              .JobRequested("FailedJob", Json.obj(), Nil, Instant.ofEpochMilli(now + 60000L))
          )
          jobId = requested.asInstanceOf[Event.JobRequested].trackedJobId
          _ <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.JobAttempted(
                jobId,
                1,
                Some("test-worker"),
                Instant.ofEpochMilli(now),
                Some(Instant.ofEpochMilli(now + 1000L))
              ),
              EventDraft.JobFailed(jobId, 1, "boom", Instant.ofEpochMilli(now + 1L), None)
            ),
            principal = JobPrincipal.unprivilegedSystem
          )
        yield jobId
      }
      withoutFailedJob = opts.copy(
        adminJobsEnabled = true,
        jobHandlers = opts.jobHandlers.filterNot(_.jobType == "FailedJob")
      )
      _ <- withAuthApp(withoutFailedJob, schema) { (app, secret, runtime) =>
        for
          before <- runtime.state
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          req = Request[IO](
            Method.POST,
            Uri.unsafeFromString(s"/__marcel/admin/jobs/${originalId.value}/retry")
          ).withHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
          resp <- app.run(req)
          json <- resp.as[Json]
          after <- runtime.state
        yield
          assertEquals(resp.status, Status.Conflict)
          assertEquals(
            json.hcursor.downField("error").as[String].toOption,
            Some("JOB_HANDLER_UNREGISTERED")
          )
          assertEquals(after.trackedJobs.all, before.trackedJobs.all)
          assertEquals(after.trackedJobs.all.map(_.id), List(originalId))
      }
    yield ()
  }

  test("POST /__marcel/admin/jobs/:id/retry rejects non-terminal jobs cleanly") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00004")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(opts.copy(adminJobsEnabled = true), schema) { (app, secret, runtime) =>
        for
          now <- IO.realTime.map(_.toMillis)
          event <- runtime.append(
            EventDraft.JobRequested("QueuedJob", Json.obj(), Nil, Instant.ofEpochMilli(now))
          )
          jobId = event.asInstanceOf[Event.JobRequested].trackedJobId.value
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          req = Request[IO](
            Method.POST,
            Uri.unsafeFromString(s"/__marcel/admin/jobs/$jobId/retry")
          ).withHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token"))
          resp <- app.run(req)
          json <- resp.as[Json]
        yield
          assertEquals(resp.status, Status.Conflict)
          assertEquals(
            json.hcursor.downField("error").as[String].toOption,
            Some("JOB_NOT_RETRYABLE")
          )
      }
    yield ()
  }

  test(
    "POST /__marcel/admin/effects/:id/reconcile records an authenticated confirmed success once"
  ) {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00006")
    val explanation = "provider dashboard confirms the charge settled"
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      effectId <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          (effectId, _) <- parkAdminEffect(runtime)
          token = JwtCodec.sign(
            secret,
            actorRef,
            Instant.now(),
            1.hour
          )
          auth = Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
          body = Json.obj(
            "resolution" -> Json.fromString("confirmedSucceeded"),
            "explanation" -> Json.fromString(explanation)
          )
          response <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
            ).withHeaders(auth).withEntity(body)
          )
          responseJson <- response.as[Json]
          state <- runtime.state
          effect = state.trackedEffects[AdminEffectRequested].all.find(_.id == effectId).get
          stale <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
            ).withHeaders(auth).withEntity(body)
          )
          staleJson <- stale.as[Json]
        yield
          assertEquals(response.status, Status.Ok)
          assertEquals(responseJson.hcursor.downField("ok").as[Boolean].toOption, Some(true))
          assert(effect.status.isInstanceOf[EffectStatus.Sent], s"expected Sent, got $effect")
          assertEquals(stale.status, Status.Conflict)
          assertEquals(
            staleJson.hcursor.downField("error").as[String].toOption,
            Some("EFFECT_NOT_NEEDS_MANUAL_RECONCILIATION")
          )
          effectId.value
      }
      resolved <- findReconciliationResolvedEvent(logPath)
    yield
      assertEquals(
        resolved.hcursor.downField("trackedEffectId").as[String].toOption,
        Some(effectId)
      )
      assertEquals(
        resolved.hcursor.downField("explanation").as[String].toOption,
        Some(explanation)
      )
      assertEquals(
        resolved.hcursor.downField("resolvedBy").as[String].toOption,
        Some(actorRef.value)
      )
      assertEquals(resolved.hcursor.downField("causation").as[String].toOption, Some(effectId))
  }

  test("internal admin can confirm failure once and a repeated resolution conflicts") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    val explanation = "provider confirms the operation failed"
    for
      (opts, _) <- opts0
      _ <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          (effectId, _) <- parkAdminEffect(runtime)
          token = JwtCodec.sign(
            secret,
            internalRef,
            Instant.now(),
            1.hour
          )
          auth = Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
          body = Json.obj(
            "resolution" -> Json.fromString("confirmedFailed"),
            "explanation" -> Json.fromString(explanation)
          )
          uri = Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
          confirmed <- app.run(Request[IO](Method.POST, uri).withHeaders(auth).withEntity(body))
          confirmedJson <- confirmed.as[Json]
          state <- runtime.state
          effect = state.trackedEffects[AdminEffectRequested].all.find(_.id == effectId).get
          repeated <- app.run(Request[IO](Method.POST, uri).withHeaders(auth).withEntity(body))
          repeatedJson <- repeated.as[Json]
        yield
          assertEquals(confirmed.status, Status.Ok)
          assertEquals(confirmedJson.hcursor.downField("ok").as[Boolean].toOption, Some(true))
          effect.status match
            case EffectStatus.Failed(reason, _, _) => assertEquals(reason, explanation)
            case other => fail(s"expected Failed, got $other")
          assertEquals(repeated.status, Status.Conflict)
          assertEquals(
            repeatedJson.hcursor.downField("error").as[String].toOption,
            Some("EFFECT_NOT_NEEDS_MANUAL_RECONCILIATION")
          )
      }
    yield ()
  }

  test("internal admin can explicitly refire while generic retry stays blocked") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    val explanation = "provider confirms no charge was created; safe to refire"
    for
      (opts, logPath) <- opts0
      ids <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          (effectId, originalJobId) <- parkAdminEffect(runtime)
          parkedState <- runtime.state
          parkedAt = parkedState
            .trackedEffects[AdminEffectRequested]
            .all
            .find(_.id == effectId)
            .map(_.status)
            .collect { case EffectStatus.NeedsManualReconciliation(_, _, at) => at.toEpochMilli }
            .getOrElse(fail("expected a parked effect"))
          token = JwtCodec.sign(
            secret,
            internalRef,
            Instant.now(),
            1.hour
          )
          auth = Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
          blindRetry <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/jobs/${originalJobId.value}/retry")
            ).withHeaders(auth)
          )
          blindRetryJson <- blindRetry.as[Json]
          listed <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(auth))
          listedJson <- listed.as[Json]
          listedEffects = listedJson.hcursor
            .downField("effects")
            .as[List[Json]]
            .toOption
            .getOrElse(Nil)
          listedEffect = listedEffects
            .find(_.hcursor.downField("id").as[String].toOption.contains(effectId.value))
            .getOrElse(fail(s"missing effect ${effectId.value}: $listedJson"))
          originalJob = listedJson.hcursor
            .downField("jobs")
            .as[List[Json]]
            .toOption
            .getOrElse(Nil)
            .find(_.hcursor.downField("id").as[String].toOption.contains(originalJobId.value))
            .getOrElse(fail(s"missing job ${originalJobId.value}: $listedJson"))
          body = Json.obj(
            "resolution" -> Json.fromString("refire"),
            "explanation" -> Json.fromString(explanation)
          )
          refired <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
            ).withHeaders(auth).withEntity(body)
          )
          refiredJson <- refired.as[Json]
          newJobId = refiredJson.hcursor.downField("executionJobId").as[String].toOption
          state <- runtime.state
          effect = state.trackedEffects[AdminEffectRequested].all.find(_.id == effectId).get
          relisted <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(auth))
          relistedJson <- relisted.as[Json]
          queuedResolutions = relistedJson.hcursor
            .downField("effects")
            .as[List[Json]]
            .toOption
            .getOrElse(Nil)
            .find(_.hcursor.downField("id").as[String].toOption.contains(effectId.value))
            .flatMap(_.hcursor.downField("allowedResolutions").focus)
          stale <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
            ).withHeaders(auth).withEntity(body)
          )
        yield
          assertEquals(blindRetry.status, Status.Conflict)
          assertEquals(
            blindRetryJson.hcursor.downField("error").as[String].toOption,
            Some("EFFECT_EXECUTION_USE_EFFECT_RECONCILIATION")
          )
          assertEquals(listed.status, Status.Ok)
          assertEquals(
            listedEffect.hcursor.downField("allowedResolutions").as[List[String]].toOption,
            Some(List("confirmedSucceeded", "confirmedFailed", "refire"))
          )
          assertEquals(
            originalJob.hcursor.downField("trackedEffect").downField("id").as[String].toOption,
            Some(effectId.value)
          )
          List(listedEffect, originalJob.hcursor.downField("trackedEffect").focus.get).foreach {
            effectJson =>
              assertEquals(
                effectJson.hcursor.downField("status").focus,
                Some(
                  Json.obj(
                    "NeedsManualReconciliation" -> Json.obj(
                      "reason" -> Json.fromString("provider outcome unknown"),
                      "at" -> Json.fromLong(parkedAt)
                    )
                  )
                )
              )
          }
          assertEquals(refired.status, Status.Ok)
          assert(newJobId.exists(_ != originalJobId.value), s"expected a fresh job: $refiredJson")
          assertEquals(effect.status, EffectStatus.Queued)
          assertEquals(queuedResolutions, Some(Json.arr()))
          assertEquals(effect.attempts.size, 1)
          assert(effect.attempts.head.outcome.exists(_.isInstanceOf[AttemptOutcome.OutcomeUnknown]))
          assertEquals(state.trackedJobs.all.size, 2)
          assertEquals(stale.status, Status.Conflict)
          (effectId.value, newJobId.get)
      }
      resolved <- findReconciliationResolvedEvent(logPath)
    yield
      assertEquals(
        resolved.hcursor.downField("trackedEffectId").as[String].toOption,
        Some(ids._1)
      )
      assertEquals(resolved.hcursor.downField("resolvedBy").as[String].toOption, Some("studio"))
      assertEquals(resolved.hcursor.downField("causation").as[String].toOption, Some(ids._1))
  }

  test("effect refire is hidden and rejected when its preserved actor is inactive") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    val causalActor = RefTo[User]("019e2188-aaaa-7000-8000-causal00008")
    val inactiveActor = userWithScopes(causalActor).copy(isActive = false)
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, inactiveActor, MembershipStatus.Removed(RemovedFrom.Active))
      _ <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          (effectId, _) <- parkAdminEffect(
            runtime,
            principal = JobPrincipal.Actor(Some(causalActor))
          )
          token = JwtCodec.sign(
            secret,
            internalRef,
            Instant.now(),
            1.hour
          )
          auth = Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
          listed <- app.run(Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(auth))
          listedJson <- listed.as[Json]
          effectJson = listedJson.hcursor
            .downField("effects")
            .as[List[Json]]
            .toOption
            .getOrElse(Nil)
            .find(_.hcursor.downField("id").as[String].toOption.contains(effectId.value))
            .getOrElse(fail(s"missing effect ${effectId.value}: $listedJson"))
          body = Json.obj(
            "resolution" -> Json.fromString("refire"),
            "explanation" -> Json.fromString("provider confirms no delivery")
          )
          response <- app.run(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
            ).withHeaders(auth).withEntity(body)
          )
          responseJson <- response.as[Json]
          state <- runtime.state
          effect = state.trackedEffects[AdminEffectRequested].all.find(_.id == effectId).get
        yield
          assertEquals(listed.status, Status.Ok)
          assertEquals(
            effectJson.hcursor.downField("allowedResolutions").as[List[String]].toOption,
            Some(List("confirmedSucceeded", "confirmedFailed"))
          )
          assertEquals(response.status, Status.Conflict)
          assertEquals(
            responseJson.hcursor.downField("error").as[String].toOption,
            Some("EFFECT_PRINCIPAL_UNAVAILABLE")
          )
          assert(effect.status.isInstanceOf[EffectStatus.NeedsManualReconciliation])
          assertEquals(state.trackedJobs.all.size, 1)
      }
    yield ()
  }

  test("stop drain blocks effect refire while permitting owned lifecycle writes") {
    val internalRef = RefTo[User](marcel.auth.AuthMiddleware.InternalAdminSubject)
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val blockingHandler = new SingleStepJobHandler[Any, Unit, Json]("DrainBlockJob"):
      def handle(job: Json, ctx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: marcel.effects.IdempotentWriteEffect
      ): Either[JobError, List[EventDraft]] =
        started.countDown()
        if release.await(5L, TimeUnit.SECONDS) then Right(Nil)
        else Left(JobError.Permanent("test release timed out"))

    def awaitDrainAdmission(runtime: Runtime[IO, ?, ?, ?], remaining: Int = 1000): IO[Unit] =
      runtime
        .appendInternalWithDraftsWhenAdmitted(
          condition = _ => IO.pure(false),
          builders = Nil,
          drafts = Nil,
          principal = JobPrincipal.unprivilegedSystem
        )
        .attempt
        .flatMap {
          case Left(Runtime.StopDrainingException) => IO.unit
          case result if remaining <= 0 =>
            IO.raiseError(new RuntimeException(s"stop admission did not close: $result"))
          case _ => IO.cede *> awaitDrainAdmission(runtime, remaining - 1)
        }

    for
      (opts, _) <- opts0
      parked <- Runtime
        .create(opts.copy(adminJobsEnabled = true, startJobWorker = false))
        .use(parkAdminEffect(_))
      (effectId, _) = parked
      _ <- withAuthApp(
        opts.copy(
          adminJobsEnabled = true,
          jobHandlers = opts.jobHandlers :+ blockingHandler,
          startJobWorker = true
        ),
        schema
      ) { (app, secret, runtime) =>
        (for
          now <- IO.realTime.map(_.toMillis)
          requested <- runtime.append(
            EventDraft.JobRequested(
              "DrainBlockJob",
              Json.obj(),
              Nil,
              runAt = Instant.ofEpochMilli(now)
            )
          )
          jobId = requested.asInstanceOf[Event.JobRequested].trackedJobId
          didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
          drain <- runtime.drainJobsForStop(5.seconds, 1.minute, Duration.Zero).start
          _ <- awaitDrainAdmission(runtime)
          token = JwtCodec.sign(
            secret,
            internalRef,
            Instant.now(),
            1.hour
          )
          body = Json.obj(
            "resolution" -> Json.fromString("refire"),
            "explanation" -> Json.fromString("provider confirms no delivery")
          )
          blockedRefire <- app
            .run(
              Request[IO](
                Method.POST,
                Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
              ).withHeaders(
                Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
              ).withEntity(body)
            )
            .attempt
          _ <- IO(release.countDown())
          drained <- drain.joinWithNever
          state <- runtime.state
        yield
          assert(didStart, "blocking worker lane did not start")
          assert(drained.isInstanceOf[marcel.jobs.JobScheduling.DrainForStopResult.Ready])
          blockedRefire match
            case Left(Runtime.StopDrainingException) => ()
            case other => fail(s"expected stop-drain rejection, got $other")
          assert(
            state.trackedJobs.all
              .find(_.id == jobId)
              .exists(_.status.isInstanceOf[JobStatus.Succeeded]),
            "worker must persist its owned success while stop admission is closed"
          )
          assert(
            state
              .trackedEffects[AdminEffectRequested]
              .all
              .find(_.id == effectId)
              .exists(_.status.isInstanceOf[EffectStatus.NeedsManualReconciliation])
          )
          assertEquals(state.trackedJobs.all.size, 2, "blocked refire must not create a job")
        ).guarantee(IO(release.countDown()))
      }
    yield ()
  }

  test("effect reconciliation preserves authorization and request error codes") {
    val plainRef = RefTo[User]("019e2188-aaaa-7000-8000-plain00007")
    val adminRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00007")
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, userWithScopes(plainRef))
      _ <- seedMember(logPath, adminUser(adminRef))
      _ <- withAuthApp(
        opts.copy(adminJobsEnabled = true, startJobWorker = false),
        schema
      ) { (app, secret, runtime) =>
        for
          (effectId, _) <- parkAdminEffect(runtime)
          uri = Uri.unsafeFromString(s"/__marcel/admin/effects/${effectId.value}/reconcile")
          body = Json.obj(
            "resolution" -> Json.fromString("confirmedFailed"),
            "explanation" -> Json.fromString("   ")
          )
          unauthenticated <- app.run(Request[IO](Method.POST, uri).withEntity(body))
          plainToken = JwtCodec.sign(
            secret,
            plainRef,
            Instant.now(),
            1.hour
          )
          forbidden <- app.run(
            Request[IO](Method.POST, uri)
              .withHeaders(
                Header.Raw(
                  org.typelevel.ci.CIString("Authorization"),
                  s"Bearer $plainToken"
                )
              )
              .withEntity(body)
          )
          adminToken = JwtCodec.sign(
            secret,
            adminRef,
            Instant.now(),
            1.hour
          )
          missingExplanation <- app.run(
            Request[IO](Method.POST, uri)
              .withHeaders(
                Header.Raw(
                  org.typelevel.ci.CIString("Authorization"),
                  s"Bearer $adminToken"
                )
              )
              .withEntity(body)
          )
          missingJson <- missingExplanation.as[Json]
          invalidResolution <- app.run(
            Request[IO](Method.POST, uri)
              .withHeaders(
                Header.Raw(
                  org.typelevel.ci.CIString("Authorization"),
                  s"Bearer $adminToken"
                )
              )
              .withEntity(
                Json.obj(
                  "resolution" -> Json.fromString("retryMaybe"),
                  "explanation" -> Json.fromString("provider confirmed no delivery")
                )
              )
          )
          invalidResolutionJson <- invalidResolution.as[Json]
          invalidExplanation <- app.run(
            Request[IO](Method.POST, uri)
              .withHeaders(
                Header.Raw(
                  org.typelevel.ci.CIString("Authorization"),
                  s"Bearer $adminToken"
                )
              )
              .withEntity(
                Json.obj(
                  "resolution" -> Json.fromString("confirmedFailed"),
                  "explanation" -> Json.fromInt(7)
                )
              )
          )
          invalidExplanationJson <- invalidExplanation.as[Json]
          multipleInvalidFields <- app.run(
            Request[IO](Method.POST, uri)
              .withHeaders(
                Header.Raw(
                  org.typelevel.ci.CIString("Authorization"),
                  s"Bearer $adminToken"
                )
              )
              .withEntity(Json.obj("explanation" -> Json.fromInt(7)))
          )
          multipleInvalidFieldsJson <- multipleInvalidFields.as[Json]
        yield
          assertEquals(unauthenticated.status, Status.Unauthorized)
          assertEquals(forbidden.status, Status.Forbidden)
          assertEquals(missingExplanation.status, Status.BadRequest)
          assertEquals(
            missingJson.hcursor.downField("error").as[String].toOption,
            Some("EXPLANATION_REQUIRED")
          )
          assertEquals(invalidResolution.status, Status.BadRequest)
          assertEquals(
            invalidResolutionJson.hcursor.downField("error").as[String].toOption,
            Some("INVALID_RESOLUTION")
          )
          assertEquals(invalidExplanation.status, Status.BadRequest)
          assertEquals(
            invalidExplanationJson.hcursor.downField("error").as[String].toOption,
            Some("EXPLANATION_REQUIRED")
          )
          assertEquals(multipleInvalidFields.status, Status.BadRequest)
          assertEquals(
            multipleInvalidFieldsJson.hcursor.downField("error").as[String].toOption,
            Some("INVALID_RESOLUTION")
          )
      }
    yield ()
  }

  test("GET /__marcel/admin/jobs shows semantic cron config with active and last execution") {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-admin00005")
    val cronSchema = schema.copy(
      crons = List(
        MarcelServer.CronSummary(
          key = "daily-report",
          schedule = "daily at 09:00 UTC",
          produces = List("event:GenerateReportRequested"),
          priority = 3,
          remainingRuns = None
        )
      )
    )
    for
      (opts, logPath) <- opts0
      _ <- seedMember(logPath, adminUser(actorRef))
      _ <- withAuthApp(opts.copy(adminJobsEnabled = true), cronSchema) { (app, secret, runtime) =>
        def queueRun(runAt: Instant): IO[RefTo[TrackedJob]] =
          runtime
            .appendInternal(
              List(envelope =>
                Event.JobRequested(
                  envelope,
                  RefTo[TrackedJob](envelope.id.value),
                  BuiltInJobTypes.CronExecution,
                  CronExecution(Nil, 1.day.toMillis, None, "daily-report", 3).asJson,
                  Nil,
                  runAt,
                  "daily-report",
                  3,
                  principal = JobPrincipal.unprivilegedSystem
                )
              ),
              principal = JobPrincipal.unprivilegedSystem
            )
            .map(_.head.asInstanceOf[Event.JobRequested].trackedJobId)
        def appendDrafts(drafts: EventDraft*): IO[Unit] =
          runtime
            .appendInternalWithDrafts(
              builders = Nil,
              drafts = drafts.toList,
              principal = JobPrincipal.unprivilegedSystem
            )
            .void
        val token = JwtCodec.sign(secret, actorRef, Instant.now(), 1.hour)
        val fetchCron = app
          .run(
            Request[IO](Method.GET, uri"/__marcel/admin/jobs").withHeaders(
              Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
            )
          )
          .flatMap { response =>
            assertEquals(response.status, Status.Ok)
            response.as[Json].map(_.hcursor.downField("crons").downArray)
          }
        for
          now <- IO.realTime.map(_.toMillis)
          failedId <- queueRun(Instant.ofEpochMilli(now + 10000L))
          _ <- appendDrafts(
            EventDraft.JobAttempted(
              failedId,
              1,
              Some("test-worker"),
              Instant.ofEpochMilli(now + 10000L),
              Some(Instant.ofEpochMilli(now + 11000L))
            ),
            EventDraft.JobFailed(
              failedId,
              1,
              "bad cron payload",
              Instant.ofEpochMilli(now + 10001L),
              None
            )
          )
          cancelledId <- queueRun(Instant.ofEpochMilli(now + 60000L))
          _ <- appendDrafts(
            EventDraft.JobCancelled(cancelledId, "moved", Instant.ofEpochMilli(now + 10002L))
          )
          stopped <- fetchCron
          queuedId <- queueRun(Instant.ofEpochMilli(now + 120000L))
          rescheduled <- fetchCron
        yield
          assertEquals(stopped.downField("status").as[String], Right("Cancelled"))
          assertEquals(rescheduled.downField("key").as[String], Right("daily-report"))
          assertEquals(rescheduled.downField("activeJobId").as[String], Right(queuedId.value))
          assertEquals(rescheduled.downField("status").as[String], Right("Queued"))
          List(stopped, rescheduled).foreach { cron =>
            val lastExecution = cron.downField("lastExecution")
            assertEquals(lastExecution.downField("jobId").as[String], Right(failedId.value))
            assertEquals(lastExecution.downField("lastError").as[String], Right("bad cron payload"))
          }
      }
    yield ()
  }

  private def userWithScopes(id: RefTo[User], scopes: PermissionScope*): User =
    User(
      id = id,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(s"${id.value.takeRight(8)}@example.com"),
      isActive = true,
      scopes = PermissionScopes(scopes.toSet)
    )

  private def adminUser(id: RefTo[User]): User =
    userWithScopes(id, PermissionScope.MarcelAdmin)

  private def parkAdminEffect(
      runtime: Runtime[IO, ?, ?, ?],
      principal: JobPrincipal = JobPrincipal.anonymous
  ): IO[(RefTo[TrackedEffect], RefTo[TrackedJob])] =
    for
      now <- IO.realTime.map(_.toMillis)
      requested <- runtime.appendInternalWithDrafts(
        builders = Nil,
        drafts = List(EffectRequested.toDraft(AdminEffectRequested("charge"))),
        principal = principal
      )
      effectId = requested.collectFirst { case e: Event.EffectRequested => e.trackedEffectId }.get
      state <- runtime.state
      job = state.trackedJobs.all.find(_.jobType == marcel.jobs.EffectExecution.jobType).get
      _ <- runtime.appendInternalWithDrafts(
        builders = Nil,
        drafts = List(
          EventDraft.JobAttempted(
            job.id,
            1,
            Some("test-worker"),
            Instant.ofEpochMilli(now),
            Some(Instant.ofEpochMilli(now + 1000L))
          ),
          EventDraft.EffectAttempted(effectId, 1, job.id, 1, Instant.ofEpochMilli(now)),
          EventDraft.EffectNeedsManualReconciliation(
            effectId,
            1,
            ManualParkReason.Unconsultable(ParkCause.NoAnswer),
            "provider outcome unknown",
            Instant.ofEpochMilli(now + 1L),
            carrierClose = Some(CarrierClose.ProducedBy(CarrierAttempt(job.id, 1)))
          )
        ),
        principal = job.principal
      )
    yield (effectId, job.id)

  private def findReconciliationResolvedEvent(logPath: java.nio.file.Path): IO[Json] =
    EventStore.readAllPayloads(logPath).map { payloads =>
      payloads
        .flatMap(io.circe.parser.parse(_).toOption)
        .find(
          _.hcursor
            .downField("kind")
            .as[String]
            .toOption
            .contains("effect.reconciliation-resolved")
        )
        .getOrElse(fail("missing reconciliation resolution event"))
    }

  /** Stands up a runtime + AuthMiddleware-wrapped routes (mimicking what `MarcelServer.run` does in
    * production) so tests can drive requests with real Bearer tokens and verify the actor surfaces
    * in the persisted `CommandInvoked` event. Returns the log path so the test can read back the
    * JSONL and parse out the `actor` field. The bare `stand()` doesn't apply the middleware, which
    * is intentional for the existing tests but insufficient here. `seedUsers` are written to the
    * log before replay so scope-gated routes can resolve them.
    */
  private def standWithAuth(
      adminJobsEnabled: Boolean = false,
      seedUsers: List[User] = Nil,
      readPolicy: ReadPolicy[Any] { type AuthContext = Unit } = ReadPolicy.unsafeUnfiltered
  ): IO[(HttpApp[IO], Array[Byte], java.nio.file.Path)] =
    val secret = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(secret)
    val cfg = AuthConfig(secret = secret)
    for
      (opts, logPath) <- opts0
      _ <- seedUsers.traverse_(seedMember(logPath, _))
      runtime <- Runtime
        .create(opts.copy(adminJobsEnabled = adminJobsEnabled, readPolicy = readPolicy))
        .allocated
        .map(_._1)
      webDir <- IO(JFiles.createTempDirectory("server-spec-auth-web-"))
      ws <- WebSocketBuilder2[IO]
      app = AuthMiddleware(cfg, runtime.currentDb)(
        MarcelServer.routes(
          runtime,
          schema,
          readPolicy,
          io.circe.Encoder.encodeUnit,
          appDefs,
          access = DeclaredAccess.inviteOnly,
          scopeRegistry = ScopeRegistry.empty,
          adminJobsEnabled = adminJobsEnabled,
          webDir = fs2.io.file.Path.fromNioPath(webDir),
          ws = ws,
          servedIndex = TestServedIndex.of(webDir)
        )
      ).orNotFound
    yield (app, secret, logPath)

  private def withLiveAuthApp[A](
      opts: RuntimeOptions[Unit, ClockPorts, Unit],
      schemaDoc: SchemaDoc
  )(
      f: (Runtime[IO, ?, ?, ?], Array[Byte], Uri) => IO[A]
  ): IO[A] =
    val secret = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(secret)
    val cfg = AuthConfig(secret = secret)
    (for
      runtime <- Runtime.create(opts)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("server-spec-live-web-")))
      server <- NettyServer.serve(ipv4"127.0.0.1", port"0")(ws =>
        AuthMiddleware(cfg, runtime.currentDb)(
          MarcelServer.routes(
            runtime,
            schemaDoc,
            opts.readPolicy,
            io.circe.Encoder.encodeUnit,
            (Runtime.systemEntities ++ opts.entities).map(e => e.name -> e).toMap,
            access = DeclaredAccess.inviteOnly,
            scopeRegistry = ScopeRegistry.empty,
            adminJobsEnabled = opts.adminJobsEnabled,
            webDir = fs2.io.file.Path.fromNioPath(webDir),
            ws = ws,
            servedIndex = TestServedIndex.of(webDir)
          )
        ).orNotFound
      )
      result <- Resource.eval(f(runtime, secret, server.baseUri))
    yield result).use(IO.pure)

  private def withLivePresenceApp[A](
      opts: RuntimeOptions[Unit, ClockPorts, Unit],
      schemaDoc: SchemaDoc
  )(f: (Runtime[IO, ?, ?, ?], Uri) => IO[A]): IO[A] =
    (for
      _ <- Resource.make(IO(marcel.effects.PresenceRegistry.clear()))(_ =>
        IO(marcel.effects.PresenceRegistry.clear())
      )
      runtime <- Runtime.create(opts)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("server-spec-presence-web-")))
      presenceDeltas <- Resource.eval(Queue.unbounded[IO, PresenceDelta])
      presenceLock <- Resource.eval(Semaphore[IO](1))
      presenceChannel = MarcelServer.PresenceChannel(
        subscribe = Resource.pure(Stream.fromQueueUnterminated(presenceDeltas)),
        publish = presenceDeltas.offer,
        mutationLock = presenceLock
      )
      server <- NettyServer.serve(ipv4"127.0.0.1", port"0")(ws =>
        MarcelServer
          .routes(
            runtime,
            schemaDoc,
            opts.readPolicy,
            io.circe.Encoder.encodeUnit,
            (Runtime.systemEntities ++ opts.entities).map(e => e.name -> e).toMap,
            access = DeclaredAccess.inviteOnly,
            scopeRegistry = ScopeRegistry.empty,
            adminJobsEnabled = opts.adminJobsEnabled,
            webDir = fs2.io.file.Path.fromNioPath(webDir),
            ws = ws,
            presenceTimeout = 5.seconds,
            presence = Some(presenceChannel),
            servedIndex = TestServedIndex.of(webDir)
          )
          .orNotFound
      )
      result <- Resource.eval(f(runtime, server.baseUri))
    yield result).use(IO.pure)

  private def wsUri(baseUri: Uri): java.net.URI =
    java.net.URI.create(
      s"ws://127.0.0.1:${baseUri.authority.flatMap(_.port).get}/__marcel/ws/commits"
    )

  private trait BidirectionalWsSession:
    def send(text: String): IO[Unit]
    def next: IO[String]

  private def bidirectionalWsSession[A](
      uri: java.net.URI
  )(f: BidirectionalWsSession => IO[A]): IO[A] =
    Dispatcher.parallel[IO].use { dispatcher =>
      Queue.unbounded[IO, String].flatMap { received =>
        Deferred[IO, Throwable].flatMap { errored =>
          val listener = new WebSocket.Listener:
            override def onOpen(webSocket: WebSocket): Unit =
              webSocket.request(1)

            override def onText(
                webSocket: WebSocket,
                data: CharSequence,
                last: Boolean
            ): CompletionStage[?] =
              if last then dispatcher.unsafeRunAndForget(received.offer(data.toString))
              webSocket.request(1)
              CompletableFuture.completedFuture(())

            override def onError(webSocket: WebSocket, error: Throwable): Unit =
              dispatcher.unsafeRunAndForget(errored.complete(error).void)

          for
            webSocket <- IO.fromCompletableFuture(
              IO(HttpClient.newHttpClient().newWebSocketBuilder().buildAsync(uri, listener))
            )
            session = new BidirectionalWsSession:
              def send(text: String): IO[Unit] =
                IO.fromCompletableFuture(IO(webSocket.sendText(text, true))).void
              def next: IO[String] =
                IO.race(received.take, errored.get)
                  .flatMap {
                    case Left(text) => IO.pure(text)
                    case Right(error) => IO.raiseError(error)
                  }
                  .timeout(5.seconds)
            result <- f(session).guarantee(
              IO
                .fromCompletableFuture(
                  IO(webSocket.sendClose(WebSocket.NORMAL_CLOSURE, "done"))
                )
                .void
                .handleError(_ => ())
            )
          yield result
        }
      }
    }

  private def waitForPresence(isSatisfied: => Boolean, failureMessage: String): IO[Unit] =
    def loop: IO[Unit] =
      IO(isSatisfied).flatMap { satisfied =>
        if satisfied then IO.unit else IO.sleep(10.millis) *> loop
      }
    loop.timeoutTo(5.seconds, IO.raiseError(new AssertionError(failureMessage)))

  private def firstWsText(wsUri: java.net.URI, cookie: Option[String] = None)(
      commit: IO[Unit]
  ): IO[String] =
    Dispatcher.parallel[IO].use { dispatcher =>
      Deferred[IO, Either[Throwable, String]].flatMap { firstFrame =>
        val listener =
          new WebSocket.Listener:
            override def onOpen(webSocket: WebSocket): Unit =
              webSocket.request(1)

            override def onText(
                webSocket: WebSocket,
                data: CharSequence,
                last: Boolean
            ): CompletionStage[?] =
              if last then dispatcher.unsafeRunAndForget(firstFrame.complete(Right(data.toString)))
              webSocket.request(1)
              CompletableFuture.completedFuture(())

            override def onError(webSocket: WebSocket, error: Throwable): Unit =
              dispatcher.unsafeRunAndForget(firstFrame.complete(Left(error)))

        for
          ws <- IO.fromCompletableFuture(
            IO {
              val builder = HttpClient.newHttpClient().newWebSocketBuilder()
              // Like a browser: the upgrade carries the session cookie, never ?token=.
              cookie.foreach(c => builder.header("Cookie", c))
              builder.buildAsync(wsUri, listener)
            }
          )
          text <- (for
            result <- commitUntilFirstFrame(commit, firstFrame).timeout(5.seconds)
            text <- IO.fromEither(result)
          yield text).guarantee(
            IO
              .fromCompletableFuture(IO(ws.sendClose(WebSocket.NORMAL_CLOSURE, "done")))
              .void
              .handleError(_ => ())
          )
        yield text
      }
    }

  /** The server subscribes after the handshake; an early commit goes unseen. */
  private def commitUntilFirstFrame(
      commit: IO[Unit],
      firstFrame: Deferred[IO, Either[Throwable, String]]
  ): IO[Either[Throwable, String]] =
    commit *> firstFrame.get.timeoutTo(
      100.millis,
      IO.defer(commitUntilFirstFrame(commit, firstFrame))
    )

  private def withAuthApp[A](
      opts: RuntimeOptions[Unit, ClockPorts, Unit],
      schemaDoc: SchemaDoc
  )(
      f: (HttpApp[IO], Array[Byte], Runtime[IO, ?, ?, ?]) => IO[A]
  ): IO[A] =
    val secret = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(secret)
    val cfg = AuthConfig(secret = secret)
    Runtime.create(opts).use { runtime =>
      for
        webDir <- IO(JFiles.createTempDirectory("server-spec-auth-web-"))
        ws <- WebSocketBuilder2[IO]
        app = AuthMiddleware(cfg, runtime.currentDb)(
          MarcelServer.routes(
            runtime,
            schemaDoc,
            opts.readPolicy,
            io.circe.Encoder.encodeUnit,
            (Runtime.systemEntities ++ opts.entities).map(e => e.name -> e).toMap,
            access = DeclaredAccess.inviteOnly,
            scopeRegistry = ScopeRegistry.empty,
            adminJobsEnabled = opts.adminJobsEnabled,
            webDir = fs2.io.file.Path.fromNioPath(webDir),
            ws = ws,
            servedIndex = TestServedIndex.of(webDir)
          )
        ).orNotFound
        result <- f(app, secret, runtime)
      yield result
    }

  /** Read the raw persisted payloads and pick the (lone) `command.invoked` event for inspection.
    * Deliberately works on the stored JSON, not decoded events — the test asserts the wire shape of
    * the persisted `actor` field.
    */
  private def readCommandInvokedActor(logPath: java.nio.file.Path): IO[Option[String]] =
    EventStore.readAllPayloads(logPath).map { payloads =>
      payloads
        .flatMap(line => io.circe.parser.parse(line).toOption)
        .find(event =>
          event.hcursor.downField("kind").as[String].toOption.contains("command.invoked") &&
            event.hcursor.downField("name").as[String].toOption.contains("create_member")
        )
        .flatMap(_.hcursor.downField("actor").focus)
        .map(
          _.fold(
            "null",
            _.toString,
            _ => "?",
            s => s,
            _ => "?",
            _ => "?"
          )
        )
    }

  test(
    "POST /__marcel/commands/:name with valid Bearer JWT writes actor=<userid> to CommandInvoked"
  ) {
    val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-actor00001")
    val actorUser =
      User(
        actorRef,
        Instant.EPOCH,
        Instant.EPOCH,
        Email.unsafe("actor@x.com"),
        true,
        PermissionScopes.empty
      )
    for
      (app, secret, logPath) <- standWithAuth(seedUsers = List(actorUser))
      token = JwtCodec.sign(
        secret,
        actorRef,
        Instant.now(),
        1.hour
      )
      body = CommandRequest(args = Json.obj("name" -> "Bearer".asJson), clientReqId = "rid-auth-1")
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_member")
        .withEntity(body.asJson)
        .withHeaders(
          Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $token")
        )
      resp <- app.run(req)
      _ = assertEquals(resp.status, Status.Ok)
      actor <- readCommandInvokedActor(logPath)
    yield assertEquals(
      actor,
      Some(actorRef.value),
      s"CommandInvoked.actor should be the userId from the Bearer token; got: $actor"
    )
  }

  test("POST /__marcel/commands/:name without Bearer JWT writes actor=null to CommandInvoked") {
    for
      (app, _, logPath) <- standWithAuth()
      body = CommandRequest(args = Json.obj("name" -> "Anon".asJson), clientReqId = "rid-auth-2")
      req = Request[IO](Method.POST, uri"/__marcel/commands/create_member").withEntity(body.asJson)
      resp <- app.run(req)
      _ = assertEquals(resp.status, Status.Ok)
      actor <- readCommandInvokedActor(logPath)
    yield assertEquals(
      actor,
      Some("null"),
      s"unauth request should persist actor=null; got: $actor"
    )
  }
