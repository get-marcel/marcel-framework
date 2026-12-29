package marcel.test

import java.time.Instant

import cats.effect.{Deferred, IO, Resource}
import com.comcast.ip4s.{ipv4, port}
import io.circe.{DecodingFailure, Encoder, Json}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, Shipper}
import marcel.server.*
import marcel.sync.*
import marcel.values.*
import marcel.appaccess.{AppMembership, DeclaredAccess, MembershipStatus, RemovedFrom}
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec}
import marcel.i18n.{FrameworkCopy, I18nCatalogs, Locales, Message, Messages, TestMessages}
import marcel.effects.{Clock, CommandPortRegistry, EffectCtx, EffectHandler, PortFailure}
import marcel.transport.{CommandPatchResponse, CommandRequest, OperationRejectedResponse}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import scala.language.implicitConversions

class AuthorizedSyncRoutesSpec extends CatsEffectSuite:
  override val munitIOTimeout: Duration = 20.seconds

  private val userId = RefTo[User]("01970000-0000-7000-8000-000000000001")
  private val membershipId = RefTo[AppMembership]("01970000-0000-7000-8000-000000000002")
  private val factRef = Ref("01970000-0000-7000-8000-000000000003")
  private val noteRef = Ref("01970000-0000-7000-8000-000000000004")
  private val activityRef = Ref("01970000-0000-7000-8000-000000000005")
  private val pulseRef = Ref("01970000-0000-7000-8000-000000000006")
  private val effectActivityRef = Ref("01970000-0000-7000-8000-000000000007")
  private val user =
    User(
      userId,
      Instant.EPOCH,
      Instant.EPOCH,
      Email.unsafe("ada@example.com"),
      true,
      PermissionScopes.empty
    )
  private val membership =
    AppMembership(
      membershipId,
      Instant.EPOCH,
      Instant.EPOCH,
      None,
      MembershipStatus.Active,
      Some(userId)
    )
  private val otherUser = user.copy(
    id = RefTo[User]("01970000-0000-7000-8000-000000000008"),
    email = Email.unsafe("other@example.com")
  )
  private val otherMembership = membership.copy(
    id = RefTo[AppMembership]("01970000-0000-7000-8000-000000000009"),
    userId = Some(otherUser.id)
  )
  private val facts =
    EntityDef[Json](EntityName("facts"), Map("canManage" -> FieldDef.Bool(required = true)))
  private val note =
    EntityDef[Json](EntityName("note"), Map("title" -> FieldDef.Str(required = true)))
  private val activity = EntityDef[Json](
    EntityName("activity"),
    Map("title" -> FieldDef.Str(required = true), "note" -> FieldDef.Str(required = false)),
    frameworkFields = Some(FrameworkFieldNames("id", "createdAt", "updatedAt")),
    unbounded = true
  )
  private val pulse = EntityDef[Json](
    EntityName("pulse"),
    Map("title" -> FieldDef.Str(required = true)),
    ephemeral = true
  )
  private val entities = List(facts, note, activity, pulse)
  private val defs = Runtime.entityDefsByName(entities)
  private val secret = Array.fill[Byte](64)(7)

  private val policy: ReadPolicy.Aux[Any, Boolean] = new ReadPolicy[Any]:
    type AuthContext = Boolean
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean =
      actor.isDefined && db.rawDb
        .get(facts.name)
        .flatMap(_.get(factRef))
        .flatMap(_.get("canManage"))
        .contains(Json.True)
    def rules: ReadRules[Any, Boolean] = ReadRules.unsafePartial(
      ReadRuleEntry(facts, ReadRule.hidden[Any, Boolean, Json]),
      ReadRuleEntry(
        note,
        ReadRule.fromPredicate(ReadPredicate.auth[Any, Boolean, Json]((_, allowed) => allowed))
      ),
      ReadRuleEntry(activity, ReadRule.public[Any, Boolean, Json]),
      ReadRuleEntry(pulse, ReadRule.public[Any, Boolean, Json])
    )

  final case class Permission(canManage: Boolean) derives MarcelCodec
  final case class Text(title: String) derives MarcelCodec
  final case class Empty() derives MarcelCodec

  private object ChangePermissionSpec extends CommandSpec[Any, Boolean, Permission, Unit]:
    override val name = CommandName("change_permission")
    def access: AccessRule[Any, Boolean, Permission, Unit] = AccessRule.public[Any, Permission]
    def validate(args: Permission, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Permission, db: TypedDb[Any]): List[EventDraft] = Nil
  private object ChangePermission
      extends CommandHandler[Any, Boolean, Any, Permission, Unit](ChangePermissionSpec):
    def handle(args: Permission, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.FieldUpdated(facts.name, factRef, Map("canManage" -> args.canManage.asJson))
        )
      )

  private object ChangeScopeSpec extends CommandSpec[Any, Boolean, Permission, User]:
    override val name = CommandName("change_scope")
    def access: AccessRule[Any, Boolean, Permission, User] = AccessRule.authenticated
    def validate(args: Permission, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Permission, db: TypedDb[Any]): List[EventDraft] = Nil

  private object ChangeScope
      extends ScopeGrantingHandler[Any, Boolean, Any, Permission, User](ChangeScopeSpec):
    val grantable: Set[PermissionScope] = Set(PermissionScope.MarcelAdmin)
    def handleGrant(args: Permission, actor: User, ports: Any, scopes: ScopeGrant)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val draft =
        if args.canManage then scopes.grantScopes(actor, grantable)
        else scopes.revokeScopes(actor, grantable)
      draft.map(List(_))

  private object CreateActivitySpec extends CommandSpec[Any, Boolean, Text, User]:
    override val name = CommandName("create_activity")
    def access: AccessRule[Any, Boolean, Text, User] = AccessRule.authenticated[Any, Text]
    def validate(args: Text, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Text, db: TypedDb[Any]): List[EventDraft] = Nil
  private object CreateActivity
      extends CommandHandler[Any, Boolean, Any, Text, User](CreateActivitySpec):
    def handle(args: Text, proof: User, ports: Any)(using db: TypedDb[Any]) =
      // As the draft of a typed entity has it.
      val fields = Map("title" -> args.title.asJson, "note" -> Json.Null)
      Right(List(EventDraft.EntityCreated(activity.name, fields)))

  private class RestrictedSpec(val access: AccessRule[Any, Boolean, Text, Unit])
      extends CommandSpec[Any, Boolean, Text, Unit]:
    override val name = CommandName("restricted")
    def validate(args: Text, db: TypedDb[Any], clock: Clock): List[OperationError] =
      if db.rawDb(note.name)(noteRef)("title") == args.title.asJson then
        List(
          OperationError.Field(
            "title",
            "UNCHANGED_TITLE",
            TestMessages.text("title has not changed")
          )
        )
      else Nil
    def optimisticHint(args: Text, db: TypedDb[Any]): List[EventDraft] = Nil
  private class Restricted(
      accessRule: AccessRule[Any, Boolean, Text, Unit] =
        AccessRule.when((_, context) => context.authContext)
  ) extends CommandHandler[Any, Boolean, Any, Text, Unit](RestrictedSpec(accessRule)):
    def handle(args: Text, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(List(EventDraft.FieldUpdated(note.name, noteRef, Map("title" -> args.title.asJson))))

  private object RemoveAdmissionSpec extends CommandSpec[Any, Boolean, Empty, Unit]:
    override val name = CommandName("__test.RemoveAdmission")
    def access: AccessRule[Any, Boolean, Empty, Unit] = AccessRule.public[Any, Empty]
    def validate(args: Empty, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Empty, db: TypedDb[Any]): List[EventDraft] = Nil

  private object RemoveAdmission
      extends CommandHandler[Any, Boolean, Any, Empty, Unit](RemoveAdmissionSpec),
        SystemHandlerMarker:
    def handle(args: Empty, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        AppMembership
          .of(userId)
          .map(
            _.update(
              _.copy(
                status = MembershipStatus.Removed(RemovedFrom.Active)
              )
            ).draft
          )
          .toList
      )

  private object HeartbeatSpec extends CommandSpec[Any, Boolean, Empty, Unit]:
    override val name = CommandName("heartbeat")
    def access: AccessRule[Any, Boolean, Empty, Unit] = AccessRule.public[Any, Empty]
    def validate(args: Empty, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Empty, db: TypedDb[Any]): List[EventDraft] = Nil
  private object Heartbeat extends CommandHandler[Any, Boolean, Any, Empty, Unit](HeartbeatSpec):
    def handle(args: Empty, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.EntityCreated(
            pulse.name,
            Map("title" -> "online".asJson),
            Some(RefTarget.Resolved(RefTo[Any](pulseRef.value)))
          )
        )
      )

  final case class CompleteActivityRequested() extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[CompleteActivityRequested] =
    EffectRequested.captured[CompleteActivityRequested](EffectDeliveryMode.ProviderIdempotent)
  private class BeginActivitySpec(invocations: CountDownLatch)
      extends CommandSpec[Any, Boolean, Empty, Unit]:
    override val name = CommandName("begin_activity")
    def access: AccessRule[Any, Boolean, Empty, Unit] = AccessRule.public[Any, Empty]
    def validate(args: Empty, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Empty, db: TypedDb[Any]): List[EventDraft] = Nil
    // Runs after the HTTP route subscribes, which gates a retry.
    override def serializationKey(args: Empty): Option[String] =
      invocations.countDown()
      None
  private class BeginActivity(invocations: CountDownLatch, awaitTimeout: FiniteDuration)
      extends CommandHandler[Any, Boolean, Any, Empty, Unit](BeginActivitySpec(invocations)):
    def handle(args: Empty, proof: Unit, ports: Any)(using db: TypedDb[Any]) = Right(
      List(
        EventDraft.EntityCreated(
          activity.name,
          Map("title" -> "pending".asJson, "note" -> "original".asJson),
          Some(RefTarget.Resolved(RefTo[Any](effectActivityRef.value)))
        ),
        CompleteActivityRequested().awaited(awaitTimeout)
      )
    )
  private class CompleteActivity(
      started: CountDownLatch,
      release: CountDownLatch,
      runs: AtomicInteger,
      rejectsCompletion: Boolean
  ) extends EffectHandler[Any, Unit, CompleteActivityRequested, TestRefusal]:
    def callProvider(request: CompleteActivityRequested, context: EffectCtx, ports: Unit)(using
        capability: marcel.effects.NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      runs.incrementAndGet()
      started.countDown()
      if !release.await(10, TimeUnit.SECONDS) then
        throw new IllegalStateException("effect release was not signaled")
      Right(_ =>
        List(
          EventDraft.FieldUpdated(
            activity.name,
            if rejectsCompletion then Ref("missing-effect-row") else effectActivityRef,
            Map("title" -> "completed".asJson)
          )
        )
      )
    def onTerminalFailure(
        request: CompleteActivityRequested,
        ctx: EffectCtx,
        failure: marcel.effects.TerminalFailure[TestRefusal]
    )(using db: TypedDb[Any]): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        request: CompleteActivityRequested,
        ctx: EffectCtx,
        required: marcel.effects.ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  private final case class StandPorts(clock: Clock)

  private final case class Stand(
      runtime: Runtime[IO, Boolean, StandPorts, Unit],
      app: HttpApp[IO],
      base: Uri,
      effectStarted: CountDownLatch,
      effectRelease: CountDownLatch,
      effectRuns: AtomicInteger,
      beginActivityInvocations: CountDownLatch
  ):
    private def authenticated(
        request: Request[IO],
        actor: RefTo[User] = userId
    ): Request[IO] =
      val token =
        JwtCodec.sign(secret, actor, Instant.now(), 1.hour)
      request.putHeaders(
        Header.Raw(
          org.typelevel.ci.CIString("Cookie"),
          s"${AuthMiddleware.SessionCookieName}=$token"
        )
      )
    def get(path: String): IO[Response[IO]] =
      app.run(authenticated(Request[IO](Method.GET, Uri.unsafeFromString(path))))
    def bootstrap(
        request: SyncBootstrapRequest = SyncBootstrapRequest(Set.empty, None, Set.empty),
        actor: Option[RefTo[User]] = Some(userId)
    ): IO[Response[IO]] =
      val sync = Request[IO](Method.POST, uri"/__marcel/db?sync=2").withEntity(request.asJson)
      app.run(actor.fold(sync)(authenticated(sync, _)))
    def post(
        command: String,
        args: Json,
        requestId: String,
        sync: Boolean = true,
        covers: Set[CoveringKey] = Set.empty,
        protocol: String = "2",
        actor: Option[RefTo[User]] = Some(userId)
    ): IO[Response[IO]] =
      val query = if sync then s"?sync=$protocol" else ""
      val post =
        Request[IO](Method.POST, Uri.unsafeFromString(s"/__marcel/commands/$command$query"))
          .withEntity(
            if sync then
              SyncCommandRequest(
                CommandRequest(args, clientReqId = requestId),
                SyncCoverRequest(covers)
              ).asJson
            else CommandRequest(args, clientReqId = requestId).asJson
          )
      app.run(actor.fold(post)(authenticated(post, _)))
    def socket(sync: Boolean): Resource[IO, SyncTestSocket] =
      val token =
        JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
      val query = if sync then "?sync=2" else ""
      SyncTestSocket.open(
        java.net.URI
          .create(
            s"ws://127.0.0.1:${base.authority.flatMap(_.port).get}/__marcel/ws/commits$query"
          ),
        token
      )

  private def stand(
      shipper: Option[Shipper] = None,
      readPolicy: ReadPolicy.Aux[Any, Boolean] = policy,
      historicalLatest: Boolean = false,
      isScopeCommandEnabled: Boolean = false,
      extraActivityRows: Int = 0,
      awaitTimeout: FiniteDuration = 5.seconds,
      rejectsCompletion: Boolean = false,
      useBundledCatalog: Boolean = false,
      restricted: Restricted = Restricted(),
      transactionClock: Clock = SystemClock,
      recentCommandCapacity: Int = RecentCommands.DefaultCapacity
  ): Resource[IO, Stand] =
    for
      path <- Resource.eval(IO(Files.createTempFile("authorized-sync-", ".db")))
      _ <- Resource.eval(EventStore.open(path).use { store =>
        val seeded = List(
          (MarcelEntity.of[User].name, userId.toRef, user.asJson.asObject.get.toMap),
          (
            MarcelEntity.of[AppMembership].name,
            membershipId.toRef,
            membership.asJson.asObject.get.toMap
          ),
          (MarcelEntity.of[User].name, otherUser.id.toRef, otherUser.asJson.asObject.get.toMap),
          (
            MarcelEntity.of[AppMembership].name,
            otherMembership.id.toRef,
            otherMembership.asJson.asObject.get.toMap
          ),
          (facts.name, factRef, Map("canManage" -> Json.True)),
          (note.name, noteRef, Map("title" -> "protected".asJson)),
          (
            activity.name,
            activityRef,
            Map("id" -> activityRef.value.asJson, "title" -> "existing".asJson)
          )
        ) ++ Option
          .when(historicalLatest)(
            (activity.name, Ref("older"), Map("id" -> "older".asJson, "title" -> "older".asJson))
          )
          .toList ++ (1 to extraActivityRows).toList.map { index =>
          val ref = Ref(f"01980000-0000-7000-8000-$index%012d")
          (activity.name, ref, Map("id" -> ref.value.asJson, "title" -> s"activity $index".asJson))
        }
        val events = seeded.zipWithIndex.map { case ((entity, ref, data), index) =>
          val timestamp = if !historicalLatest then 0L else if ref == activityRef then 20L else 10L
          Event.EntityCreated(
            EventEnvelope(
              EventId(f"01960000-0000-7000-8000-$index%012d"),
              Instant.ofEpochMilli(timestamp),
              TxnId("seed")
            ),
            entity,
            ref,
            data,
            Version(1)
          )
        }
        store.append(events).void
      })
      effectStarted <- Resource.eval(IO(new CountDownLatch(1)))
      effectRelease <- Resource.eval(IO(new CountDownLatch(1)))
      effectRuns <- Resource.eval(IO(new AtomicInteger(0)))
      beginActivityInvocations <- Resource.eval(IO(new CountDownLatch(2)))
      options = RuntimeOptions[Boolean, StandPorts, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        commandPorts = CommandPortRegistry(StandPorts(transactionClock)),
        ports = (),
        entities = entities,
        readPolicy = readPolicy,
        authContextEncoder = Encoder.encodeBoolean,
        authConfig = AuthConfig(secret = secret),
        handlers = List(
          ChangePermission,
          CreateActivity,
          restricted,
          Heartbeat,
          BeginActivity(beginActivityInvocations, awaitTimeout)
        ) ++
          Option.when(isScopeCommandEnabled)(ChangeScope).toList,
        writePolicy =
          if isScopeCommandEnabled then
            WriteRules
              .unsafe[Any, Boolean]()
              .userScopesGrantedBy(AccessRule.authenticated[Any, User])
          else WriteRules.unguarded[Any, Boolean],
        effectHandlers =
          List(new CompleteActivity(effectStarted, effectRelease, effectRuns, rejectsCompletion)),
        shipperOverride = shipper,
        shipQueueMaxInflight = 2,
        recentCommandCapacity = recentCommandCapacity
      )
      runtime <- Runtime.create(options)
      directory <- Resource.eval(IO(Files.createTempDirectory("authorized-sync-web-")))
      _ <- Resource.eval(IO.blocking {
        Files.writeString(
          directory.resolve("index.html"),
          "<!doctype html><body>authorized app</body>"
        )
      })
      i18n <- Resource.eval(
        if useBundledCatalog then
          I18nCatalogs
            .load(directory, Locales.frameworkDefault)
            .flatMap(result =>
              IO.fromEither(result.left.map(error => IllegalArgumentException(error.render)))
            )
        else IO.pure(I18nCatalogs.empty(Locales.frameworkDefault))
      )
      routes = (sockets: WebSocketBuilder2[IO]) =>
        AuthMiddleware(options.authConfig, runtime.currentDb)(
          MarcelServer.routes(
            runtime,
            MarcelServer.schemaDoc(options),
            readPolicy,
            Encoder.encodeBoolean,
            defs,
            DeclaredAccess.inviteOnly,
            ScopeRegistry.empty,
            false,
            fs2.io.file.Path.fromNioPath(directory),
            sockets,
            i18n = i18n,
            servedIndex = TestServedIndex.of(directory)
          )
        ).orNotFound
      sockets <- Resource.eval(WebSocketBuilder2[IO])
      server <- EmberServerBuilder
        .default[IO]
        .withHost(ipv4"127.0.0.1")
        .withPort(port"0")
        .withHttpWebSocketApp(routes)
        .build
    yield Stand(
      runtime,
      routes(sockets),
      server.baseUri,
      effectStarted,
      effectRelease,
      effectRuns,
      beginActivityInvocations
    )

  private def snapshot(response: Response[IO]): IO[AuthorizedSnapshot[Boolean]] =
    response.as[Json].flatMap(json => IO.fromEither(json.as[SyncBootstrap[Boolean]])).flatMap {
      case SyncBootstrap.FullSnapshot(value) => IO.pure(value)
      case other => IO.raiseError(new AssertionError(s"expected full snapshot, got $other"))
    }
  private def frame(socket: SyncTestSocket): IO[SyncServerFrame[Boolean]] =
    socket.next.flatMap(text => IO.fromEither(decode[SyncServerFrame[Boolean]](text)))

  test("history navigation and reserved framework routes retain their framework 55 ownership"):
    stand().use { stand =>
      def navigation(path: String): IO[Response[IO]] =
        stand.app.run(
          Request[IO](Method.GET, Uri.unsafeFromString(path))
            .putHeaders(Header.Raw(org.typelevel.ci.CIString("Accept"), "text/html"))
        )
      for
        page <- navigation("/projects/current")
        html <- page.bodyText.compile.string
        reserved <- navigation("/__marcel/missing")
        bootstrap <- stand.bootstrap().flatMap(snapshot)
      yield
        assertEquals(page.status, Status.Ok)
        assert(html.contains("authorized app"))
        assertEquals(reserved.status, Status.NotFound)
        assertEquals(bootstrap.viewer.actor.map(_.id), Some(userId))
        assertEquals(bootstrap.rows(note.name)(noteRef)("title"), "protected".asJson)
    }

  test("malformed positioned bootstrap returns a structured rejection without invoking a command"):
    val commandBody = Json.obj(
      "command" -> CommandRequest(
        Permission(false).asJson,
        clientReqId = "invalid-bootstrap"
      ).asJson,
      "bootstrap" -> Json.obj("covers" -> Json.False)
    )
    stand().use { stand =>
      for
        before <- stand.runtime.publishedState
        response <- stand.app.run(
          Request[IO](Method.POST, uri"/__marcel/db?sync=2")
            .withEntity("{")
        )
        rejectionJson <- response.as[Json]
        rejection <- IO.fromEither(rejectionJson.as[OperationRejectedResponse])
        command <- stand.app.run(
          Request[IO](Method.POST, uri"/__marcel/commands/change_permission?sync=2")
            .withEntity(commandBody)
        )
        commandRejectionJson <- command.as[Json]
        commandRejection <- IO.fromEither(commandRejectionJson.as[OperationRejectedResponse])
        legacyCommand <- stand.app.run(
          Request[IO](Method.POST, uri"/__marcel/commands/change_permission").withEntity("{")
        )
        legacyRejection <- legacyCommand
          .as[Json]
          .flatMap(json => IO.fromEither(json.as[OperationRejectedResponse]))
        after <- stand.runtime.publishedState
      yield
        assertEquals(response.status, Status.BadRequest)
        assertEquals(command.status, Status.BadRequest)
        assertEquals(legacyCommand.status, Status.BadRequest)
        List(rejection, commandRejection, legacyRejection).foreach(result =>
          assertEquals(
            result.errors,
            List(OperationError.Form("INVALID_SYNC_REQUEST", FrameworkCopy.invalidSyncRequest))
          )
        )
        assertEquals(
          rejectionJson.hcursor.downField("errors").downArray.get[String]("text"),
          Right("The app sent a request the server could not read. Reload the page.")
        )
        assertEquals(stand.runtime.incidents.since(0L)._2, Nil)
        assertEquals(after, before)
    }

  test(
    "HTTP bootstrap and own commands update the viewer atomically while server denial remains authoritative"
  ):
    stand().use { stand =>
      for
        initial <- stand.bootstrap().flatMap(snapshot)
        response <- stand
          .post("change_permission", Permission(false).asJson, "demote")
          .flatMap(_.as[Json])
        command <- IO.fromEither(response.as[SyncCommandResponse[Boolean]])
        denied <- stand.post("restricted", Text("forbidden").asJson, "denied")
        current <- stand.bootstrap().flatMap(snapshot)
      yield
        assertEquals(initial.viewer.actor.map(_.id), Some(userId))
        assertEquals(initial.viewer.authContext, true)
        assertEquals(initial.rows.keySet, Set(note.name))
        command.update match
          case AuthorizedUpdate.Delta(delta) =>
            assertEquals(delta.basePosition, initial.position)
            assertEquals(delta.viewer.authContext, false)
            assertEquals(delta.patch.deletes, Map(note.name -> Set(noteRef)))
          case other => fail(s"expected command delta, got $other")
        assertEquals(denied.status, Status.Forbidden)
        assertEquals(current.viewer.authContext, false)
        assertEquals(current.rows, Map.empty)
    }

  test("the entity route ignores an at cursor from before a row-rule revocation"):
    stand().use { stand =>
      def noteRows(path: String): IO[Map[String, Json]] =
        stand.get(path).flatMap(_.as[Map[String, Json]])
      for
        authorized <- noteRows("/__marcel/db/note")
        beforeRevocation <- stand.runtime.snapshot.map(_._2)
        revocation <- stand.post("change_permission", Permission(false).asJson, "revoke")
        current <- noteRows("/__marcel/db/note")
        historical <- noteRows(s"/__marcel/db/note?at=${beforeRevocation.value}")
      yield
        assertEquals(authorized.keySet, Set(noteRef.value))
        assertEquals(revocation.status, Status.Ok)
        assertEquals(current, Map.empty)
        assertEquals(historical, Map.empty)
    }

  test("historical Latest reconnect falls back and HTTP revocation works after socket closure"):
    val gatedPolicy: ReadPolicy.Aux[Any, Boolean] = new ReadPolicy[Any]:
      type AuthContext = Boolean
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean =
        policy.buildAuthContext(actor)
      def rules: ReadRules[Any, Boolean] = ReadRules.unsafePartial(
        ReadRuleEntry(facts, ReadRule.hidden[Any, Boolean, Json]),
        ReadRuleEntry(note, ReadRule.public[Any, Boolean, Json]),
        ReadRuleEntry(
          activity,
          ReadRule.fromPredicate(ReadPredicate.auth[Any, Boolean, Json]((_, allowed) => allowed))
        ),
        ReadRuleEntry(pulse, ReadRule.public[Any, Boolean, Json])
      )
    val key: CoveringKey.Latest = CoveringKey.Latest(activity.name, 1)
    val request = SyncBootstrapRequest(Set(key), None, Set.empty)
    stand(readPolicy = gatedPolicy, historicalLatest = true).use { stand =>
      val accumulated = stand.socket(sync = true).use { socket =>
        for
          _ <- socket.send((SyncClientFrame.Bootstrap(request): SyncClientFrame).asJson.noSpaces)
          bootstrap <- frame(socket)
          _ <- stand
            .post("create_activity", Text("newest").asJson, "latest-created")
            .flatMap(_.as[Json])
          update <- frame(socket)
        yield
          val SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(initial)) = bootstrap: @unchecked
          val SyncServerFrame.Update(delta) = update: @unchecked
          assertEquals(initial.rows(activity.name).keySet, Set(activityRef))
          assertEquals(
            initial.rows(activity.name)(activityRef)(EntityRecord.CreatedAtField),
            20L.asJson
          )
          assertEquals(initial.covers.latestExhausted, Set.empty)
          assertEquals(
            delta.patch.upserts(activity.name).values.map(_("title")).toSet,
            Set("newest".asJson)
          )
          initial.copy(
            position = delta.position,
            cursor = delta.patch.cursor,
            rows = initial.rows.updated(
              activity.name,
              initial.rows(activity.name) ++ delta.patch.upserts(activity.name)
            )
          )
      }
      for
        cached <- accumulated
        offer = CacheOffer(
          cached.position,
          SyncIdentity.of(Some(userId.value)),
          SyncSchema.hash(defs),
          CachedPrincipal.Admitted(userId),
          cached.covers
        )
        offered = request.copy(cache = Some(offer))
        http <- stand.bootstrap(offered).flatMap(snapshot)
        ws <- stand.socket(sync = true).use { socket =>
          socket.send(
            (SyncClientFrame.Bootstrap(offered): SyncClientFrame).asJson.noSpaces
          ) *> frame(socket)
        }
        revoked <- stand
          .post("change_permission", Permission(false).asJson, "latest-revoked", covers = Set(key))
          .flatMap(_.as[Json])
          .flatMap(json => IO.fromEither(json.as[SyncCommandResponse[Boolean]]))
        current <- stand.runtime.publishedState
      yield
        assertEquals(cached.rows(activity.name).size, 2)
        assertEquals(http.position, cached.position)
        assertEquals(http.rows(activity.name).values.map(_("title")).toSet, Set("newest".asJson))
        assertEquals(ws, SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(http)))
        revoked.update match
          case AuthorizedUpdate.Snapshot(snapshot) =>
            assertEquals(snapshot.position, current.position)
            assertEquals(snapshot.viewer.authContext, false)
            assertEquals(snapshot.rows.keySet, Set(note.name))
          case other => fail(s"expected HTTP-only authoritative replacement, got $other")
    }

  test("WS bootstrap carries a typed viewer and every publication advances its exact baseline"):
    stand().use { stand =>
      stand.socket(sync = true).use { socket =>
        for
          _ <- socket.send(
            (SyncClientFrame.Bootstrap(
              SyncBootstrapRequest(Set.empty, None, Set.empty)
            ): SyncClientFrame).asJson.noSpaces
          )
          initial <- frame(socket)
          _ <- stand
            .post("change_permission", Permission(false).asJson, "ws-demote")
            .flatMap(_.as[Json])
          changed <- frame(socket)
          _ <- stand.post("heartbeat", Empty().asJson, "ws-live").flatMap(_.as[Json])
          live <- frame(socket)
        yield
          val SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(before)) = initial: @unchecked
          val SyncServerFrame.Update(delta) = changed: @unchecked
          val SyncServerFrame.Update(pulseDelta) = live: @unchecked
          assertEquals(delta.basePosition, before.position)
          assertEquals(delta.viewer.authContext, false)
          assertEquals(delta.patch.deletes, Map(note.name -> Set(noteRef)))
          assertEquals(pulseDelta.basePosition, delta.position)
          assertEquals(pulseDelta.patch.baseCursor, pulseDelta.patch.cursor)
          assertEquals(pulseDelta.patch.upserts(pulse.name)(pulseRef)("title"), "online".asJson)
      }
    }

  test("a socket's record history hides and returns with its reader's permission"):
    val key = CoveringKey.History(note.name, noteRef)
    def send(frame: SyncClientFrame) = frame.asJson.noSpaces
    def titles(record: RecordHistory): List[Json] = record.outcome match
      case HistoryOutcome.Entries(rows) =>
        rows.map(_.change).collect { case EntityChange.Created(row) => row("title") }
      case HistoryOutcome.Failed => fail(s"expected entries for ${record.key}")
    stand().use { stand =>
      stand.socket(sync = true).use { socket =>
        for
          _ <- socket.send(
            send(SyncClientFrame.Bootstrap(SyncBootstrapRequest(Set.empty, None, Set.empty)))
          )
          _ <- frame(socket)
          _ <- socket.send(send(SyncClientFrame.Subscribe(1, key)))
          hydrated <- frame(socket)
          _ <- stand.post("change_permission", Permission(false).asJson, "hide").flatMap(_.as[Json])
          hidden <- frame(socket)
          _ <- stand.post("change_permission", Permission(true).asJson, "show").flatMap(_.as[Json])
          shown <- frame(socket)
          recovered <- stand
            .bootstrap(SyncBootstrapRequest(Set(key), None, Set.empty))
            .flatMap(_.as[SyncBootstrap[Boolean]])
        yield
          val SyncServerFrame.Hydration(hydration) = hydrated: @unchecked
          val Hydrated.History(record) = hydration.hydrated: @unchecked
          val SyncServerFrame.Update(hiding) = hidden: @unchecked
          val SyncServerFrame.Update(showing) = shown: @unchecked
          val SyncBootstrap.FullSnapshot(snapshot) = recovered: @unchecked
          assertEquals(record.key, key)
          assertEquals(titles(record), List("protected".asJson))
          assertEquals(
            hiding.histories,
            List(RecordHistory(note.name, noteRef, HistoryOutcome.Entries(Nil)))
          )
          assertEquals(showing.histories, List(record))
          assertEquals(snapshot.histories, List(record))
      }
    }

  test("a socket answers an unreadable history as failed until its record is hidden"):
    val readable: CoveringKey.History = CoveringKey.History(note.name, noteRef)
    def send(frame: SyncClientFrame) = frame.asJson.noSpaces
    stand().use { stand =>
      for
        orphan <- stand.runtime
          .append(
            EventDraft.EntityCreated(note.name, Map("title" -> "orphaned".asJson)),
            causation = Some(CausationId("missing"))
          )
          .map(_.refOf)
        broken: CoveringKey.History = CoveringKey.History(note.name, orphan)
        request = SyncBootstrapRequest(Set(readable, broken), None, Set.empty)
        frames <- stand.socket(sync = true).use { socket =>
          for
            _ <- socket.send(send(SyncClientFrame.Bootstrap(request)))
            opened <- frame(socket)
            _ <- stand
              .post("change_permission", Permission(false).asJson, "hide")
              .flatMap(_.as[Json])
            changed <- frame(socket)
          yield (opened, changed)
        }
        (_, incidents) <- IO(stand.runtime.incidents.since(0))
      yield
        val (opened, changed) = frames
        val SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot)) = opened: @unchecked
        val SyncServerFrame.Update(delta) = changed: @unchecked
        val outcomes = snapshot.histories.map(record => record.key -> record.outcome).toMap
        assertEquals(snapshot.rows(note.name).keySet, Set(noteRef, orphan))
        assertEquals(outcomes(broken), HistoryOutcome.Failed)
        outcomes(readable) match
          case HistoryOutcome.Entries(rows) => assertEquals(rows.size, 1)
          case HistoryOutcome.Failed => fail("the readable history failed with the broken one")
        assertEquals(delta.patch.deletes, Map(note.name -> Set(noteRef, orphan)))
        assertEquals(
          delta.histories.map(record => record.key -> record.outcome).toMap,
          Map(readable -> HistoryOutcome.Entries(Nil), broken -> HistoryOutcome.Entries(Nil))
        )
        assertEquals(
          incidents.filter(_.kind == "history").map(incident => (incident.name, incident.count)),
          List((s"${note.name.value}/${orphan.value}", 1))
        )
    }

  test("native scope revoke clears WS rows and denies new hydration with unchanged context"):
    val scopedPolicy: ReadPolicy.Aux[Any, Boolean] = new ReadPolicy[Any]:
      type AuthContext = Boolean
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean = true
      def rules: ReadRules[Any, Boolean] = ReadRules.unsafePartial(
        ReadRuleEntry(
          note,
          ReadRule.fromPredicate(
            ReadPredicate.requireScope[Any, Boolean, Json](PermissionScope.MarcelAdmin)
          )
        ),
        ReadRuleEntry(
          activity,
          ReadRule.fromPredicate(
            ReadPredicate.requireScope[Any, Boolean, Json](PermissionScope.MarcelAdmin)
          )
        )
      )
    val scope = Set(PermissionScope.MarcelAdmin)
    val cover: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val unrequested: CoveringKey.Row = CoveringKey.Row(activity.name, Ref("older"))
    stand(readPolicy = scopedPolicy, historicalLatest = true, isScopeCommandEnabled = true).use {
      stand =>
        for
          _ <- stand
            .post("change_scope", Permission(true).asJson, "grant-scope")
            .flatMap(_.as[SyncCommandResponse[Boolean]])
          _ <- stand.socket(sync = true).use { socket =>
            for
              _ <- socket.send(
                (SyncClientFrame.Bootstrap(
                  SyncBootstrapRequest(Set(cover), None, Set.empty)
                ): SyncClientFrame).asJson.noSpaces
              )
              initial <- frame(socket)
              _ <- socket.send(
                (SyncClientFrame.Bootstrap(
                  SyncBootstrapRequest(Set.empty, None, Set.empty)
                ): SyncClientFrame).asJson.noSpaces
              )
              _ <- socket.send((SyncClientFrame.Ping: SyncClientFrame).asJson.noSpaces)
              pong <- frame(socket)
              ownRevoke <- stand
                .post("change_scope", Permission(false).asJson, "revoke-scope", covers = Set(cover))
                .flatMap(_.as[SyncCommandResponse[Boolean]])
              revoked <- frame(socket)
              _ <- socket.send(
                (SyncClientFrame.Subscribe(7, unrequested): SyncClientFrame).asJson.noSpaces
              )
              hydration <- frame(socket)
              _ <- stand
                .post("change_scope", Permission(true).asJson, "restore-scope")
                .flatMap(_.as[SyncCommandResponse[Boolean]])
              restored <- frame(socket)
            yield
              val SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(before)) =
                initial: @unchecked
              val SyncServerFrame.Update(delta) = revoked: @unchecked
              val SyncServerFrame.Hydration(denied) = hydration: @unchecked
              val SyncServerFrame.Update(granted) = restored: @unchecked
              assertEquals(before.rows.keySet, Set(note.name, activity.name))
              assertEquals(before.rows(activity.name).keySet, Set(activityRef))
              assertEquals(pong, SyncServerFrame.Pong)
              assertEquals(
                delta.viewer.actor.map(current => (current.id, current.scopes)),
                Some((userId, PermissionScopes.empty))
              )
              assertEquals(delta.viewer.authContext, true)
              assertEquals(ownRevoke.update, AuthorizedUpdate.Delta(delta))
              assertEquals(
                delta.patch.deletes,
                Map(note.name -> Set(noteRef), activity.name -> Set(activityRef))
              )
              val Hydrated.Rows(_, _, deniedRows) = denied.hydrated: @unchecked
              assertEquals(deniedRows, Map.empty)
              assertEquals(denied.position, delta.position)
              assertEquals(granted.viewer.actor.map(_.scopes), Some(PermissionScopes(scope)))
              assertEquals(granted.patch.upserts.keySet, Set(note.name, activity.name))
              assertEquals(
                granted.patch.upserts(activity.name).keySet,
                Set(activityRef, Ref("older"))
              )
          }
        yield ()
    }

  test("unsupported explicit sync protocols reject HTTP and WS before command publication"):
    stand().use { stand =>
      for
        before <- stand.runtime.publishedState
        _ <- List("3", "true", "").foldLeft(IO.unit) { (previous, protocol) =>
          previous *> (for
            db <- stand.get(s"/__marcel/db?sync=$protocol")
            ws <- stand.get(s"/__marcel/ws/commits?sync=$protocol")
            command <- stand.post(
              "change_permission",
              Permission(false).asJson,
              s"invalid-$protocol",
              protocol = protocol
            )
            _ <- List(db, ws, command).foldLeft(IO.unit) { (checked, response) =>
              checked *> response.as[OperationRejectedResponse].map { body =>
                assertEquals(response.status, Status.BadRequest)
                assertEquals(body.errors.map(_.code), List("INVALID_SYNC_REQUEST"))
              }
            }
          yield ())
        }
        after <- stand.runtime.publishedState
      yield assertEquals(after, before)
    }

  test("awaited HTTP reply preserves revocation, concurrent edits and same-cursor live state"):
    stand().use { stand =>
      for
        pending <- stand.post("begin_activity", Empty().asJson, "awaited").start
        _ <- IO.blocking(assert(stand.effectStarted.await(5, TimeUnit.SECONDS)))
        _ <- stand
          .post("change_permission", Permission(false).asJson, "revoke-during-await")
          .flatMap(_.as[Json])
        _ <- stand.runtime.append(
          EventDraft.FieldUpdated(
            activity.name,
            effectActivityRef,
            Map("note" -> "concurrent".asJson)
          )
        )
        beforeLive <- stand.runtime.publishedState
        _ <- stand.post("heartbeat", Empty().asJson, "live-during-await").flatMap(_.as[Json])
        afterLive <- stand.runtime.publishedState
        _ = assertEquals(afterLive.cursor, beforeLive.cursor)
        _ = assertEquals(
          PublishedPosition.compare(afterLive.position, beforeLive.position),
          Some(1)
        )
        _ <- IO(stand.effectRelease.countDown())
        response <- pending.joinWithNever
        body <- response.as[Json]
        result <- IO.fromEither(body.as[SyncCommandResponse[Boolean]])
      yield
        assertEquals(response.status, Status.Ok)
        val AuthorizedUpdate.Snapshot(current) = result.update: @unchecked
        assertEquals(current.viewer.authContext, false)
        assertEquals(current.rows.contains(note.name), false)
        assertEquals(current.rows(activity.name)(effectActivityRef)("title"), "completed".asJson)
        assertEquals(current.rows(activity.name)(effectActivityRef)("note"), "concurrent".asJson)
        assertEquals(current.rows(pulse.name)(pulseRef)("title"), "online".asJson)
        assertEquals(result.receipt.patch.upserts.contains(pulse.name), false)
        assertEquals(
          result.receipt.patch.upserts(activity.name)(effectActivityRef)("note"),
          "original".asJson
        )
        assertEquals(result.receipt.effects.map(_.status), List(AwaitedEffectStatus.Sent))
        assertEquals(result.receipt.clientReqId, ClientReqId("awaited"))
    }

  test("awaited receipt refuses historical private bytes and covers the current public row"):
    val rowPolicy: ReadPolicy.Aux[Any, Boolean] = new ReadPolicy[Any]:
      type AuthContext = Boolean
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean =
        policy.buildAuthContext(actor)
      def rules: ReadRules[Any, Boolean] = ReadRules.unsafePartial(
        ReadRuleEntry(
          activity,
          ReadRule.fromPredicate(
            ReadPredicate.auth[Any, Boolean, Json]((row, allowed) =>
              allowed || row.hcursor.get[String]("note").contains("public")
            )
          )
        )
      )
    stand(readPolicy = rowPolicy).use { stand =>
      for
        pending <- stand.post("begin_activity", Empty().asJson, "private-awaited").start
        _ <- IO.blocking(assert(stand.effectStarted.await(5, TimeUnit.SECONDS)))
        _ <- stand
          .post("change_permission", Permission(false).asJson, "revoke-private")
          .flatMap(_.as[Json])
        _ <- stand.runtime.append(
          EventDraft.FieldUpdated(activity.name, effectActivityRef, Map("note" -> "public".asJson))
        )
        _ <- IO(stand.effectRelease.countDown())
        response <- pending.joinWithNever
        result <- response
          .as[Json]
          .flatMap(json => IO.fromEither(json.as[SyncCommandResponse[Boolean]]))
        duplicate <- stand
          .post("begin_activity", Empty().asJson, "private-awaited")
          .flatMap(_.as[Json])
          .flatMap(json => IO.fromEither(json.as[SyncCommandResponse[Boolean]]))
        published <- stand.runtime.publishedState
      yield
        assertEquals(response.status, Status.Ok)
        assertEquals(result.receipt.patch.upserts, Map.empty)
        val AuthorizedUpdate.Snapshot(current) = result.update: @unchecked
        assertEquals(current.viewer.authContext, false)
        assertEquals(current.rows(activity.name)(effectActivityRef)("note"), "public".asJson)
        assertEquals(current.rows(activity.name)(effectActivityRef)("title"), "completed".asJson)
        assertEquals(
          current.covers,
          CoverState(Set(CoveringKey.Row(activity.name, effectActivityRef)))
        )
        assertEquals(result.receipt.effects.map(_.status), List(AwaitedEffectStatus.Sent))
        assertEquals(duplicate.receipt.clientReqId, result.receipt.clientReqId)
        assertEquals(duplicate.receipt.transaction, result.receipt.transaction)
        assertEquals(current.position, published.position)
    }

  List(false, true).foreach { isPositioned =>
    test(
      s"retry after the command publication reports its later effect (positioned=$isPositioned)"
    ):
      def receipt(body: Json): Either[DecodingFailure, (List[AwaitedEffectStatus], DbPatch)] =
        if isPositioned then
          body
            .as[SyncCommandResponse[Boolean]]
            .map(response => (response.receipt.effects.map(_.status), response.receipt.patch))
        else
          for
            effects <- body.hcursor.get[List[AwaitedEffectReceipt]]("effects")
            patch <- body.hcursor.get[DbPatch]("patch")
          yield (effects.map(_.status), patch)
      stand().use { stand =>
        def begin = stand.post("begin_activity", Empty().asJson, "retried", sync = isPositioned)
        for
          original <- begin.start
          _ <- IO.blocking(assert(stand.effectStarted.await(5, TimeUnit.SECONDS)))
          // A later acknowledgment proves the original was published.
          _ <- stand
            .post("change_permission", Permission(true).asJson, "after-original")
            .flatMap(_.as[Json])
          retry <- begin.start
          _ <- IO.blocking(assert(stand.beginActivityInvocations.await(5, TimeUnit.SECONDS)))
          _ <- IO(stand.effectRelease.countDown())
          originalBody <- original.joinWithNever.flatMap(_.as[Json])
          retryResponse <- retry.joinWithNever
          retryBody <- retryResponse.as[Json]
          (originalEffects, _) <- IO.fromEither(receipt(originalBody))
          (retryEffects, retryPatch) <- IO.fromEither(receipt(retryBody))
        yield
          assertEquals(retryResponse.status, Status.Ok)
          assertEquals(originalEffects, List(AwaitedEffectStatus.Sent))
          assertEquals(retryEffects, List(AwaitedEffectStatus.Sent))
          assertEquals(
            retryPatch.upserts(activity.name)(effectActivityRef)("title"),
            "completed".asJson
          )
          if isPositioned then
            val Right(AuthorizedUpdate.Snapshot(current)) =
              retryBody.as[SyncCommandResponse[Boolean]].map(_.update): @unchecked
            assertEquals(
              current.rows(activity.name)(effectActivityRef)("title"),
              "completed".asJson
            )
          assertEquals(stand.effectRuns.get, 1)
      }
  }

  test("old loaded reader still decodes default full/catch-up and own created unbounded rows"):
    stand().use { stand =>
      import marcel.test.frozenbrowser.{
        DbSyncResponse as OldDbSync,
        CommandPatchResponse as OldCommand
      }
      for
        initial <- stand
          .get("/__marcel/db")
          .flatMap(_.as[Json])
          .flatMap(json => IO.fromEither(json.as[OldDbSync]))
        created <- stand
          .post(
            "create_activity",
            Text("created by old browser").asJson,
            "old-create",
            sync = false
          )
          .flatMap(_.as[Json])
        receipt <- IO.fromEither(created.as[OldCommand])
        _ <- stand
          .post("restricted", Text("updated by old browser").asJson, "old-edit", sync = false)
          .flatMap(_.as[Json])
        cursor = initial match
          case OldDbSync.Snapshot(_, cursor) => cursor
          case other => fail(s"expected old snapshot, got $other")
        catchup <- stand
          .get(s"/__marcel/db?since=${cursor.value}")
          .flatMap(_.as[Json])
          .flatMap(json => IO.fromEither(json.as[OldDbSync]))
      yield
        assertEquals(
          receipt.patch.upserts(activity.name).values.toList.map(_("title")),
          List("created by old browser".asJson)
        )
        catchup match
          case OldDbSync.Delta(patch) =>
            assertEquals(
              patch.upserts(note.name)(noteRef)("title"),
              "updated by old browser".asJson
            )
            assertEquals(patch.upserts.contains(activity.name), false)
          case other => fail(s"expected old catch-up delta, got $other")
    }

  test(
    "old loaded WS receives legacy pong, hydration and commits without an unknown initial snapshot"
  ):
    stand().use { stand =>
      stand.socket(sync = false).use { socket =>
        import marcel.test.frozenbrowser.{
          ClientWebSocketFrame as OldClient,
          ServerWebSocketFrame as OldServer
        }
        for
          _ <- socket.send((OldClient.Ping: OldClient).asJson.noSpaces)
          first <- socket.next.flatMap(text => IO.fromEither(decode[OldServer](text)))
          _ <- socket.send(
            (OldClient.Subscribe(
              CoveringKey.Row(activity.name, activityRef)
            ): OldClient).asJson.noSpaces
          )
          hydrated <- socket.next.flatMap(text => IO.fromEither(decode[OldServer](text)))
          _ <- stand
            .post("heartbeat", Empty().asJson, "old-heartbeat", sync = false)
            .flatMap(_.as[Json])
          changed <- socket.next.flatMap(text => IO.fromEither(decode[OldServer](text)))
        yield
          assertEquals(first, OldServer.Pong)
          val OldServer.Hydration(hydration) = hydrated: @unchecked
          assertEquals(hydration.upserts(activity.name)(activityRef)("title"), "existing".asJson)
          val OldServer.CommitPatch(patch) = changed: @unchecked
          assertEquals(patch.upserts(pulse.name)(pulseRef)("title"), "online".asJson)
      }
    }

  test("HTTP and WS snapshots exclude unacknowledged durable and following live publications"):
    for
      started <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          started.complete(()).void *> release.get
      _ <- stand(Some(shipper)).use { stand =>
        stand.socket(sync = true).use { socket =>
          def awaitLiveHead: IO[Unit] = stand.runtime.writerDb.map(_.rawDb).flatMap { state =>
            if state.get(pulse.name).exists(_.contains(pulseRef)) then IO.unit
            else IO.cede *> awaitLiveHead
          }
          for
            initial <- stand.bootstrap().flatMap(snapshot)
            durable <- stand
              .post("change_permission", Permission(false).asJson, "pending-durable")
              .start
            _ <- started.get
            live <- stand.post("heartbeat", Empty().asJson, "pending-live").start
            _ <- awaitLiveHead
            id = ClientReqId("pending-durable")
            request = SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id))
            during <- stand.bootstrap(request).flatMap(snapshot)
            foreign <- stand.bootstrap(request, Some(otherUser.id)).flatMap(snapshot)
            _ <- socket.send(
              (SyncClientFrame.Bootstrap(
                SyncBootstrapRequest(Set.empty, None, Set.empty)
              ): SyncClientFrame).asJson.noSpaces
            )
            bootstrap <- frame(socket)
            _ <- release.complete(())
            _ <- durable.joinWithNever
            _ <- live.joinWithNever
            first <- frame(socket)
            second <- frame(socket)
          yield
            assertEquals(during.copy(commandOutcomes = Nil), initial)
            assertEquals(during.commandOutcomes, List(RecoveredCommand.Waiting(id)))
            assertEquals(foreign.commandOutcomes, List(RecoveredCommand.Unknown(id)))
            assertEquals(bootstrap, SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(initial)))
            val SyncServerFrame.Update(demoted) = first: @unchecked
            val SyncServerFrame.Update(online) = second: @unchecked
            assertEquals(demoted.basePosition, initial.position)
            assertEquals(demoted.viewer.authContext, false)
            assertEquals(online.basePosition, demoted.position)
            assertEquals(online.patch.baseCursor, online.patch.cursor)
            assertEquals(online.patch.upserts(pulse.name)(pulseRef)("title"), "online".asJson)
        }
      }
    yield ()

  test("exact HTTP and WS cache offers reuse durable rows with current live replacement"):
    stand().use { stand =>
      for
        _ <- stand.post("heartbeat", Empty().asJson, "cache-live").flatMap(_.as[Json])
        cached <- stand.bootstrap().flatMap(snapshot)
        offer = CacheOffer(
          cached.position,
          SyncIdentity.of(Some(userId.value)),
          SyncSchema.hash(defs),
          CachedPrincipal.Admitted(userId),
          CoverState.empty
        )
        request = SyncBootstrapRequest(Set.empty, Some(offer), Set.empty)
        http <- stand
          .bootstrap(request)
          .flatMap(_.as[Json])
          .flatMap(json => IO.fromEither(json.as[SyncBootstrap[Boolean]]))
        _ <- stand.socket(sync = true).use { socket =>
          for
            _ <- socket.send((SyncClientFrame.Bootstrap(request): SyncClientFrame).asJson.noSpaces)
            result <- frame(socket)
            _ <- socket.send(
              (SyncClientFrame.Subscribe(
                7,
                CoveringKey.Row(activity.name, activityRef)
              ): SyncClientFrame).asJson.noSpaces
            )
            hydrated <- frame(socket)
            _ <- socket.send(
              (SyncClientFrame.Rebase(
                8,
                request.copy(covers = Set(CoveringKey.Row(activity.name, activityRef)))
              ): SyncClientFrame).asJson.noSpaces
            )
            rebased <- frame(socket)
          yield
            val expected = SyncBootstrap.ReuseCache(
              cached.position,
              cached.cursor,
              cached.viewer,
              cached.covers,
              cached.rows.filter((name, _) => defs(name).ephemeral),
              LiveQueryResults.empty,
              Nil
            )
            assertEquals(http, expected)
            assertEquals(result, SyncServerFrame.Bootstrap(expected))
            val SyncServerFrame.Hydration(value) = hydrated: @unchecked
            assertEquals(value.position, cached.position)
            assertEquals(value.generation, 7)
            val Hydrated.Rows(_, _, rows) = value.hydrated: @unchecked
            assertEquals(rows(activity.name)(activityRef)("title"), "existing".asJson)
            val SyncServerFrame.Rebase(generation, current) = rebased: @unchecked
            assertEquals(generation, 8)
            assertEquals(current.position, cached.position)
            assertEquals(current.rows(activity.name)(activityRef)("title"), "existing".asJson)
        }
        _ <- stand
          .post("change_permission", Permission(false).asJson, "cache-invalidated")
          .flatMap(_.as[Json])
        after <- stand.bootstrap(request).flatMap(snapshot)
      yield
        assertEquals(after.viewer.authContext, false)
        assert(PublishedPosition.compare(after.position, cached.position).contains(1))
    }

  test("old loaded HTTP reader retains awaited causal rows and outcome statuses"):
    stand().use { stand =>
      import marcel.test.frozenbrowser.CommandPatchResponse as OldCommand
      for
        pending <- stand.post("begin_activity", Empty().asJson, "old-awaited", sync = false).start
        _ <- IO.blocking(assert(stand.effectStarted.await(5, TimeUnit.SECONDS)))
        _ <- IO(stand.effectRelease.countDown())
        body <- pending.joinWithNever.flatMap(_.as[Json])
        receipt <- IO.fromEither(body.as[OldCommand])
      yield
        assertEquals(
          receipt.patch.upserts(activity.name)(effectActivityRef)("title"),
          "completed".asJson
        )
        assertEquals(
          body.hcursor.downField("effects").downArray.get[String]("status"),
          Right("sent")
        )
    }

  test("HTTP recovery and commands accept covers beyond the request-line limit"):
    val coverKeys = (1 to 599)
      .map { index =>
        CoveringKey.Row(activity.name, Ref(f"01980000-0000-7000-8000-$index%012d"))
      }
      .toSet[CoveringKey] + CoveringKey.Latest(activity.name, 1)
    stand(extraActivityRows = 599).use { fixture =>
      Resource.fromAutoCloseable(IO.blocking(HttpClient.newHttpClient())).use { client =>
        val legacyTarget = fixture.base
          .withPath(Uri.Path.unsafeFromString("/__marcel/db"))
          .withQueryParam("sync", "2")
          .withQueryParam(
            "bootstrap",
            SyncBootstrapRequest(coverKeys, None, Set.empty).asJson.noSpaces
          )
        val token =
          JwtCodec.sign(secret, userId, Instant.now(), 1.hour)
        def request(path: String, body: Json): HttpRequest =
          HttpRequest
            .newBuilder(
              java.net.URI.create(
                fixture.base
                  .withPath(Uri.Path.unsafeFromString(path))
                  .withQueryParam("sync", "2")
                  .renderString
              )
            )
            .header("Cookie", s"${AuthMiddleware.SessionCookieName}=$token")
            .header("Content-Type", "application/json")
            .timeout(java.time.Duration.ofSeconds(8))
            .POST(HttpRequest.BodyPublishers.ofString(body.noSpaces))
            .build()
        val bootstrap =
          request("/__marcel/db", SyncBootstrapRequest(coverKeys, None, Set.empty).asJson)
        val command = request(
          "/__marcel/commands/change_permission",
          SyncCommandRequest(
            CommandRequest(Permission(false).asJson, clientReqId = "large-covers"),
            SyncCoverRequest(coverKeys)
          ).asJson
        )
        for
          response <- IO.blocking(client.send(bootstrap, HttpResponse.BodyHandlers.ofString()))
          _ = assert(legacyTarget.renderString.length > 40 * 1024)
          _ = assertEquals(response.statusCode(), 200)
          result = decode[SyncBootstrap[Boolean]](response.body()).toOption.get
          SyncBootstrap.FullSnapshot(snapshot) = result: @unchecked
          _ = assertEquals(snapshot.rows(activity.name).size, 600)
          _ = assertEquals(snapshot.covers.keys.toSet[CoveringKey], coverKeys)
          answered <- IO.blocking(client.send(command, HttpResponse.BodyHandlers.ofString()))
          _ = assertEquals(answered.statusCode(), 200)
          completed = decode[SyncCommandResponse[Boolean]](answered.body()).toOption.get
        yield
          assertEquals(completed.receipt.clientReqId, ClientReqId("large-covers"))
          val AuthorizedUpdate.Snapshot(updated) = completed.update: @unchecked
          assertEquals(updated.covers.keys.toSet[CoveringKey], coverKeys)
          assertEquals(updated.rows(activity.name).size, 600)
          assertEquals(updated.viewer.authContext, false)
      }
    }

  List(RecentCommands.DefaultCapacity, 0).foreach { capacity =>
    test(
      s"a discarded real POST response is recovered by sync after exactly one write (memory holds $capacity commands)"
    ):
      stand(recentCommandCapacity = capacity).use { stand =>
        val id = ClientReqId("lost-command-response")
        val request = SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id))
        for
          response <- stand.post("create_activity", Text("one created row").asJson, id.value)
          recovered <- stand.bootstrap(request).flatMap(snapshot)
          state <- stand.runtime.publishedState
          foreign <- stand.bootstrap(request, Some(otherUser.id)).flatMap(snapshot)
          anonymous <- stand.bootstrap(request, None).flatMap(snapshot)
        yield
          val List(RecoveredCommand.Confirmed(receipt, covers)) =
            recovered.commandOutcomes: @unchecked
          assertEquals(receipt.clientReqId, id)
          val List((row, fields)) = receipt.patch.upserts(activity.name).toList: @unchecked
          assertEquals(response.status, Status.Ok)
          assertEquals(fields("title"), "one created row".asJson)
          assertEquals(recovered.rows(activity.name)(row), fields)
          assertEquals(recovered.covers.keys, covers)
          assertEquals(covers, Set[CoveringKey.Slice](CoveringKey.Row(activity.name, row)))
          assertEquals(
            state
              .rows(activity.name)
              .values
              .count(_.get("title").contains("one created row".asJson)),
            1
          )
          assertEquals(foreign.viewer.actor.map(_.id), Some(otherUser.id))
          assertEquals(foreign.commandOutcomes, List(RecoveredCommand.Unknown(id)))
          assertEquals(foreign.rows.get(activity.name), None)
          assertEquals(anonymous.commandOutcomes, List(RecoveredCommand.Unknown(id)))
      }
  }

  test("an exact cache offer still delivers the requested recovery outcome"):
    stand().use { stand =>
      val id = ClientReqId("cached-lost-response")
      val request = SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id))
      for
        _ <- stand.post("create_activity", Text("cached recovery").asJson, id.value)
        uncached <- stand.bootstrap(request).flatMap(snapshot)
        offer = CacheOffer(
          uncached.position,
          SyncIdentity.of(Some(userId.value)),
          SyncSchema.hash(defs),
          CachedPrincipal.Admitted(userId),
          uncached.covers
        )
        response <- stand.bootstrap(request.copy(cache = Some(offer)))
        json <- response.as[Json]
        decoded <- IO.fromEither(json.as[SyncBootstrap[Boolean]])
      yield
        val reused = decoded match
          case result: SyncBootstrap.ReuseCache[Boolean] => result
          case other => fail(s"expected cache reuse, got $other")
        assertEquals(reused.position, uncached.position)
        assertEquals(reused.commandOutcomes, uncached.commandOutcomes)
        val List(RecoveredCommand.Confirmed(receipt, _)) = reused.commandOutcomes: @unchecked
        assertEquals(receipt.clientReqId, id)
    }

  test("recovery returns unknown for actorless commands and for a removed original owner"):
    stand().use { stand =>
      val anonymousId = ClientReqId("anonymous-command")
      val formerlyOwnedId = ClientReqId("removed-owner-command")
      val ids = Set(anonymousId, formerlyOwnedId)
      val request = SyncBootstrapRequest(Set.empty, None, Set.empty, ids)
      for
        anonymous <- stand.post(
          "change_permission",
          Permission(false).asJson,
          anonymousId.value,
          actor = None
        )
        owned <- stand.post(
          "create_activity",
          Text("created before removal").asJson,
          formerlyOwnedId.value
        )
        _ <- stand.runtime.invoke(
          RemoveAdmission,
          Empty(),
          clientReqId = ClientReqId("remove-admission")
        )
        other <- stand.bootstrap(request, Some(otherUser.id)).flatMap(snapshot)
        noActor <- stand.bootstrap(request, None).flatMap(snapshot)
        removed <- stand.bootstrap(request).flatMap(snapshot)
      yield
        assertEquals(anonymous.status, Status.Ok)
        assertEquals(owned.status, Status.Ok)
        assertEquals(removed.viewer.actor, None)
        val hidden = ids.map(id => RecoveredCommand.Unknown(id): RecoveredCommand)
        assertEquals(other.viewer.actor.map(_.id), Some(otherUser.id))
        assertEquals(other.commandOutcomes.toSet, hidden)
        assertEquals(noActor.commandOutcomes.toSet, hidden)
        assertEquals(removed.commandOutcomes.toSet, hidden)
    }

  test("a live-only command deduplicates normally and has no canonical recovery receipt"):
    stand().use { stand =>
      val id = ClientReqId("live-only-heartbeat")
      def heartbeat = stand.post("heartbeat", Empty().asJson, id.value)
      for
        before <- stand.runtime.publishedState
        first <- heartbeat
        second <- heartbeat
        recovered <- stand
          .bootstrap(SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id)))
          .flatMap(snapshot)
        after <- stand.runtime.publishedState
      yield
        assertEquals(first.status, Status.Ok)
        assertEquals(second.status, Status.Ok)
        assertEquals(after.position, before.position.copy(revision = before.position.revision.next))
        assertEquals(recovered.rows(pulse.name)(pulseRef)("title"), "online".asJson)
        assertEquals(recovered.commandOutcomes, List(RecoveredCommand.Unknown(id)))
    }

  test(
    "sync reports unknown when original POST never arrived; explicit same-ID retry creates once"
  ):
    stand().use { stand =>
      val id = ClientReqId("never-arrived")
      for
        before <- stand
          .bootstrap(SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id)))
          .flatMap(snapshot)
        _ <- stand.post("create_activity", Text("retried original").asJson, id.value)
        _ <- stand.post("create_activity", Text("retried original").asJson, id.value)
        recovered <- stand
          .bootstrap(SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id)))
          .flatMap(snapshot)
        state <- stand.runtime.publishedState
      yield
        assertEquals(before.commandOutcomes, List(RecoveredCommand.Unknown(id)))
        assert(recovered.commandOutcomes.head.isInstanceOf[RecoveredCommand.Confirmed])
        assertEquals(
          state
            .rows(activity.name)
            .values
            .count(_.get("title").contains("retried original".asJson)),
          1
        )
    }

  test("socket bootstrap and rebase carry recovery outcomes alongside synchronized data"):
    stand().use { stand =>
      val id = ClientReqId("socket-lost-response")
      for
        _ <- stand.post("create_activity", Text("socket result").asJson, id.value)
        _ <- stand.socket(sync = true).use { socket =>
          for
            _ <- socket.send(
              (SyncClientFrame.Bootstrap(
                SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id))
              ): SyncClientFrame).asJson.noSpaces
            )
            opened <- frame(socket)
            _ <- socket.send(
              (SyncClientFrame.Rebase(
                5,
                SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id))
              ): SyncClientFrame).asJson.noSpaces
            )
            rebased <- frame(socket)
          yield
            val SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(first)) = opened: @unchecked
            val SyncServerFrame.Rebase(5, second) = rebased: @unchecked
            assertEquals(first.commandOutcomes, second.commandOutcomes)
            val List(RecoveredCommand.Confirmed(receipt, covers)) =
              first.commandOutcomes: @unchecked
            val List((row, _)) = receipt.patch.upserts(activity.name).toList: @unchecked
            assertEquals(covers, Set[CoveringKey.Slice](CoveringKey.Row(activity.name, row)))
            assertEquals(first.covers.keys, covers)
            assertEquals(second.covers.keys, covers)
            assertEquals(first.rows(activity.name)(row)("title"), "socket result".asJson)
            assertEquals(second.rows, first.rows)
        }
      yield ()
    }

  List(false, true).foreach { isPositioned =>
    test(s"command retries enforce current access (positioned=$isPositioned)"):
      stand().use { stand =>
        def submit(title: String, requestId: String): IO[Response[IO]] =
          stand.post("restricted", Text(title).asJson, requestId, sync = isPositioned)
        def rejection(response: Response[IO]): IO[List[String]] =
          response
            .as[Json]
            .flatMap(json => IO.fromEither(json.as[OperationRejectedResponse]))
            .map(_.errors.map(OperationError.code))

        for
          originalRejection <- submit("protected", "rejected-retry")
          originalErrors <- rejection(originalRejection)
          accepted <- submit("private title", "accepted-retry")
          beforeAllowedRetries <- stand.runtime.publishedState
          allowed <- submit("private title", "accepted-retry")
          allowedBody <- allowed.as[Json]
          allowedPatch <- IO.fromEither(
            if isPositioned then allowedBody.as[SyncCommandResponse[Boolean]].map(_.receipt.patch)
            else allowedBody.as[CommandPatchResponse].map(_.patch)
          )
          allowedRejection <- submit("protected", "rejected-retry").flatMap(rejection)
          afterAllowedRetries <- stand.runtime.publishedState
          _ <- stand.post("change_permission", Permission(false).asJson, "revoke-before-retry")
          beforeDeniedRetries <- stand.runtime.publishedState
          deniedSuccess <- submit("private title", "accepted-retry")
          deniedRejection <- submit("protected", "rejected-retry")
          _ <- IO {
            assertEquals(deniedSuccess.status, Status.Forbidden)
            assertEquals(deniedRejection.status, Status.Forbidden)
          }
          successErrors <- rejection(deniedSuccess)
          rejectionErrors <- rejection(deniedRejection)
          afterDeniedRetries <- stand.runtime.publishedState
        yield
          assertEquals(accepted.status, Status.Ok)
          assertEquals(originalRejection.status, Status.UnprocessableContent)
          assertEquals(originalErrors, List("UNCHANGED_TITLE"))
          assertEquals(allowed.status, Status.Ok)
          assertEquals(allowedPatch.upserts(note.name)(noteRef)("title"), "private title".asJson)
          assertEquals(allowedRejection, List("UNCHANGED_TITLE"))
          assertEquals(afterAllowedRetries.position, beforeAllowedRetries.position)
          assertEquals(successErrors, List("FORBIDDEN"))
          assertEquals(rejectionErrors, List("FORBIDDEN"))
          assertEquals(afterDeniedRetries.position, beforeDeniedRetries.position)
      }
  }

  test("a throw from retry authorization returns an opaque handler defect without publication"):
    val diagnostic = "private authorization diagnostic"
    val restricted = Restricted(AccessRule.when { (_, context) =>
      if !context.authContext then throw MarcelError.Generic("AUTH_POLICY_FAILED", diagnostic)
      true
    })
    stand(restricted = restricted).use { stand =>
      def submit = stand.post("restricted", Text("changed").asJson, "retry-with-throw")
      for
        accepted <- submit
        _ <- stand.post("change_permission", Permission(false).asJson, "revoke-before-throw")
        before <- stand.runtime.publishedState
        retry <- submit
        body <- retry.as[Json]
        after <- stand.runtime.publishedState
      yield
        assertEquals(accepted.status, Status.Ok)
        assertEquals(retry.status, Status.UnprocessableContent, body.noSpaces)
        assertEquals(
          body.as[OperationRejectedResponse].map(_.errors.map(OperationError.code)),
          Right(List("HANDLER_THREW"))
        )
        assertEquals(
          body.hcursor.downField("errors").downArray.get[String]("text"),
          Right(Messages.source(Message(FrameworkCopy.serverError)))
        )
        assert(!body.noSpaces.contains(diagnostic))
        assertEquals(after.position, before.position)
        assertEquals(after.cursor, before.cursor)
        val incidents = stand.runtime.incidents.since(0)._2
        assertEquals(
          incidents.map(incident => (incident.kind, incident.name, incident.message)),
          List(("handler", "restricted", s"Generic: $diagnostic"))
        )
    }

  test("a defect from retry authorization records an incident without publication"):
    val diagnostic = "private access defect"
    val restricted = Restricted(
      AccessRule.when(
        (_, context) => context.authContext,
        OperationError.defect(DefectCode.MissingSecret, diagnostic)
      )
    )
    stand(restricted = restricted).use { stand =>
      def submit = stand.post("restricted", Text("changed").asJson, "retry-with-defect")
      for
        accepted <- submit
        _ <- stand.post("change_permission", Permission(false).asJson, "revoke-before-defect")
        before <- stand.runtime.publishedState
        retry <- submit
        response <- retry
          .as[Json]
          .flatMap(json => IO.fromEither(json.as[OperationRejectedResponse]))
        after <- stand.runtime.publishedState
      yield
        assertEquals(accepted.status, Status.Ok)
        assertEquals(retry.status, Status.UnprocessableContent)
        assertEquals(response.errors, List(OperationError.Defect(DefectCode.MissingSecret, None)))
        assertEquals(after.position, before.position)
        assertEquals(after.cursor, before.cursor)
        val incidents = stand.runtime.incidents.since(0)._2
        assertEquals(
          incidents.map(incident => (incident.kind, incident.name, incident.message)),
          List(("defect", "restricted", s"MISSING_SECRET: $diagnostic"))
        )
    }

  test("typed command retry rechecks admission after the actor is removed"):
    stand().use { stand =>
      val clientReqId = ClientReqId("typed-retry")
      def create =
        stand.runtime.invoke(
          CreateActivity,
          Text("created"),
          Some(userId),
          clientReqId = clientReqId
        )
      for
        accepted <- create
        _ <- stand.runtime.invoke(
          RemoveAdmission,
          Empty(),
          clientReqId = ClientReqId("remove-typed-actor")
        )
        before <- stand.runtime.publishedState
        retry <- create.attempt
        after <- stand.runtime.publishedState
      yield
        assertEquals(
          accepted.collect { case event: Event.EntityCreated => event.data("title") },
          List("created".asJson)
        )
        retry match
          case Left(CommandRejectedError(errors)) =>
            assertEquals(errors.map(OperationError.code), List("REQUIRES_LOGIN"))
          case other => fail(s"expected admission refusal, got $other")
        assertEquals(after.position, before.position)
    }

  List(RecentCommands.DefaultCapacity, 0).foreach { capacity =>
    test(
      s"recovery reports rejection and waits for a tracked effect beyond three seconds (memory holds $capacity commands)"
    ):
      stand(awaitTimeout = 8.seconds, recentCommandCapacity = capacity).use { stand =>
        val rejectedId = ClientReqId("recover-rejection")
        val awaitedId = ClientReqId("recover-awaiting-effect")
        for
          _ <- stand.post("change_permission", Permission(false).asJson, "revoke-before-rejection")
          rejection <- stand.post("restricted", Text("denied").asJson, rejectedId.value)
          originalErrors <- rejection
            .as[Json]
            .flatMap(json => IO.fromEither(json.as[OperationRejectedResponse]).map(_.errors))
          rejected <- stand
            .bootstrap(SyncBootstrapRequest(Set.empty, None, Set.empty, Set(rejectedId)))
            .flatMap(snapshot)
          pending <- stand.post("begin_activity", Empty().asJson, awaitedId.value).start
          _ <- IO.blocking(assert(stand.effectStarted.await(5, TimeUnit.SECONDS)))
          _ <- IO.sleep(4.seconds)
          outstanding <- stand
            .bootstrap(SyncBootstrapRequest(Set.empty, None, Set.empty, Set(awaitedId)))
            .flatMap(snapshot)
            .timeout(1.second)
          _ <- IO(stand.effectRelease.countDown())
          original <- pending.joinWithNever
            .flatMap(_.as[Json])
            .flatMap(value => IO.fromEither(value.as[SyncCommandResponse[Boolean]]))
          completed <- stand
            .bootstrap(SyncBootstrapRequest(Set.empty, None, Set.empty, Set(awaitedId)))
            .flatMap(snapshot)
        yield
          assertEquals(rejection.status, Status.Forbidden)
          val RecoveredCommand.Rejected(id, errors) = rejected.commandOutcomes.head: @unchecked
          assertEquals(id, rejectedId)
          assertEquals(errors.map(OperationError.code), List("FORBIDDEN"))
          assertEquals(errors, originalErrors)
          assertEquals(outstanding.commandOutcomes, List(RecoveredCommand.Waiting(awaitedId)))
          val RecoveredCommand.Confirmed(receipt, _) = completed.commandOutcomes.head: @unchecked
          assertEquals(receipt.effects.map(_.status), List(AwaitedEffectStatus.Sent))
          assertEquals(receipt, original.receipt)
      }
  }

  test("recovery sees an effect shipped after the live await deadline"):
    val timeout = 3.seconds
    val id = ClientReqId("late-await-effect")
    val request = SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id))
    val clock = MovableClock(Instant.parse("2026-01-01T00:00:00Z"))
    for
      effectTransaction <- Deferred[IO, List[Event]]
      release <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          if events.exists(_.isInstanceOf[Event.EffectAttemptSucceeded]) then
            effectTransaction.complete(events).void *> release.get
          else IO.unit
      _ <- stand(Some(shipper), awaitTimeout = timeout, transactionClock = clock).use { stand =>
        def begin = stand.post("begin_activity", Empty().asJson, id.value)
        def eventuallyCompleted: IO[Unit] =
          stand.runtime.publishedState.flatMap { state =>
            if state.rows(activity.name)(effectActivityRef)("title") == "completed".asJson then
              IO.unit
            else IO.sleep(20.millis) *> IO.defer(eventuallyCompleted)
          }
        val scenario = for
          initial <- stand.runtime.publishedState
          pending <- begin.start
          _ <- IO.blocking(assert(stand.effectStarted.await(5, TimeUnit.SECONDS)))
          _ <- IO(stand.effectRelease.countDown())
          staged <- effectTransaction.get.timeout(3.seconds)
          original <- pending.joinWithNever
            .flatMap(_.as[Json])
            .flatMap(body => IO.fromEither(body.as[SyncCommandResponse[Boolean]]))
          // Recovery judges the deadline on this clock, not the timer.
          _ <- IO(clock.advanceBy(timeout))
          beforeShip <- stand.bootstrap(request).flatMap(snapshot)
          logged <- stand.runtime.eventsSince(initial.cursor)
          _ <- release.complete(())
          _ <- eventuallyCompleted.timeout(3.seconds)
          recovered <- stand.bootstrap(request).flatMap(snapshot)
          replayed <- begin
            .flatMap(_.as[Json])
            .flatMap(body => IO.fromEither(body.as[SyncCommandResponse[Boolean]]))
        yield
          val requested = logged.get.collectFirst { case event: Event.EffectRequested => event }.get
          assert(staged.head.envelope.t.isBefore(requested.envelope.t.plusMillis(timeout.toMillis)))
          val List(RecoveredCommand.Confirmed(before, _)) = beforeShip.commandOutcomes: @unchecked
          assertEquals(original.receipt.effects.map(_.status), List(AwaitedEffectStatus.Pending))
          assertEquals(before, original.receipt)
          assertEquals(beforeShip.rows(activity.name)(effectActivityRef)("title"), "pending".asJson)
          val List(RecoveredCommand.Confirmed(receipt, _)) = recovered.commandOutcomes: @unchecked
          assertEquals(receipt.effects.map(_.status), List(AwaitedEffectStatus.Sent))
          assertEquals(receipt, replayed.receipt)
          assertEquals(
            receipt.patch.upserts(activity.name)(effectActivityRef)("title"),
            "completed".asJson
          )
          assertEquals(
            recovered.rows(activity.name)(effectActivityRef)("title"),
            "completed".asJson
          )
          assertEquals(stand.effectRuns.get, 1)
        scenario.guarantee(release.complete(()).void)
      }
    yield ()

  test("recovered effect receipts use the app locale and keep diagnostics private"):
    stand(rejectsCompletion = true, useBundledCatalog = true).use { stand =>
      val id = ClientReqId("localized-effect-receipt")
      val request = SyncBootstrapRequest(Set.empty, None, Set.empty, Set(id))
      for
        _ <- IO(stand.effectRelease.countDown())
        posted <- stand.post("begin_activity", Empty().asJson, id.value)
        json <- posted.as[Json]
        original <- IO.fromEither(json.as[SyncCommandResponse[Boolean]])
        recovered <- stand.bootstrap(request).flatMap(snapshot)
      yield
        val List(RecoveredCommand.Confirmed(receipt, _)) = recovered.commandOutcomes: @unchecked
        assertEquals(receipt, original.receipt)
        val List(effect) = receipt.effects: @unchecked
        assertEquals(effect.status, AwaitedEffectStatus.LocalCompletionFailed)
        assertEquals(effect.error, Some("Algo deu errado no servidor."))
    }
