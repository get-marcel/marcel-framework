package marcel.test

import java.nio.file.Files
import java.time.Instant
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.*

import cats.effect.{IO, Resource}
import cats.syntax.foldable.*
import com.comcast.ip4s.{ipv4, port}
import io.circe.{Encoder, Json}
import io.circe.parser.decode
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
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.sync.*
import marcel.values.*
import marcel.appaccess.{AppMembership, DeclaredAccess, MembershipStatus}
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec}
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.transport.CommandRequest
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

class LiveQuerySyncRoutesSpec extends CatsEffectSuite:
  override val munitIOTimeout: Duration = 20.seconds

  private val adaId = RefTo[User]("01970000-0000-7000-8000-000000000001")
  private val benId = RefTo[User]("01970000-0000-7000-8000-000000000002")
  private val noteRef = Ref("01970000-0000-7000-8000-000000000011")
  private val gateRef = Ref("01970000-0000-7000-8000-000000000012")
  private val secretRef = Ref("01970000-0000-7000-8000-000000000013")
  private val activityRef = Ref("01970000-0000-7000-8000-000000000014")
  private val secret = Array.fill[Byte](64)(7)

  private val note =
    EntityDef[Json](EntityName("note"), Map("title" -> FieldDef.Str(required = true)))
  private val gate =
    EntityDef[Json](EntityName("gate"), Map("isOpen" -> FieldDef.Bool(required = true)))
  private val sealedNote =
    EntityDef[Json](EntityName("sealed_note"), Map("title" -> FieldDef.Str(required = true)))
  private val activity = EntityDef[Json](
    EntityName("activity"),
    Map("title" -> FieldDef.Str(required = true)),
    unbounded = true
  )
  private val entities = List(note, gate, sealedNote, activity)
  private val defs = Runtime.entityDefsByName(entities)

  private val policy: ReadPolicy.Aux[Any, Boolean] = new ReadPolicy[Any]:
    type AuthContext = Boolean
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Boolean = actor.isDefined
    def rules: ReadRules[Any, Boolean] = ReadRules.unsafePartial(
      ReadRuleEntry(note, ReadRule.public[Any, Boolean, Json]),
      ReadRuleEntry(gate, ReadRule.hidden[Any, Boolean, Json]),
      ReadRuleEntry(sealedNote, ReadRule.hidden[Any, Boolean, Json]),
      ReadRuleEntry(activity, ReadRule.public[Any, Boolean, Json])
    )

  final case class TitleArgs(prefix: String, limit: Int) derives MarcelCodec
  final case class Text(title: String) derives MarcelCodec
  final case class Flag(isOn: Boolean) derives MarcelCodec
  final case class Empty() derives MarcelCodec
  final case class Inventory(sealedNotes: List[String], activities: List[String])
      derives MarcelCodec

  private def titles(entity: EntityDef[Json])(using db: TypedDb[Any]): List[String] =
    db.rawDb
      .getOrElse(entity.name, Map.empty)
      .values
      .flatMap(_.get("title"))
      .flatMap(_.asString)
      .toList
      .sorted

  private object NoteTitles extends LiveQuerySpec[Any, Boolean, TitleArgs, User, List[String]]:
    def access: AccessRule[Any, Boolean, TitleArgs, User] = AccessRule.authenticated

  private class NoteTitlesHandler(runs: AtomicInteger, threads: ConcurrentLinkedQueue[String])
      extends LiveQueryHandler[Any, Boolean, TitleArgs, User, List[String]](NoteTitles):
    def run(args: TitleArgs, actor: User)(using db: TypedDb[Any]): List[String] =
      runs.incrementAndGet()
      val _ = threads.add(Thread.currentThread.getName)
      val all = titles(note)
      if all.contains("explode") then throw new IllegalStateException("explode")
      all.filter(_.startsWith(args.prefix)).take(args.limit)

  private object AdminTitles extends LiveQuerySpec[Any, Boolean, Empty, User, List[String]]:
    def access: AccessRule[Any, Boolean, Empty, User] =
      AccessRule.requireScope[Any, Empty](PermissionScope.MarcelAdmin)

  private object AdminTitlesHandler
      extends LiveQueryHandler[Any, Boolean, Empty, User, List[String]](AdminTitles):
    def run(args: Empty, actor: User)(using db: TypedDb[Any]): List[String] = titles(note)

  private object GatedTitles extends LiveQuerySpec[Any, Boolean, Empty, Unit, List[String]]:
    def access: AccessRule[Any, Boolean, Empty, Unit] =
      AccessRule.when((_, context) =>
        context.db.rawDb
          .get(gate.name)
          .flatMap(_.get(gateRef))
          .flatMap(_.get("isOpen"))
          .contains(Json.True)
      )

  private object GatedTitlesHandler
      extends LiveQueryHandler[Any, Boolean, Empty, Unit, List[String]](GatedTitles):
    def run(args: Empty, proof: Unit)(using db: TypedDb[Any]): List[String] = titles(note)

  private object HiddenInventory extends LiveQuerySpec[Any, Boolean, Empty, Unit, Inventory]:
    def access: AccessRule[Any, Boolean, Empty, Unit] = AccessRule.public[Any, Empty]

  private object HiddenInventoryHandler
      extends PublicLiveQueryHandler[Any, Boolean, Empty, Inventory](HiddenInventory):
    def run(args: Empty)(using db: TypedDb[Any]): Inventory =
      Inventory(titles(sealedNote), titles(activity))

  private class TextCommandSpec(command: String) extends CommandSpec[Any, Boolean, Text, User]:
    override val name = CommandName(command)
    def access: AccessRule[Any, Boolean, Text, User] = AccessRule.authenticated[Any, Text]
    def validate(args: Text, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Text, db: TypedDb[Any]): List[EventDraft] = Nil

  private class TextCommand(command: String, draft: String => EventDraft)
      extends CommandHandler[Any, Boolean, Unit, Text, User](TextCommandSpec(command)):
    def handle(args: Text, proof: User, ports: Unit)(using db: TypedDb[Any]) =
      Right(List(draft(args.title)))

  private def creating(command: String, entity: EntityDef[Json]): TextCommand =
    TextCommand(
      command,
      title => EventDraft.EntityCreated(entity.name, Map("title" -> title.asJson))
    )

  private object RenameNote
      extends TextCommand(
        "rename_note",
        title => EventDraft.FieldUpdated(note.name, noteRef, Map("title" -> title.asJson))
      )

  private object SetGateSpec extends CommandSpec[Any, Boolean, Flag, User]:
    override val name = CommandName("set_gate")
    def access: AccessRule[Any, Boolean, Flag, User] = AccessRule.authenticated[Any, Flag]
    def validate(args: Flag, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Flag, db: TypedDb[Any]): List[EventDraft] = Nil

  private object SetGate extends CommandHandler[Any, Boolean, Unit, Flag, User](SetGateSpec):
    def handle(args: Flag, proof: User, ports: Unit)(using db: TypedDb[Any]) =
      Right(
        List(EventDraft.FieldUpdated(gate.name, gateRef, Map("isOpen" -> args.isOn.asJson)))
      )

  private object ChangeScopeSpec extends CommandSpec[Any, Boolean, Flag, User]:
    override val name = CommandName("change_scope")
    def access: AccessRule[Any, Boolean, Flag, User] = AccessRule.authenticated
    def validate(args: Flag, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Flag, db: TypedDb[Any]): List[EventDraft] = Nil

  private object ChangeScope
      extends ScopeGrantingHandler[Any, Boolean, Unit, Flag, User](ChangeScopeSpec):
    val grantable: Set[PermissionScope] = Set(PermissionScope.MarcelAdmin)
    def handleGrant(args: Flag, actor: User, ports: Unit, scopes: ScopeGrant)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val draft =
        if args.isOn then scopes.grantScopes(actor, grantable)
        else scopes.revokeScopes(actor, grantable)
      draft.map(List(_))

  private val titlesKey = NoteTitles.key(TitleArgs("a", 10))
  private val adminKey = AdminTitles.key(Empty())
  private val gatedKey = GatedTitles.key(Empty())
  private val inventoryKey = HiddenInventory.key(Empty())

  private def results(entries: (LiveQueryKey, LiveQueryOutcome)*): LiveQueryResults =
    LiveQueryResults(entries.toMap)
  private def ready[R: Encoder](value: R): LiveQueryOutcome = LiveQueryOutcome.Ready(value.asJson)
  private val denied: LiveQueryOutcome = LiveQueryOutcome.Failure(LiveQueryFailure.Denied)
  private val failed: LiveQueryOutcome = LiveQueryOutcome.Failure(LiveQueryFailure.Failed)

  private def text(frame: SyncClientFrame): String = frame.asJson.noSpaces
  private def watching(keys: LiveQueryKey*): SyncBootstrapRequest =
    SyncBootstrapRequest(Set.empty, None, keys.toSet)

  private final case class Stand(
      runtime: Runtime[IO, Boolean, Unit, Unit],
      app: HttpApp[IO],
      base: Uri,
      titleRuns: AtomicInteger,
      titleThreads: ConcurrentLinkedQueue[String]
  ):
    private def token(actor: RefTo[User]): String =
      JwtCodec.sign(secret, actor, Instant.now(), 1.hour)
    private def authenticated(request: Request[IO], actor: RefTo[User]): Request[IO] =
      request.putHeaders(
        Header.Raw(
          org.typelevel.ci.CIString("Cookie"),
          s"${AuthMiddleware.SessionCookieName}=${token(actor)}"
        )
      )
    def bootstrap(request: SyncBootstrapRequest): IO[AuthorizedSnapshot[Boolean]] =
      app
        .run(
          authenticated(
            Request[IO](Method.POST, uri"/__marcel/db?sync=2").withEntity(request.asJson),
            adaId
          )
        )
        .flatMap(_.as[Json])
        .flatMap(json => IO.fromEither(json.as[SyncBootstrap[Boolean]]))
        .flatMap {
          case SyncBootstrap.FullSnapshot(snapshot) => IO.pure(snapshot)
          case other => IO.raiseError(new AssertionError(s"expected a full snapshot, got $other"))
        }
    def post(
        command: String,
        args: Json,
        requestId: String,
        actor: RefTo[User] = adaId,
        covers: Set[CoveringKey] = Set.empty
    ): IO[SyncCommandResponse[Boolean]] =
      app
        .run(
          authenticated(
            Request[IO](
              Method.POST,
              Uri.unsafeFromString(s"/__marcel/commands/$command?sync=2")
            ).withEntity(
              SyncCommandRequest(
                CommandRequest(args, clientReqId = requestId),
                SyncCoverRequest(covers)
              ).asJson
            ),
            actor
          )
        )
        .flatMap(_.as[SyncCommandResponse[Boolean]])
    def socket: Resource[IO, SyncTestSocket] =
      SyncTestSocket.open(
        java.net.URI.create(
          s"ws://127.0.0.1:${base.authority.flatMap(_.port).get}/__marcel/ws/commits?sync=2"
        ),
        token(adaId)
      )

    def opened(keys: LiveQueryKey*): Resource[IO, (SyncTestSocket, AuthorizedSnapshot[Boolean])] =
      socket.evalMap { socket =>
        socket.send(text(SyncClientFrame.Bootstrap(watching(keys*)))) *> frame(socket).flatMap {
          case SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot)) =>
            IO.pure((socket, snapshot))
          case other => IO.raiseError(new AssertionError(s"expected a full snapshot, got $other"))
        }
      }

  private def member(id: RefTo[User], email: String): User =
    User(id, Instant.EPOCH, Instant.EPOCH, Email.unsafe(email), true, PermissionScopes.empty)
  private def membership(id: String, user: RefTo[User]): AppMembership =
    AppMembership(
      RefTo[AppMembership](id),
      Instant.EPOCH,
      Instant.EPOCH,
      None,
      MembershipStatus.Active,
      Some(user)
    )

  private def stand(): Resource[IO, Stand] =
    for
      path <- Resource.eval(IO(Files.createTempFile("live-query-sync-", ".db")))
      _ <- Resource.eval(EventStore.open(path).use { store =>
        val members = List(
          member(adaId, "ada@example.com") ->
            membership("01970000-0000-7000-8000-000000000021", adaId),
          member(benId, "ben@example.com") ->
            membership("01970000-0000-7000-8000-000000000022", benId)
        )
        val seeded = members.flatMap { (user, membership) =>
          List(
            (MarcelEntity.of[User].name, user.id.toRef, user.asJson.asObject.get.toMap),
            (
              MarcelEntity.of[AppMembership].name,
              membership.id.toRef,
              membership.asJson.asObject.get.toMap
            )
          )
        } ++ List(
          (note.name, noteRef, Map("title" -> "alpha".asJson)),
          (gate.name, gateRef, Map("isOpen" -> Json.True)),
          (sealedNote.name, secretRef, Map("title" -> "hidden".asJson)),
          (
            activity.name,
            activityRef,
            Map("id" -> activityRef.value.asJson, "title" -> "existing".asJson)
          )
        )
        val events = seeded.zipWithIndex.map { case ((entity, ref, data), index) =>
          Event.EntityCreated(
            EventEnvelope(
              EventId(f"01960000-0000-7000-8000-$index%012d"),
              Instant.EPOCH,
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
      titleRuns <- Resource.eval(IO(new AtomicInteger(0)))
      titleThreads <- Resource.eval(IO(new ConcurrentLinkedQueue[String]()))
      options = RuntimeOptions[Boolean, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        commandPorts = CommandPortRegistry(()),
        ports = (),
        entities = entities,
        readPolicy = policy,
        authContextEncoder = Encoder.encodeBoolean,
        authConfig = AuthConfig(secret = secret),
        handlers = List(
          creating("create_note", note),
          creating("create_sealed_note", sealedNote),
          creating("create_activity", activity),
          RenameNote,
          SetGate,
          ChangeScope
        ),
        liveQueries = List(
          NoteTitlesHandler(titleRuns, titleThreads),
          AdminTitlesHandler,
          GatedTitlesHandler,
          HiddenInventoryHandler
        ),
        writePolicy = WriteRules
          .unsafe[Any, Boolean](
            entities.map(entity => WriteRule.authenticated[Json](using entity))*
          )
          .userScopesGrantedBy(AccessRule.authenticated[Any, User])
      )
      runtime <- Runtime.create(options)
      directory <- Resource.eval(IO(Files.createTempDirectory("live-query-sync-web-")))
      _ <- Resource.eval(IO.blocking {
        Files.writeString(directory.resolve("index.html"), "<!doctype html><body>app</body>")
      })
      routes = (sockets: WebSocketBuilder2[IO]) =>
        AuthMiddleware(options.authConfig, runtime.currentDb)(
          MarcelServer.routes(
            runtime,
            MarcelServer.schemaDoc(options),
            policy,
            Encoder.encodeBoolean,
            defs,
            DeclaredAccess.inviteOnly,
            ScopeRegistry.empty,
            false,
            fs2.io.file.Path.fromNioPath(directory),
            sockets,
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
    yield Stand(runtime, routes(sockets), server.baseUri, titleRuns, titleThreads)

  private def frame(socket: SyncTestSocket): IO[SyncServerFrame[Boolean]] =
    socket.next.flatMap(text => IO.fromEither(decode[SyncServerFrame[Boolean]](text)))
  private def update(socket: SyncTestSocket): IO[AuthorizedDelta[Boolean]] =
    frame(socket).flatMap {
      case SyncServerFrame.Update(delta) => IO.pure(delta)
      case other => IO.raiseError(new AssertionError(s"expected an update, got $other"))
    }

  // Keep hydration after the tested frames; its reply is the queue barrier.
  private def hydration(socket: SyncTestSocket, generation: Int): IO[PositionedHydration] =
    socket.send(
      text(SyncClientFrame.Subscribe(generation, CoveringKey.Row(activity.name, activityRef)))
    ) *> frame(socket).flatMap {
      case SyncServerFrame.Hydration(value) => IO.pure(value)
      case other => IO.raiseError(new AssertionError(s"expected a hydration, got $other"))
    }

  test("live queries run on the blocking pool for every producer"):
    stand().use { stand =>
      stand.opened(titlesKey).use { (socket, _) =>
        for
          _ <- stand.bootstrap(watching(titlesKey))
          _ <- stand.post("create_note", Text("avocado").asJson, "published")
          _ <- update(socket)
          threads <- IO(stand.titleThreads.toArray.toList.map(String.valueOf))
        yield
          assert(threads.sizeIs >= 3, threads.toString)
          assert(threads.forall(_.contains("blocker")), threads.toString)
      }
    }

  test("a watch answers once at the current position and an unwatch ends the subscription"):
    val canonical = text(SyncClientFrame.Watch(titlesKey))
    val reordered = canonical.replace(
      Json.fromString(titlesKey.argsText).noSpaces,
      Json.fromString("""{"prefix":"a","limit":10}""").noSpaces
    )
    stand().use { stand =>
      stand.opened().use { (socket, initial) =>
        for
          _ <- socket.send(canonical)
          answer <- update(socket)
          _ <- socket.send(reordered)
          afterWatches <- hydration(socket, 7)
          runsAfterWatches <- IO(stand.titleRuns.get)
          _ <- stand.post("create_note", Text("avocado").asJson, "watched")
          changed <- update(socket)
          _ <- socket.send(text(SyncClientFrame.Unwatch(titlesKey)))
          afterUnwatch <- hydration(socket, 8)
          _ <- stand.post("create_note", Text("apricot").asJson, "unwatched")
          unwatched <- update(socket)
        yield
          assertNotEquals(reordered, canonical)
          assertEquals(decode[SyncClientFrame](reordered), Right(SyncClientFrame.Watch(titlesKey)))
          assertEquals(initial.liveResults, LiveQueryResults.empty)
          assertEquals(
            answer,
            AuthorizedDelta(
              initial.position,
              initial.position,
              DbPatch.empty(initial.cursor),
              initial.viewer,
              CoverState.empty,
              results(titlesKey -> ready(List("alpha"))),
              Nil
            )
          )
          assertEquals(afterWatches.generation, 7)
          assertEquals(runsAfterWatches, 1)
          assertEquals(changed.liveResults, results(titlesKey -> ready(List("alpha", "avocado"))))
          assertEquals(afterUnwatch.generation, 8)
          assertEquals(unwatched.basePosition, changed.position)
          assertEquals(unwatched.liveResults, LiveQueryResults.empty)
      }
    }

  test("another user's commit delivers a changed result with its patch and nothing otherwise"):
    def created(delta: AuthorizedDelta[Boolean], entity: EntityDef[Json]): List[Json] =
      delta.patch.upserts.getOrElse(entity.name, Map.empty).values.flatMap(_.get("title")).toList
    stand().use { stand =>
      stand.opened(titlesKey).use { (socket, initial) =>
        for
          _ <- stand.post("create_note", Text("avocado").asJson, "changes", actor = benId)
          changed <- update(socket)
          runsAfterChange <- IO(stand.titleRuns.get)
          _ <- stand.post("create_note", Text("zebra").asJson, "same-result", actor = benId)
          unchanged <- update(socket)
          runsAfterUnchanged <- IO(stand.titleRuns.get)
          _ <- stand.post("create_activity", Text("recent").asJson, "unrelated", actor = benId)
          unrelated <- update(socket)
          runsAfterUnrelated <- IO(stand.titleRuns.get)
        yield
          assertEquals(initial.liveResults, results(titlesKey -> ready(List("alpha"))))
          assertEquals(changed.basePosition, initial.position)
          assertEquals(created(changed, note), List("avocado".asJson))
          assertEquals(changed.liveResults, results(titlesKey -> ready(List("alpha", "avocado"))))
          assertEquals(runsAfterChange, 2)
          assertEquals(created(unchanged, note), List("zebra".asJson))
          assertEquals(unchanged.liveResults, LiveQueryResults.empty)
          assertEquals(runsAfterUnchanged, 3)
          assertEquals(unrelated.basePosition, unchanged.position)
          assertEquals(unrelated.liveResults, LiveQueryResults.empty)
          assertEquals(runsAfterUnrelated, 3)
      }
    }

  test("the caller's command response carries no result and the socket update delivers it"):
    stand().use { stand =>
      stand.opened(titlesKey).use { (socket, _) =>
        for
          response <- stand.post("create_note", Text("apple").asJson, "own-delta")
          pushed <- update(socket)
          replacement <- stand.post(
            "create_note",
            Text("anise").asJson,
            "own-snapshot",
            covers = Set(CoveringKey.Latest(activity.name, 1))
          )
          pushedAgain <- update(socket)
        yield
          assertEquals(pushed.liveResults, results(titlesKey -> ready(List("alpha", "apple"))))
          assertEquals(
            response.update,
            AuthorizedUpdate.Delta(pushed.copy(liveResults = LiveQueryResults.empty))
          )
          assertEquals(
            pushedAgain.liveResults,
            results(titlesKey -> ready(List("alpha", "anise", "apple")))
          )
          replacement.update match
            case AuthorizedUpdate.Snapshot(snapshot) =>
              assertEquals(snapshot.position, pushedAgain.position)
              assertEquals(snapshot.rows(note.name).size, 3)
            case other => fail(s"expected a replacing snapshot, got $other")
      }
    }

  test("HTTP recovery, socket bootstrap and socket rebase return the watched results"):
    stand().use { stand =>
      for
        recovered <- stand.bootstrap(watching(titlesKey, adminKey))
        observed <- stand.opened(titlesKey, adminKey).use { (socket, opened) =>
          for
            _ <- socket.send(text(SyncClientFrame.Rebase(3, watching(inventoryKey))))
            rebased <- frame(socket)
            _ <- stand.post("create_note", Text("avocado").asJson, "after-rebase")
            later <- update(socket)
          yield (opened, rebased, later)
        }
      yield
        val (opened, rebased, later) = observed
        assertEquals(
          recovered.liveResults,
          results(titlesKey -> ready(List("alpha")), adminKey -> denied)
        )
        assertEquals(opened, recovered)
        rebased match
          case SyncServerFrame.Rebase(generation, snapshot) =>
            assertEquals(generation, 3)
            assertEquals(snapshot.position, recovered.position)
            assertEquals(
              snapshot.liveResults,
              results(inventoryKey -> ready(Inventory(List("hidden"), List("existing"))))
            )
          case other => fail(s"expected a rebase, got $other")
        assertEquals(later.liveResults, LiveQueryResults.empty)
    }

  test("a scope revocation denies a watched query and a restored scope answers again"):
    stand().use { stand =>
      for
        _ <- stand.post("change_scope", Flag(true).asJson, "grant")
        observed <- stand.opened(adminKey).use { (socket, initial) =>
          for
            _ <- stand.post("change_scope", Flag(false).asJson, "revoke")
            revoked <- update(socket)
            _ <- stand.post("change_scope", Flag(true).asJson, "restore")
            restored <- update(socket)
          yield (initial, revoked, restored)
        }
      yield
        val (initial, revoked, restored) = observed
        assertEquals(initial.liveResults, results(adminKey -> ready(List("alpha"))))
        assertEquals(revoked.viewer.actor.map(_.scopes), Some(PermissionScopes.empty))
        assertEquals(revoked.liveResults, results(adminKey -> denied))
        assertEquals(restored.liveResults, results(adminKey -> ready(List("alpha"))))
    }

  test("a row only the access rule reads revokes a watched query"):
    stand().use { stand =>
      stand.opened(gatedKey).use { (socket, initial) =>
        for
          _ <- stand.post("set_gate", Flag(false).asJson, "close", actor = benId)
          closed <- update(socket)
          _ <- stand.post("set_gate", Flag(true).asJson, "reopen", actor = benId)
          reopened <- update(socket)
        yield
          assertEquals(initial.liveResults, results(gatedKey -> ready(List("alpha"))))
          assertEquals(closed.viewer, initial.viewer)
          assertEquals(closed.patch.upserts, Map.empty)
          assertEquals(closed.liveResults, results(gatedKey -> denied))
          assertEquals(reopened.liveResults, results(gatedKey -> ready(List("alpha"))))
      }
    }

  test("a query over hidden rows and rows outside the covers still computes"):
    stand().use { stand =>
      stand.opened(inventoryKey).use { (socket, initial) =>
        for
          _ <- stand.post("create_sealed_note", Text("locked").asJson, "hidden", actor = benId)
          hidden <- update(socket)
          _ <- stand.post("create_activity", Text("recent").asJson, "uncovered", actor = benId)
          uncovered <- update(socket)
        yield
          assertEquals(initial.rows.keySet, Set(note.name))
          assertEquals(
            initial.liveResults,
            results(inventoryKey -> ready(Inventory(List("hidden"), List("existing"))))
          )
          assertEquals(hidden.patch.upserts, Map.empty)
          assertEquals(
            hidden.liveResults,
            results(inventoryKey -> ready(Inventory(List("hidden", "locked"), List("existing"))))
          )
          assertEquals(uncovered.patch.upserts, Map.empty)
          assertEquals(
            uncovered.liveResults,
            results(
              inventoryKey -> ready(Inventory(List("hidden", "locked"), List("existing", "recent")))
            )
          )
      }
    }

  test("a throwing handler reports a failure and an incident, and the next good run delivers"):
    def queryIncidents(stand: Stand): IO[List[(String, String, Int)]] = IO(
      stand.runtime.incidents
        .since(0)
        ._2
        .filter(_.kind == "query")
        .map(incident => (incident.name, incident.message, incident.count))
    )
    stand().use { stand =>
      stand.opened(titlesKey).use { (socket, _) =>
        for
          _ <- stand.post("rename_note", Text("explode").asJson, "breaks")
          broken <- update(socket)
          incidents <- queryIncidents(stand)
          _ <- stand.post("rename_note", Text("amber").asJson, "recovers")
          recovered <- update(socket)
        yield
          assertEquals(broken.liveResults, results(titlesKey -> failed))
          assertEquals(incidents, List(("NoteTitles", "IllegalStateException: explode", 1)))
          assertEquals(recovered.liveResults, results(titlesKey -> ready(List("amber"))))
      }
    }

  test("an unknown query and undecodable arguments fail without an incident"):
    val unknown = LiveQueryKey.of(QueryName("Unknown"), Json.obj())
    val undecodable = LiveQueryKey.of(NoteTitles.name, Json.obj("prefix" -> Json.fromInt(1)))
    stand().use { stand =>
      for
        snapshot <- stand.bootstrap(watching(unknown, undecodable))
        cursor <- IO(stand.runtime.incidents.currentCursor)
      yield
        assertEquals(snapshot.liveResults, results(unknown -> failed, undecodable -> failed))
        assertEquals(cursor, 0L)
    }

  test("a socket skips frames nested beyond the level limit and answers the next one"):
    val nested =
      (1 to RequestJson.MaxLevels).foldLeft(Json.obj())((inner, _) => Json.obj("prefix" -> inner))
    val nestedPing = Json.obj("Ping" -> nested).noSpaces
    val nestedWatch = text(SyncClientFrame.Watch(LiveQueryKey.of(NoteTitles.name, nested)))
    stand().use { stand =>
      stand.opened().use { (socket, _) =>
        for
          _ <- List(nestedPing, nestedWatch, text(SyncClientFrame.Ping)).traverse_(socket.send)
          answer <- frame(socket)
          afterFrames <- hydration(socket, 9)
        yield
          assertEquals(decode[SyncClientFrame](nestedPing), Right(SyncClientFrame.Ping))
          assertEquals(answer, SyncServerFrame.Pong)
          assertEquals(afterFrames.generation, 9)
      }
    }
