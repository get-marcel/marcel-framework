package marcel.test

import java.time.Instant

import cats.effect.std.{Dispatcher, Queue}
import cats.effect.{Deferred, IO, Resource}
import io.circe.Json
import io.circe.parser.{decode, parse}
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.auth.{AuthMiddleware, Session}
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite
import org.http4s.Uri
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.websocket.WebSocketBuilder2
import com.comcast.ip4s.{ipv4, port}

import java.net.http.{HttpClient, WebSocket as JdkWebSocket}
import java.nio.file.Files as JFiles
import java.util.concurrent.{CompletableFuture, CompletionStage}
import scala.concurrent.duration.*

/** End-to-end coverage of `@unbounded`: the macro flag, JVM full-API extensions, snapshot
  * exclusion, catch-up inclusion, and the WS slice-subscription protocol (hydration frames +
  * covered-key patch filtering).
  */
class PartialEntitySyncSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 20.seconds

  case class Topic(
      id: RefTo[Topic],
      createdAt: Instant,
      updatedAt: Instant,
      title: String
  ) extends Entity[Topic] derives MarcelCodec, MarcelEntity

  @unbounded
  case class Post(
      id: RefTo[Post],
      createdAt: Instant,
      updatedAt: Instant,
      topicId: RefTo[Topic],
      body: String
  ) extends Entity[Post] derives MarcelCodec, MarcelEntity:
    def topic(using db: TypedDb[Any]): Option[Topic] = topicId.resolve

  type Schema = (topics: Topic, posts: Post)

  private val topicEntity = EntityName("topic")
  private val postEntity = EntityName("post")

  private val topicDef: EntityDef[Topic] = MarcelEntity.of[Topic]
  private val postDef: EntityDef[Post] = MarcelEntity.of[Post]

  private val appDefs: Map[EntityName, EntityDef[?]] =
    (Runtime.systemEntities ++ List(topicDef, postDef)).map(e => e.name -> e).toMap

  private val schema = SchemaDoc(
    entities = List(
      SchemaEntityDoc.fromEntityDef(topicDef, Version(1)),
      SchemaEntityDoc.fromEntityDef(postDef, Version(1))
    ),
    commands = Nil,
    secrets = Nil,
    crons = Nil
  )

  private def opts0: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("partial-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.unsafeUnfiltered,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(topicDef, postDef),
        ports = ()
      )
    }

  private def createTopic(rt: Runtime[IO, ?, ?, ?], title: String): IO[Ref] =
    rt.append(EventDraft.EntityCreated(topicEntity, Map("title" -> title.asJson)))
      .map(_.refOf)

  private def createPost(rt: Runtime[IO, ?, ?, ?], topic: Ref, body: String): IO[Ref] =
    rt.append(
      EventDraft.EntityCreated(
        postEntity,
        Map("topicId" -> topic.value.asJson, "body" -> body.asJson)
      )
    ).map(_.refOf)

  // Macro flag + JVM API surface

  test("@unbounded sets EntityDef.unbounded; plain entities stay instant"):
    assert(postDef.unbounded, "@unbounded must flip the EntityDef flag")
    assert(!topicDef.unbounded, "entities without the annotation stay instant")

  test("JVM keeps the full query API on a partial entity (extensions) and slices are total"):
    for
      opts <- opts0
      _ <- Runtime.create(opts).use { rt =>
        for
          topicA <- createTopic(rt, "A")
          topicB <- createTopic(rt, "B")
          _ <- createPost(rt, topicA, "post-1")
          _ <- IO.sleep(5.millis)
          _ <- createPost(rt, topicA, "post-2")
          _ <- IO.sleep(5.millis)
          _ <- createPost(rt, topicB, "post-3")
          raw <- rt.state
        yield
          val db = TypedDb.detached[Schema](raw)
          // Full-scan extensions (JVM-only).
          assertEquals(db.posts.all.map(_.body), List("post-1", "post-2", "post-3"))
          assertEquals(db.posts.where(_.body == "post-2").map(_.body), List("post-2"))
          assertEquals(db.posts.count, 3)
          // Slice accessors are total on the server (everything covered).
          val slice = db.posts.referencingByField("topicId", topicA)
          assertEquals(slice.fold(List.empty[String])(_.map(_.body)), List("post-1", "post-2"))
          val window = db.posts.latest(2)
          assertEquals(window.fold(List.empty[String])(_.map(_.body)), List("post-3", "post-2"))
          val ref = db.posts.where(_.body == "post-1").head.id
          assertEquals(db.posts.find(ref).toOption.map(_.body), Some("post-1"))
      }
    yield ()

  test("typed `referencing` selector captures the ref field name"):
    for
      opts <- opts0
      _ <- Runtime.create(opts).use { rt =>
        for
          topicA <- createTopic(rt, "A")
          _ <- createPost(rt, topicA, "post-1")
          raw <- rt.state
        yield
          val db = TypedDb.detached[Schema](raw)
          val slice = db.posts.referencing(_.topicId, RefTo[Topic](topicA.value))
          assertEquals(slice.fold(List.empty[String])(_.map(_.body)), List("post-1"))
      }
    yield ()

  // Snapshot exclusion + catch-up inclusion

  test("GET /__marcel/db excludes @unbounded entities; instant entities ship"):
    stand().use { (rt, app) =>
      for
        topicA <- createTopic(rt, "A")
        _ <- createPost(rt, topicA, "post-1")
        json <- getDb(app)
      yield
        assertEquals(json.hcursor.downField("isSnapshot").as[Boolean], Right(true))
        val db = json.hcursor.downField("db")
        assert(
          db.downField("topic").focus.flatMap(_.asObject).exists(_.nonEmpty),
          s"instant entity must ship in the snapshot: $json"
        )
        assertEquals(
          db.downField("post").focus,
          None,
          s"partial entity must NOT ship in the snapshot: $json"
        )
    }

  test("GET /__marcel/db?since= catch-up strips @unbounded UPSERTS but keeps DELETES"):
    stand().use { (rt, app) =>
      for
        topicA <- createTopic(rt, "A")
        doomed <- createPost(rt, topicA, "doomed")
        snap <- getDb(app)
        base = snap.hcursor.downField("cursor").as[String].toOption.get
        // While "offline": one new post (upsert candidate — must be stripped: the server can't
        // know which slices this client covers, and covered slices re-hydrate on reconnect) and
        // one delete (must flow: hydration frames carry only upserts, so this is the one signal
        // that evicts a removed slice row).
        _ <- createPost(rt, topicA, "offline-post")
        _ <- rt.append(EventDraft.EntityDeleted(postEntity, doomed))
        delta <- getDb(app, since = Some(base))
      yield
        assertEquals(delta.hcursor.downField("isSnapshot").as[Boolean], Right(false))
        val patch = delta.hcursor.downField("patch")
        assertEquals(
          patch.downField("upserts").downField("post").focus,
          None,
          s"@unbounded upserts must not ride the HTTP catch-up: $delta"
        )
        assertEquals(
          patch.downField("deletes").downField("post").as[Set[String]],
          Right(Set(doomed.value)),
          s"@unbounded deletes must still flow through catch-up: $delta"
        )
    }

  // WS slice subscriptions

  test("subscribe ByRef answers a hydration frame with only the matching rows"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        for
          topicA <- createTopic(rt, "A")
          topicB <- createTopic(rt, "B")
          _ <- createPost(rt, topicA, "in-slice")
          _ <- createPost(rt, topicB, "other-slice")
          frame <- wsSession(wsUri(baseUri)) { session =>
            val key: CoveringKey = CoveringKey.ByRef(postEntity, "topicId", topicA)
            session.send(Json.obj("subscribe" -> key.asJson).noSpaces) *> session.next
          }
          json <- IO.fromEither(parse(frame))
        yield
          val h = json.hcursor.downField("hydration")
          assert(h.succeeded, s"expected a hydration frame, got: $frame")
          assertEquals(h.downField("exhausted").as[Boolean], Right(false))
          val rows = h
            .downField("upserts")
            .downField("post")
            .focus
            .flatMap(_.asObject)
            .map(_.toMap)
            .getOrElse(Map.empty)
          val bodies = rows.values.flatMap(_.hcursor.get[String]("body").toOption).toSet
          assertEquals(bodies, Set("in-slice"), s"only topicA's posts hydrate: $frame")
      }
    yield ()

  test("subscribe Latest(n) answers the newest n and reports exhaustion correctly"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        for
          topicA <- createTopic(rt, "A")
          _ <- createPost(rt, topicA, "p1")
          _ <- IO.sleep(5.millis)
          _ <- createPost(rt, topicA, "p2")
          _ <- IO.sleep(5.millis)
          _ <- createPost(rt, topicA, "p3")
          frames <- wsSession(wsUri(baseUri)) { session =>
            for
              _ <- session.send(
                Json
                  .obj("subscribe" -> (CoveringKey.Latest(postEntity, 2): CoveringKey).asJson)
                  .noSpaces
              )
              f1 <- session.next
              _ <- session.send(
                Json
                  .obj("subscribe" -> (CoveringKey.Latest(postEntity, 10): CoveringKey).asJson)
                  .noSpaces
              )
              f2 <- session.next
            yield (f1, f2)
          }
          j1 <- IO.fromEither(parse(frames._1))
          j2 <- IO.fromEither(parse(frames._2))
        yield
          val h1 = j1.hcursor.downField("hydration")
          assertEquals(h1.downField("exhausted").as[Boolean], Right(false))
          val rows1 = h1.downField("upserts").downField("post").focus.flatMap(_.asObject)
          assertEquals(rows1.map(_.size), Some(2), s"window of 2: ${frames._1}")
          val h2 = j2.hcursor.downField("hydration")
          assertEquals(
            h2.downField("exhausted").as[Boolean],
            Right(true),
            s"window of 10 over 3 rows is exhausted: ${frames._2}"
          )
          val rows2 = h2.downField("upserts").downField("post").focus.flatMap(_.asObject)
          assertEquals(rows2.map(_.size), Some(3))
      }
    yield ()

  test("the server clamps hand-crafted oversized Latest windows"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        for
          topicA <- createTopic(rt, "A")
          _ <- createPost(rt, topicA, "p1")
          frame <- wsSession(wsUri(baseUri)) { session =>
            for
              // Bypasses the client-side clamp on purpose (raw frame).
              _ <- session.send(
                Json
                  .obj(
                    "subscribe" -> (CoveringKey
                      .Latest(postEntity, Int.MaxValue): CoveringKey).asJson
                  )
                  .noSpaces
              )
              frame <- session.next
            yield frame
          }
          json <- IO.fromEither(parse(frame))
        yield
          val covering =
            json.hcursor.downField("hydration").downField("covering").as[CoveringKey]
          assertEquals(
            covering,
            Right(CoveringKey.Latest(postEntity, CoveringKey.MaxLatestWindow)),
            s"the ack must carry the clamped window: $frame"
          )
      }
    yield ()

  test("legacy ByRef subscription deletes a row moved outside its slice and restores reentry"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        import marcel.test.frozenbrowser.ServerWebSocketFrame as OldServer
        for
          topicA <- createTopic(rt, "A")
          topicB <- createTopic(rt, "B")
          post <- createPost(rt, topicA, "covered")
          frames <- wsSession(wsUri(baseUri)) { session =>
            for
              _ <- session.send(
                Json
                  .obj(
                    "subscribe" -> (CoveringKey
                      .ByRef(postEntity, "topicId", topicA): CoveringKey).asJson
                  )
                  .noSpaces
              )
              initial <- session.next.flatMap(text => IO.fromEither(decode[OldServer](text)))
              _ <- rt.append(
                EventDraft.FieldUpdated(postEntity, post, Map("topicId" -> topicB.value.asJson))
              )
              exited <- session.next.flatMap(text => IO.fromEither(decode[OldServer](text)))
              _ <- rt.append(
                EventDraft.FieldUpdated(postEntity, post, Map("topicId" -> topicA.value.asJson))
              )
              entered <- session.next.flatMap(text => IO.fromEither(decode[OldServer](text)))
            yield (initial, exited, entered)
          }
        yield
          val OldServer.Hydration(initial) = frames._1: @unchecked
          val OldServer.CommitPatch(exited) = frames._2: @unchecked
          val OldServer.CommitPatch(entered) = frames._3: @unchecked
          assertEquals(initial.upserts(postEntity)(post)("body"), "covered".asJson)
          assertEquals(exited.upserts, Map.empty)
          assertEquals(exited.deletes, Map(postEntity -> Set(post)))
          assertEquals(entered.upserts(postEntity)(post)("topicId"), topicA.value.asJson)
          assertEquals(entered.upserts(postEntity)(post)("body"), "covered".asJson)
          assertEquals(entered.deletes, Map.empty)
      }
    yield ()

  test("filtered commits advance the client cursor before the next visible patch"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        for
          topicA <- createTopic(rt, "A")
          topicB <- createTopic(rt, "B")
          result <- wsSession(wsUri(baseUri)) { session =>
            val key: CoveringKey = CoveringKey.ByRef(postEntity, "topicId", topicA)
            for
              _ <- session.send(Json.obj("subscribe" -> key.asJson).noSpaces)
              _ <- session.next // hydration (empty slice)
              // A post outside the covered slice advances the event-log cursor without exposing
              // the row. The following visible patch must build on that announced cursor.
              _ <- createPost(rt, topicB, "uncovered")
              cursorFrame <- session.next
              _ <- createPost(rt, topicA, "covered")
              visibleFrame <- session.next
            yield (cursorFrame, visibleFrame)
          }
          cursorJson <- IO.fromEither(parse(result._1))
          visibleJson <- IO.fromEither(parse(result._2))
          cursorPatch <- IO.fromEither(cursorJson.hcursor.downField("patch").as[DbPatch])
          visiblePatch <- IO.fromEither(visibleJson.hcursor.downField("patch").as[DbPatch])
        yield
          assert(cursorPatch.isEmpty, s"the uncovered row must stay filtered: $cursorPatch")
          assertNotEquals(cursorPatch.baseCursor, cursorPatch.cursor)
          assertEquals(visiblePatch.baseCursor, cursorPatch.cursor)
          val rows = visiblePatch.upserts.getOrElse(postEntity, Map.empty)
          val bodies = rows.values.flatMap(_.get("body").flatMap(_.asString)).toSet
          assertEquals(
            bodies,
            Set("covered"),
            s"the uncovered post must be filtered and the covered one delivered: $result"
          )
      }
    yield ()

  test("a covered Latest window lets new rows of the entity flow live"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        for
          topicA <- createTopic(rt, "A")
          frame <- wsSession(wsUri(baseUri)) { session =>
            for
              _ <- session.send(
                Json
                  .obj("subscribe" -> (CoveringKey.Latest(postEntity, 5): CoveringKey).asJson)
                  .noSpaces
              )
              _ <- session.next // hydration
              _ <- createPost(rt, topicA, "fresh")
              frame <- session.next
            yield frame
          }
          json <- IO.fromEither(parse(frame))
        yield
          val rows = json.hcursor
            .downField("patch")
            .downField("upserts")
            .downField("post")
            .focus
            .flatMap(_.asObject)
          assert(rows.exists(_.nonEmpty), s"new row must flow for a covered Latest window: $frame")
      }
    yield ()

  test("a covered Latest window does NOT relay updates to rows below its cutoff"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        for
          topicA <- createTopic(rt, "A")
          oldPost <- createPost(rt, topicA, "ancient")
          _ <- IO.sleep(5.millis)
          _ <- createPost(rt, topicA, "p2")
          _ <- IO.sleep(5.millis)
          _ <- createPost(rt, topicA, "p3")
          frame <- wsSession(wsUri(baseUri)) { session =>
            for
              // Window of 2 covers p3+p2; "ancient" sits below the cutoff.
              _ <- session.send(
                Json
                  .obj("subscribe" -> (CoveringKey.Latest(postEntity, 2): CoveringKey).asJson)
                  .noSpaces
              )
              _ <- session.next // hydration
              // An update to history below the window must be stripped to a cursor-only frame...
              _ <- rt.append(
                EventDraft.FieldUpdated(postEntity, oldPost, Map("body" -> "edited".asJson))
              )
              cursorFrame <- session.next
              cursorJson <- IO.fromEither(parse(cursorFrame))
              cursorPatch <- IO.fromEither(cursorJson.hcursor.downField("patch").as[DbPatch])
              _ <- IO(assert(cursorPatch.isEmpty, s"below-window row leaked: $cursorPatch"))
              // ...then the in-window create follows from the announced cursor.
              _ <- createPost(rt, topicA, "p4")
              frame <- session.next
            yield frame
          }
          json <- IO.fromEither(parse(frame))
        yield
          val rows = json.hcursor
            .downField("patch")
            .downField("upserts")
            .downField("post")
            .focus
            .flatMap(_.asObject)
            .map(_.toMap)
            .getOrElse(Map.empty)
          val bodies = rows.values.flatMap(_.hcursor.get[String]("body").toOption).toSet
          assertEquals(
            bodies,
            Set("p4"),
            s"below-window update must be stripped; only the new in-window row flows: $frame"
          )
      }
    yield ()

  test("instant entities are unaffected by the partial filter"):
    for
      opts <- opts0
      _ <- withLiveApp(opts) { (rt, baseUri) =>
        for
          frame <- wsSession(wsUri(baseUri)) { session =>
            for
              // The subscribe/hydration round-trip is a readiness barrier: without it the append
              // can win the race against registration of the commit stream on a fresh socket.
              _ <- session.send(
                Json
                  .obj("subscribe" -> (CoveringKey.Latest(postEntity, 1): CoveringKey).asJson)
                  .noSpaces
              )
              _ <- session.next
              _ <- createTopic(rt, "T")
              frame <- session.next
            yield frame
          }
          json <- IO.fromEither(parse(frame))
        yield
          val rows = json.hcursor
            .downField("patch")
            .downField("upserts")
            .downField("topic")
            .focus
            .flatMap(_.asObject)
          assert(rows.exists(_.nonEmpty), s"instant entity patches flow with no coverage: $frame")
      }
    yield ()

  /** Resource-shaped so each test releases the runtime (log FileChannel, sidecar writer, job worker
    * fiber) on completion. Use as `stand().use { (rt, app) => ... }`.
    */
  private def stand(): Resource[IO, (Runtime[IO, Unit, Unit, Unit], org.http4s.HttpApp[IO])] =
    for
      opts <- Resource.eval(opts0)
      rt <- Runtime.create(opts)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("partial-spec-web-")))
      _ <- Resource.eval(IO.blocking {
        JFiles.writeString(webDir.resolve("index.html"), "<!doctype html><body>hi</body>")
      })
      ws <- Resource.eval(WebSocketBuilder2[IO])
      routes = MarcelServer
        .routes(
          rt,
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
      app = org.http4s.HttpApp[IO](request =>
        routes.orNotFound.run(
          AuthMiddleware.withSession(request, Session.Admitted(RefTo[User]("catch-up-reader")))
        )
      )
    yield (rt, app)

  private def getDb(app: org.http4s.HttpApp[IO], since: Option[String] = None): IO[Json] =
    import org.http4s.{Method, Request}
    val uri = Uri.unsafeFromString(since.fold("/__marcel/db")(c => s"/__marcel/db?since=$c"))
    app.run(Request[IO](Method.GET, uri)).flatMap { resp =>
      resp.bodyText.compile.string.flatMap(s => IO.fromEither(parse(s)))
    }

  private def withLiveApp[A](
      opts: RuntimeOptions[Unit, Unit, Unit]
  )(f: (Runtime[IO, ?, ?, ?], Uri) => IO[A]): IO[A] =
    (for
      runtime <- Runtime.create(opts)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("partial-spec-live-web-")))
      server <- EmberServerBuilder
        .default[IO]
        .withHost(ipv4"127.0.0.1")
        .withPort(port"0")
        .withHttpWebSocketApp(ws =>
          MarcelServer
            .routes(
              runtime,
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
        )
        .build
      result <- Resource.eval(f(runtime, server.baseUri))
    yield result).use(IO.pure)

  private def wsUri(baseUri: Uri): java.net.URI =
    java.net.URI.create(
      s"ws://127.0.0.1:${baseUri.authority.flatMap(_.port).get}/__marcel/ws/commits"
    )

  /** Bidirectional WS test session: `send` pushes a text frame, `next` awaits the next received
    * text frame (3s timeout).
    */
  private trait WsSession:
    def send(text: String): IO[Unit]
    def next: IO[String]

  private def wsSession[A](uri: java.net.URI)(f: WsSession => IO[A]): IO[A] =
    Dispatcher.parallel[IO].use { dispatcher =>
      Queue.unbounded[IO, String].flatMap { received =>
        Deferred[IO, Throwable].flatMap { errored =>
          val listener = new JdkWebSocket.Listener:
            private val buf = new StringBuilder
            override def onOpen(webSocket: JdkWebSocket): Unit =
              webSocket.request(1)
            override def onText(
                webSocket: JdkWebSocket,
                data: CharSequence,
                last: Boolean
            ): CompletionStage[?] =
              buf.append(data)
              if last then
                val text = buf.result()
                buf.clear()
                dispatcher.unsafeRunAndForget(received.offer(text))
              webSocket.request(1)
              CompletableFuture.completedFuture(())
            override def onError(webSocket: JdkWebSocket, error: Throwable): Unit =
              dispatcher.unsafeRunAndForget(errored.complete(error))

          for
            ws <- IO.fromCompletableFuture(
              IO(HttpClient.newHttpClient().newWebSocketBuilder().buildAsync(uri, listener))
            )
            session = new WsSession:
              def send(text: String): IO[Unit] =
                IO.fromCompletableFuture(IO(ws.sendText(text, true))).void
              def next: IO[String] =
                // Generous: this awaits a server RESPONSE frame (request/response, no race). The
                // suite munitIOTimeout (20s) is the real hang backstop; a tight inner deadline only
                // flaked under CI load. "No frame" cases here are proven by the NEXT real frame's
                // content (ordering), never by a timeout, so a generous value is safe everywhere.
                received.take.timeout(15.seconds)
            result <- f(session).guarantee(
              IO.fromCompletableFuture(IO(ws.sendClose(JdkWebSocket.NORMAL_CLOSURE, "done")))
                .void
                .handleError(_ => ())
            )
          yield result
        }
      }
    }
