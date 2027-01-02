package marcel.test

import java.time.Instant

import io.circe.parser.decode
import io.circe.Json
import io.circe.syntax.*
import marcel.codec.ArgsSignature
import marcel.core.{EntityName, EventId, RefTo}
import marcel.entity.User
import marcel.policy.{DbPatch, PermissionScopes}
import marcel.read.CoveringKey
import marcel.values.Email
import marcel.transport.*
import marcel.sync.{SyncCommandRequest, SyncCoverRequest}
import munit.FunSuite

class TransportCodecSpec extends FunSuite:

  private val cursor = EventId("event-1")
  private val emptyPatch = DbPatch.empty(cursor)
  private val latestTasks = CoveringKey.Latest(EntityName("task"), 5)

  test("query request and response codecs preserve their literal envelopes"):
    assertEquals(
      decode[QueryRequest]("""{"args":{}}"""),
      Right(QueryRequest(Json.obj()))
    )
    assert(decode[QueryRequest]("{}").isLeft)
    assertEquals(
      QueryRequest(Json.obj("term" -> "open".asJson)).asJson.noSpaces,
      """{"args":{"term":"open"}}"""
    )
    assertEquals(
      QueryResponse(List("a", "b")).asJson.noSpaces,
      """{"result":["a","b"]}"""
    )
    assertEquals(
      decode[QueryResponse[Int]]("""{"result":42}""").map(_.result),
      Right(42)
    )
    assert(decode[QueryResponse[Int]]("{}").isLeft)

  test("auth response codec preserves the user and typed context fields"):
    val user = User(
      id = RefTo[User]("user-1"),
      createdAt = Instant.ofEpochMilli(1L),
      updatedAt = Instant.ofEpochMilli(2L),
      email = Email.unsafe("member@example.com"),
      isActive = true,
      scopes = PermissionScopes.empty
    )
    val encoded = AuthMeResponse(user, List("salon-1")).asJson.noSpaces
    assertEquals(
      encoded,
      """{"user":{"id":"user-1","createdAt":1,"updatedAt":2,"email":"member@example.com","isActive":true,"scopes":{"values":[]}},"authContext":["salon-1"]}"""
    )
    assertEquals(
      decode[AuthMeResponse[List[String]]](encoded),
      Right(AuthMeResponse(user, List("salon-1")))
    )

  test("db sync accepts the older snapshot shape without isSnapshot"):
    assertEquals(
      decode[DbSyncResponse]("""{"db":{},"cursor":"event-1"}"""),
      Right(DbSyncResponse.Snapshot(Map.empty, EventId("event-1")))
    )

  test("db sync writes and reads the current snapshot and delta shapes"):
    val snapshot = DbSyncResponse.Snapshot(Map.empty, cursor)
    assertEquals(
      snapshot.asJson.noSpaces,
      """{"db":{},"cursor":"event-1","isSnapshot":true}"""
    )
    assertEquals(decode[DbSyncResponse](snapshot.asJson.noSpaces), Right(snapshot))

    val delta = DbSyncResponse.Delta(emptyPatch)
    assertEquals(
      delta.asJson.noSpaces,
      """{"patch":{"baseCursor":"event-1","cursor":"event-1","upserts":{},"deletes":{},"clientReqIds":[]},"isSnapshot":false}"""
    )
    assertEquals(decode[DbSyncResponse](delta.asJson.noSpaces), Right(delta))

  test("db sync rejects a malformed isSnapshot instead of treating it as absent"):
    assert(decode[DbSyncResponse]("""{"db":{},"cursor":"event-1","isSnapshot":"yes"}""").isLeft)
    assert(decode[DbSyncResponse]("""{"db":{},"cursor":"event-1","isSnapshot":null}""").isLeft)

  test("client websocket presence leave accepts only true"):
    assertEquals(
      decode[ClientWebSocketFrame]("""{"presenceLeave":true}"""),
      Right(ClientWebSocketFrame.PresenceLeave)
    )
    assert(decode[ClientWebSocketFrame]("""{"presenceLeave":false}""").isLeft)

  test("client websocket codecs preserve every literal frame shape"):
    val ping = ClientWebSocketFrame.Ping
    val subscribe = ClientWebSocketFrame.Subscribe(latestTasks)
    val announce = ClientWebSocketFrame.PresenceAnnounce("presence-secret")
    assertEquals(ping.asJson.noSpaces, """{"ping":true}""")
    assertEquals(decode[ClientWebSocketFrame](ping.asJson.noSpaces), Right(ping))
    assertEquals(
      subscribe.asJson.noSpaces,
      """{"subscribe":{"Latest":{"entity":"task","n":5}}}"""
    )
    assertEquals(decode[ClientWebSocketFrame](subscribe.asJson.noSpaces), Right(subscribe))
    assertEquals(announce.asJson.noSpaces, """{"presence":"presence-secret"}""")
    assertEquals(decode[ClientWebSocketFrame](announce.asJson.noSpaces), Right(announce))
    assertEquals(
      ClientWebSocketFrame.PresenceLeave.asJson.noSpaces,
      """{"presenceLeave":true}"""
    )

  test("server websocket codecs preserve every literal frame shape"):
    val pong = ServerWebSocketFrame.Pong
    val patch = ServerWebSocketFrame.CommitPatch(emptyPatch)
    val hydration = ServerWebSocketFrame.Hydration(
      HydrationFrame(latestTasks, exhausted = false, upserts = Map.empty)
    )
    val snapshot = ServerWebSocketFrame.PresenceSnapshot(PresenceSnapshotFrame(Set("ana")))
    val delta = ServerWebSocketFrame.PresenceDelta(
      PresenceDeltaFrame("ana", connected = true)
    )
    val rejected = ServerWebSocketFrame.PresenceRejected

    val fixtures = List(
      pong -> """{"pong":true}""",
      patch ->
        """{"patch":{"baseCursor":"event-1","cursor":"event-1","upserts":{},"deletes":{},"clientReqIds":[]}}""",
      hydration ->
        """{"hydration":{"covering":{"Latest":{"entity":"task","n":5}},"exhausted":false,"upserts":{}}}""",
      snapshot -> """{"presence":{"online":["ana"]}}""",
      delta -> """{"presence":{"subject":"ana","connected":true}}""",
      rejected -> """{"presence":{"rejected":true}}"""
    )

    fixtures.foreach { (frame, literal) =>
      assertEquals(frame.asJson.noSpaces, literal)
      assertEquals(decode[ServerWebSocketFrame](literal), Right(frame))
    }

  test("server websocket presence rejection preserves the legacy flag handling"):
    assertEquals(
      decode[ServerWebSocketFrame]("""{"presence":{"rejected":true}}"""),
      Right(ServerWebSocketFrame.PresenceRejected)
    )
    assertEquals(
      decode[ServerWebSocketFrame]("""{"presence":{"rejected":false}}"""),
      Right(ServerWebSocketFrame.PresenceRejected)
    )

  test("a malformed higher-priority presence frame cannot fall through to a valid patch"):
    val frame = Json.obj(
      "presence" -> Json.obj("online" -> Json.fromString("not-a-list")),
      "patch" -> DbPatch.empty(EventId("event-1")).asJson
    )
    assert(frame.as[ServerWebSocketFrame].isLeft)
    assert(decode[ServerWebSocketFrame]("""{"presence":null,"patch":{}}""").isLeft)
    assert(decode[ServerWebSocketFrame]("""{"hydration":null,"patch":{}}""").isLeft)
    assert(decode[ServerWebSocketFrame]("""{"presence":{"online":null}}""").isLeft)

  test("positioned command request keeps covers in a typed body"):
    val request = SyncCommandRequest(
      CommandRequest(
        Json.obj("title" -> "created".asJson),
        clientReqId = "create",
        signature = Some(ArgsSignature("args-v1:1"))
      ),
      SyncCoverRequest(Set(latestTasks))
    )
    val literal =
      """{"command":{"args":{"title":"created"},"causation":null,"clientReqId":"create","signature":"args-v1:1","seen":null},"bootstrap":{"covers":[{"Latest":{"entity":"task","n":5}}],"cache":null}}"""
    assertEquals(request.asJson.noSpaces, literal)
    assertEquals(decode[SyncCommandRequest](literal), Right(request))

  test("a command request from a page older than signatures still reads"):
    assertEquals(
      decode[CommandRequest]("""{"args":{},"causation":null,"clientReqId":"create"}"""),
      Right(CommandRequest(Json.obj(), clientReqId = "create"))
    )
