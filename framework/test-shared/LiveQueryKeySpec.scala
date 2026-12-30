package marcel.test

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.sync.*
import munit.FunSuite

object LiveQueryKeyFixture:
  final case class ShelfArgs(day: String, shelf: Int) derives MarcelCodec

  object ShelfStock extends LiveQuerySpec[Any, Any, ShelfArgs, User, List[Int]]:
    val access = AccessRule.authenticated[Any, ShelfArgs]

  object RenamedStock extends LiveQuerySpec[Any, Any, ShelfArgs, Unit, Int]:
    override def name: QueryName = QueryName("stock_total")
    val access = AccessRule.public[Any, ShelfArgs]

class LiveQueryKeySpec extends FunSuite:
  import LiveQueryKeyFixture.*

  private val args = ShelfArgs("2026-01-02", 3)
  private val shelfKey = ShelfStock.key(args)
  private val totalKey = RenamedStock.key(args)
  private val position = PublishedPosition("runtime", PublishedRevision.zero.next)

  test("a spec is named after its object unless it overrides the name"):
    assertEquals(ShelfStock.name, QueryName("ShelfStock"))
    assertEquals(RenamedStock.name, QueryName("stock_total"))

  test("a spec object's wire name drops the object suffix"):
    assertEquals(SpecName.of(ShelfStock), "ShelfStock")
    assertEquals(SpecName.of(RenamedStock), "RenamedStock")

  test("canonical text sorts object keys at every depth and keeps array order"):
    val json = Json.obj(
      "b" -> Json.arr(Json.fromInt(2), Json.fromInt(1)),
      "a" -> Json.obj("z" -> Json.Null, "y" -> Json.fromString("text"))
    )
    assertEquals(
      AsyncPayloadFingerprint.canonicalText(json),
      """{"a":{"y":"text","z":null},"b":[2,1]}"""
    )

  test("the same arguments in another field order are the same key"):
    val reordered =
      Json.obj("shelf" -> Json.fromInt(3), "day" -> Json.fromString("2026-01-02"))
    assertEquals(shelfKey.name, QueryName("ShelfStock"))
    assertEquals(shelfKey.argsText, """{"day":"2026-01-02","shelf":3}""")
    assertEquals(LiveQueryKey.of(QueryName("ShelfStock"), reordered), shelfKey)
    assertNotEquals(ShelfStock.key(ShelfArgs("2026-01-02", 4)), shelfKey)
    assertNotEquals(totalKey, shelfKey)

  test("a key keeps the arguments it was built or decoded from"):
    val reordered =
      Json.obj("shelf" -> Json.fromInt(3), "day" -> Json.fromString("2026-01-02"))
    assertEquals(LiveQueryKey.of(QueryName("ShelfStock"), reordered).args, reordered)
    assertEquals(
      decode[LiveQueryKey](
        """{"name":"ShelfStock","argsText":"{\"shelf\":3,\"day\":\"2026-01-02\"}"}"""
      ).map(_.args),
      Right(reordered)
    )

  test("a key decodes to its canonical form and refuses arguments that are not JSON"):
    assertEquals(
      shelfKey.asJson.noSpaces,
      """{"name":"ShelfStock","argsText":"{\"day\":\"2026-01-02\",\"shelf\":3}"}"""
    )
    assertEquals(decode[LiveQueryKey](shelfKey.asJson.noSpaces), Right(shelfKey))
    assertEquals(
      decode[LiveQueryKey](
        """{"name":"ShelfStock","argsText":"{ \"shelf\": 3, \"day\": \"2026-01-02\" }"}"""
      ),
      Right(shelfKey)
    )
    assert(decode[LiveQueryKey]("""{"name":"ShelfStock","argsText":"{"}""").isLeft)

  test("keys order by name, then by arguments"):
    val later = ShelfStock.key(ShelfArgs("2026-01-03", 1))
    assertEquals(List(totalKey, later, shelfKey).sorted, List(shelfKey, later, totalKey))

  test("live results round-trip as entries sorted by key"):
    val results = LiveQueryResults(
      Map(
        totalKey -> LiveQueryOutcome.Failure(LiveQueryFailure.Denied),
        shelfKey -> LiveQueryOutcome.Ready(List(1, 2).asJson)
      )
    )
    val encoded = results.asJson
    assertEquals(
      encoded.asArray.map(_.map(_.hcursor.get[LiveQueryKey]("key"))),
      Some(Vector(Right(shelfKey), Right(totalKey)))
    )
    assertEquals(decode[LiveQueryResults](encoded.noSpaces), Right(results))
    assertEquals(LiveQueryResults.empty.asJson.noSpaces, "[]")

  test("watch and unwatch frames and a request's watched keys round-trip"):
    val frames: List[SyncClientFrame] = List(
      SyncClientFrame.Watch(shelfKey),
      SyncClientFrame.Unwatch(shelfKey),
      SyncClientFrame.Bootstrap(SyncBootstrapRequest(Set.empty, None, Set(shelfKey, totalKey)))
    )
    frames.foreach(frame =>
      assertEquals(decode[SyncClientFrame](frame.asJson.noSpaces), Right(frame))
    )

  test("a bootstrap request decodes only with its watched keys"):
    assertEquals(
      decode[SyncBootstrapRequest]("""{"covers":[],"cache":null,"watchedKeys":[]}"""),
      Right(SyncBootstrapRequest(Set.empty, None, Set.empty))
    )
    assert(decode[SyncBootstrapRequest]("""{"covers":[],"cache":null}""").isLeft)

  test("a key is read with arguments up to the level limit and refused beyond it"):
    def keyNested(levels: Int): LiveQueryKey =
      LiveQueryKey.of(
        ShelfStock.name,
        (1 until levels).foldLeft(Json.obj())((inner, _) => Json.obj("day" -> inner))
      )
    def watch(key: LiveQueryKey): SyncClientFrame = SyncClientFrame.Watch(key)
    def request(key: LiveQueryKey): SyncBootstrapRequest =
      SyncBootstrapRequest(Set.empty, None, Set(key))

    val deepest = keyNested(RequestJson.MaxLevels)
    val tooDeep = keyNested(RequestJson.MaxLevels + 1)
    assertEquals(decode[SyncClientFrame](watch(deepest).asJson.noSpaces), Right(watch(deepest)))
    assertEquals(
      decode[SyncBootstrapRequest](request(deepest).asJson.noSpaces),
      Right(request(deepest))
    )
    assert(decode[SyncClientFrame](watch(tooDeep).asJson.noSpaces).isLeft)
    assert(decode[SyncBootstrapRequest](request(tooDeep).asJson.noSpaces).isLeft)

  test("a bootstrap request is a cover request plus the watched keys"):
    val cover = SyncCoverRequest(Set(CoveringKey.Row(EntityName("note"), Ref("a"))))
    assertEquals(
      SyncBootstrapRequest(cover, Set(shelfKey)),
      SyncBootstrapRequest(cover.covers, None, Set(shelfKey))
    )

  test("a command response snapshot carries no live results on the wire"):
    val held = HeldSnapshot(
      position,
      EventId("cursor"),
      Map.empty,
      AuthorizedViewer.Anonymous(false),
      CoverState.empty
    )
    val encoded = (AuthorizedUpdate.Snapshot(held): AuthorizedUpdate[Boolean]).asJson
    assertEquals(
      encoded.hcursor.downField("Snapshot").downField("value").keys.map(_.toSet),
      Some(Set("position", "cursor", "rows", "viewer", "covers"))
    )
    assertEquals(
      decode[AuthorizedUpdate[Boolean]](encoded.noSpaces),
      Right(AuthorizedUpdate.Snapshot(held))
    )

  test("a snapshot and a delta carry live results on the wire"):
    val results = LiveQueryResults(
      Map(shelfKey -> LiveQueryOutcome.Failure(LiveQueryFailure.Failed))
    )
    val snapshot = AuthorizedSnapshot(
      position,
      EventId("cursor"),
      Map.empty,
      AuthorizedViewer.Anonymous(false),
      CoverState.empty,
      results,
      Nil
    )
    val delta = AuthorizedDelta(
      position,
      position,
      DbPatch.empty(EventId("cursor")),
      AuthorizedViewer.Anonymous(false),
      CoverState.empty,
      results,
      Nil
    )
    assertEquals(decode[AuthorizedSnapshot[Boolean]](snapshot.asJson.noSpaces), Right(snapshot))
    assertEquals(decode[AuthorizedDelta[Boolean]](delta.asJson.noSpaces), Right(delta))
