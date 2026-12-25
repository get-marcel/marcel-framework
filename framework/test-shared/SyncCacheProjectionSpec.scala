package marcel.test

import java.time.Instant

import io.circe.parser.decode
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.sync.*
import marcel.values.*
import munit.FunSuite

class SyncCacheProjectionSpec extends FunSuite:
  private val note = EntityName("note")
  private val pulse = EntityName("pulse")
  private val row = Ref("row")
  private val noteCover: CoveringKey.Row = CoveringKey.Row(note, row)
  private val pulseCover: CoveringKey.Latest = CoveringKey.Latest(pulse, 5)
  private val position = PublishedPosition("runtime", PublishedRevision.zero.next)
  private val user =
    User(
      RefTo[User]("user"),
      Instant.EPOCH,
      Instant.EPOCH,
      Email.unsafe("ada@example.com"),
      true,
      PermissionScopes.empty
    )
  private val snapshot = HeldSnapshot(
    position,
    EventId("cursor"),
    Map(note -> Map(row -> Map("title" -> "saved".asJson))),
    AuthorizedViewer.Anonymous(false),
    CoverState(Set(noteCover))
  )
  private val identity = SyncIdentity.of(None)
  private val schema = SyncSchemaHash("schema")
  private val record = SyncCacheRecordV2(2, identity, schema, snapshot, CachedPrincipal.Anonymous)

  // Keep this prior-format codec fixed when production cache records change.
  private case class FrozenV1(
      v: Int,
      identity: String,
      schemaHash: String,
      cursor: EventId,
      db: RawDb,
      covers: Option[CoverState]
  ) derives MarcelCodec
  private val frozenV1 =
    """{"v":1,"identity":"anon","schemaHash":"schema","cursor":"cursor","db":{},"covers":{"keys":[],"latestExhausted":[]}}"""

  test("typed context survives the v2 round trip while the frozen actual v1 writer is a miss"):
    assertEquals(decode[SyncCacheRecordV2[Boolean]](record.asJson.noSpaces), Right(record))
    assertEquals(
      FrozenV1(
        1,
        "anon",
        "schema",
        EventId("cursor"),
        Map.empty,
        Some(CoverState.empty)
      ).asJson.noSpaces,
      frozenV1
    )
    assertEquals(decode[FrozenV1](frozenV1).map(_.v), Right(1))
    assert(decode[SyncCacheRecordV2[Boolean]](frozenV1).isLeft)
    assert(
      decode[SyncCacheRecordV2[Boolean]](
        record.asJson.mapObject(_.remove("snapshot")).noSpaces
      ).isLeft
    )

  // Frozen fixture of the v2 cache record format.
  private val frozenBaseRecord =
    """{"v":2,"identity":"anon","schemaHash":"schema","snapshot":{"position":{"incarnation":"runtime","revision":"1"},"cursor":"cursor","rows":{"note":{"row":{"title":"saved"}}},"viewer":{"Anonymous":{"context":false}},"covers":{"keys":[{"Row":{"entity":"note","ref":"row"}}],"latestExhausted":[]}},"principal":{"Anonymous":{}}}"""

  test("a record written before live queries decodes and writes back unchanged"):
    assertEquals(decode[SyncCacheRecordV2[Boolean]](frozenBaseRecord), Right(record))
    assertEquals(record.asJson.noSpaces, frozenBaseRecord)

  test("validation rejects format, identity, schema and inconsistent cached principal"):
    import SyncCacheProjection.{Miss, validate}
    assertEquals(validate(record, identity, schema), Right(record))
    assertEquals(validate(record.copy(v = 1), identity, schema), Left(Miss.Format))
    assertEquals(validate(record, SyncIdentity("other-user"), schema), Left(Miss.Identity))
    assertEquals(validate(record, identity, SyncSchemaHash("other-schema")), Left(Miss.Schema))
    assertEquals(
      validate(record.copy(principal = CachedPrincipal.Admitted(user.id)), identity, schema),
      Left(Miss.Principal)
    )
    assertEquals(
      SyncCacheProjection.principal(AuthorizedViewer.Admitted(user, ())),
      CachedPrincipal.Admitted(user.id)
    )
    assertEquals(
      SyncCacheProjection.principal(AuthorizedViewer.Anonymous(())),
      CachedPrincipal.Anonymous
    )

  test("persistence strips live rows and their covers while preserving the whole durable view"):
    val live = snapshot.copy(
      rows = snapshot.rows.updated(pulse, Map(row -> Map("title" -> "online".asJson))),
      covers = CoverState(Set(noteCover, pulseCover), Set(pulse))
    )
    val durable = SyncCacheProjection.durable(live, Set(pulse))
    assertEquals(durable, snapshot)
    assertEquals(
      SyncCacheProjection.offer(record),
      CacheOffer(position, identity, schema, CachedPrincipal.Anonymous, snapshot.covers)
    )

  test("reuse installs the live results the server sent beside the cached rows"):
    val key = LiveQueryKey.of(QueryName("stock"), Map("shelf" -> 3).asJson)
    val results = LiveQueryResults(Map(key -> LiveQueryOutcome.Ready(7.asJson)))
    val reuse: SyncBootstrap.ReuseCache[Boolean] = SyncBootstrap.ReuseCache(
      position,
      EventId("cursor"),
      AuthorizedViewer.Anonymous(false),
      snapshot.covers,
      Map.empty,
      results,
      Nil
    )
    assertEquals(
      SyncCacheProjection.reuse(reuse, record, Set.empty),
      Right(
        AuthorizedSnapshot(
          snapshot.position,
          snapshot.cursor,
          snapshot.rows,
          snapshot.viewer,
          snapshot.covers,
          results,
          Nil
        )
      )
    )

  test("exact reuse adds fresh live replacement, current context and live covering"):
    val fresh = Map(pulse -> Map(row -> Map("title" -> "fresh".asJson)))
    val reuse: SyncBootstrap.ReuseCache[Boolean] = SyncBootstrap.ReuseCache(
      position,
      EventId("cursor"),
      AuthorizedViewer.Anonymous(true),
      CoverState(Set(noteCover, pulseCover), Set(pulse)),
      fresh,
      LiveQueryResults.empty,
      Nil
    )
    val resolved = SyncCacheProjection.reuse(reuse, record, Set(pulse))
    assertEquals(resolved.map(_.rows), Right(snapshot.rows ++ fresh))
    assertEquals(resolved.map(_.viewer.authContext), Right(true))
    assertEquals(resolved.map(_.covers), Right(reuse.covers))
    assertEquals(resolved.map(_.position), Right(position))
    assertEquals(
      SyncCacheProjection
        .reuse(reuse.copy(position = position.copy(incarnation = "restarted")), record, Set(pulse)),
      Left(SyncCacheProjection.Miss.Position)
    )
    assertEquals(
      SyncCacheProjection.reuse(reuse.copy(covers = CoverState.empty), record, Set(pulse)),
      Left(SyncCacheProjection.Miss.Coverage)
    )
    assertEquals(
      SyncCacheProjection
        .reuse(reuse.copy(viewer = AuthorizedViewer.Admitted(user, true)), record, Set(pulse)),
      Left(SyncCacheProjection.Miss.Principal)
    )

  test("only the anonymous identity and anonymous viewer can paint historical public rows"):
    assertEquals(SyncCacheProjection.anonymousPaint(record), Some(snapshot))
    assertEquals(
      SyncCacheProjection.anonymousPaint(record.copy(identity = SyncIdentity("credential-hint"))),
      None
    )
    val admitted = record.copy(
      snapshot = snapshot.copy(viewer = AuthorizedViewer.Admitted(user, true)),
      principal = CachedPrincipal.Admitted(user.id)
    )
    assertEquals(SyncCacheProjection.anonymousPaint(admitted), None)
