package marcel.test

import java.time.Instant

import io.circe.{Decoder, Encoder, Json}
import marcel.core.*
import marcel.policy.*
import marcel.read.*
import marcel.write.*
import munit.FunSuite

// The cache keys on the inner map's identity; writes must replace that map.
class QueriesDecodeCacheSpec extends FunSuite:

  final case class Item(name: String)

  private var decodeCalls = 0

  private given Encoder[Item] = Encoder.instance(i => Json.obj("name" -> Json.fromString(i.name)))
  private given Decoder[Item] = Decoder.instance { c =>
    decodeCalls += 1
    c.get[String]("name").map(Item.apply)
  }

  private val itemDef: EntityDef[Item] = EntityDef[Item](EntityName("item"), Map.empty)
  private val otherDef: EntityDef[Item] = EntityDef[Item](EntityName("other"), Map.empty)

  private def itemInst(name: String): EntityInstance = Map("name" -> Json.fromString(name))

  test("map decoding preserves the structured Circe failure") {
    val decoded = Map("name" -> Json.fromInt(123)).as[Item]

    assert(decoded.left.exists(_.cause.history.nonEmpty))
    assert(decoded.left.exists(_.toString.contains(".name")))
  }

  private def baseDb(names: String*): RawDb =
    Map(
      EntityName("item") ->
        names.zipWithIndex.map { case (n, i) => Ref(s"i$i") -> itemInst(n) }.toMap
    )

  private val defs: Map[EntityName, EntityDef[?]] = Map(EntityName("item") -> itemDef)

  private var seq = 0
  private def env(): EventEnvelope =
    seq += 1
    EventEnvelope(EventId(s"e$seq"), Instant.EPOCH, TxnId("txn"), None)

  private def createdEvent(ref: String, name: String): Event =
    Event.EntityCreated(env(), EntityName("item"), Ref(ref), itemInst(name), Version(1))

  private def stateOf(events: Event*): RawDb =
    events.foldLeft(Map.empty: RawDb)(Projection.applyEvent(_, _, defs))

  override def beforeEach(context: BeforeEach): Unit =
    decodeCalls = 0
    DecodedAllCache.clear()

  test("memo hit: repeated all() on the same RawDb decodes once and returns the cached instance") {
    val db = baseDb("Alice", "Bob", "Carol")
    val r1 = db.all(itemDef)
    val r2 = db.all(itemDef)
    assertEquals(decodeCalls, 3)
    assert(r1 eq r2, "second call should be served from cache, not recomputed")
  }

  test("missing entity: Nil without decoding, and without polluting the cache") {
    val db = baseDb("Alice")
    assertEquals(db.all(otherDef), Nil)
    assertEquals(decodeCalls, 0)
  }

  test("invalidation: a write to the entity changes identity — old snapshot keeps its own data") {
    val db1 = baseDb("Alice", "Bob")
    val r1 = db1.all(itemDef)
    assertEquals(decodeCalls, 2)
    assertEquals(r1.map(_.value.name).toSet, Set("Alice", "Bob"))

    // Simulate a commit touching this entity: a NEW inner map (as `Projection`/`DbPatch` always
    // produce), not a mutation of db1's map.
    val db2 = db1.updated(
      EntityName("item"),
      db1(EntityName("item")).updated(Ref("i2"), itemInst("Carol"))
    )
    val r2 = db2.all(itemDef)
    assertEquals(decodeCalls, 5, "new snapshot is a cache miss — recomputes all 3 rows")
    assertEquals(r2.map(_.value.name).toSet, Set("Alice", "Bob", "Carol"))

    // The OLD snapshot, queried again, is still a hit — and still serves the OLD content. There
    // is no way to observe db2's write through db1.
    val r1Again = db1.all(itemDef)
    assertEquals(decodeCalls, 5, "old snapshot is still cached, no recompute")
    assertEquals(r1Again.map(_.value.name).toSet, Set("Alice", "Bob"))
  }

  test("cross-entity retention: writing to a different entity doesn't evict this entity's cache") {
    val db1 = baseDb("Alice", "Bob")
    val _ = db1.all(itemDef)
    assertEquals(decodeCalls, 2)

    // A commit that only touches "other": the outer map changes, but "item"'s inner map keeps its
    // reference — exactly what `Projection.applyEvent` does for entities the event doesn't touch.
    val db2 = db1.updated(EntityName("other"), Map(Ref("o1") -> itemInst("X")))
    assert(
      db2(EntityName("item")) eq db1(EntityName("item")),
      "unrelated write must not touch item's map"
    )

    val _ = db2.all(itemDef)
    assertEquals(decodeCalls, 2, "item's decode is still cached; the write only touched 'other'")
  }

  test("ring is bounded: older snapshots eventually get evicted and must recompute") {
    val snapshots = (0 until DecodedAllCache.MaxEntriesPerEntity + 2).map { n =>
      baseDb((0 to n).map(i => s"P$i")*)
    }
    // Warm each snapshot's slot in turn, oldest first.
    val _ = snapshots.map(_.all(itemDef))
    val callsAfterWarm = decodeCalls

    // With more distinct snapshots than the ring holds, the oldest one must have been evicted.
    val _ = snapshots.head.all(itemDef)
    assert(decodeCalls > callsAfterWarm, "oldest snapshot was evicted and had to recompute")
  }

  test("invalidation via the real Projection.applyEvent path (not a hand-rolled `.updated`)") {
    val afterTwo = stateOf(createdEvent("i0", "Alice"), createdEvent("i1", "Bob"))
    val r1 = afterTwo.all(itemDef)
    assertEquals(decodeCalls, 2)
    assertEquals(r1.map(_.value.name).toSet, Set("Alice", "Bob"))

    val afterThree = Projection.applyEvent(afterTwo, createdEvent("i2", "Carol"), defs)
    val r2 = afterThree.all(itemDef)
    assertEquals(decodeCalls, 5, "a real projected write is a cache miss like any other")
    assertEquals(r2.map(_.value.name).toSet, Set("Alice", "Bob", "Carol"))

    // `afterTwo` is untouched by that event — `Projection.applyEvent` produced a new inner map for
    // `afterThree` without mutating `afterTwo`'s. Re-querying it must still be a hit.
    val r1Again = afterTwo.all(itemDef)
    assertEquals(decodeCalls, 5, "the snapshot from before the write is still cached")
    assertEquals(r1Again.map(_.value.name).toSet, Set("Alice", "Bob"))
  }

  test("DbPatch.applyTo: an empty patch preserves identity (hit); a real upsert is a miss") {
    val db1 = baseDb("Alice", "Bob")
    val r1 = db1.all(itemDef)
    assertEquals(decodeCalls, 2)

    val db1Same = DbPatch.applyTo(db1, DbPatch.empty(EventId("c1")))
    assert(
      db1Same(EntityName("item")) eq db1(EntityName("item")),
      "empty patch must not touch the map"
    )
    val r1Same = db1Same.all(itemDef)
    assertEquals(decodeCalls, 2, "empty patch -> still a hit")
    assert(r1Same eq r1)

    val upsertPatch = DbPatch(
      baseCursor = EventId("c1"),
      cursor = EventId("c2"),
      upserts = Map(EntityName("item") -> Map(Ref("i2") -> itemInst("Carol"))),
      deletes = Map.empty
    )
    val db2 = DbPatch.applyTo(db1, upsertPatch)
    val r2 = db2.all(itemDef)
    assertEquals(decodeCalls, 5, "a real upsert patch is a miss and recomputes all 3 rows")
    assertEquals(r2.map(_.value.name).toSet, Set("Alice", "Bob", "Carol"))
  }

  test("decode failure: the bad row is dropped, and the (filtered) result is still cached") {
    val db: RawDb = Map(
      EntityName("item") -> Map(
        Ref("good") -> itemInst("Alice"),
        Ref("bad") -> Map("name" -> Json.fromInt(123)) // wrong type -> Decoder[Item] fails on it
      )
    )
    val r1 = db.all(itemDef)
    assertEquals(r1.map(_.value.name), List("Alice"), "the failing row is filtered out")
    assertEquals(decodeCalls, 2, "both rows were attempted once")

    val r2 = db.all(itemDef)
    assertEquals(decodeCalls, 2, "second call is a cache hit — the failing row isn't retried")
    assert(r2 eq r1)
  }
