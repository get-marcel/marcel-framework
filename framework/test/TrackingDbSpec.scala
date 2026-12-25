package marcel.test

import io.circe.Json
import marcel.core.*
import marcel.read.*
import marcel.runtime.*
import munit.FunSuite

/** Unit coverage for [[TrackingDb]] — the read-set tracker behind the optimistic command path. The
  * conflict check's soundness rests on three properties verified here: per-key lookups (hits AND
  * misses) land in the read set, whole-db accessors conservatively mark everything read, and
  * untouched entities stay out of the set.
  */
class TrackingDbSpec extends FunSuite:

  private val members = EntityName("member")
  private val posts = EntityName("post")
  private val absent = EntityName("ghost")

  private def row(name: String): EntityInstance = Map("name" -> Json.fromString(name))

  private val sample: RawDb = Map(
    members -> Map(Ref("m1") -> row("alice")),
    posts -> Map(Ref("p1") -> row("hello"))
  )

  test("get records the key and returns the underlying value") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    assertEquals(tracking.rawDb.get(members), sample.get(members))
    assertEquals(tracking.readSet, Set(members))
    assert(!tracking.sawWholeDb)
  }

  test("misses are recorded too — reading an absent entity is a read") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    assertEquals(tracking.rawDb.get(absent), None)
    assertEquals(tracking.rawDb.getOrElse(absent, Map.empty), Map.empty[Ref, EntityInstance])
    assertEquals(tracking.readSet, Set(absent))
  }

  test("getOrElse / contains / apply all record") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val _ = tracking.rawDb.getOrElse(members, Map.empty)
    assert(tracking.rawDb.contains(posts))
    assertEquals(tracking.rawDb(members), sample(members))
    assertEquals(tracking.readSet, Set(members, posts))
  }

  test("untouched entities stay out of the read set") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val _ = tracking.rawDb.get(members)
    assertEquals(tracking.readSet, Set(members))
    assert(!tracking.readSet.contains(posts))
  }

  test("iterator marks the whole db read") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    assertEquals(tracking.rawDb.iterator.size, 2)
    assert(tracking.sawWholeDb)
    assertEquals(tracking.readSet, Set(members, posts))
  }

  test("derived whole-db accessors (keys / keySet / values / size / toList) mark all") {
    for accessor <- List[RawDb => Any](
        _.keys.toList,
        _.keySet,
        _.values.toList,
        _.size,
        _.toList
      )
    do
      val tracking = new TrackingDb(TypedDb.detached(sample))
      val _ = accessor(tracking.rawDb)
      assert(tracking.sawWholeDb, "whole-db accessor must set sawWholeDb")
      assertEquals(tracking.readSet, Set(members, posts))
  }

  test("removed / updated conservatively mark all (derived maps escape tracking)") {
    val t1 = new TrackingDb(TypedDb.detached(sample))
    val _ = t1.rawDb.removed(members)
    assert(t1.sawWholeDb)

    val t2 = new TrackingDb(TypedDb.detached(sample))
    val _ = t2.rawDb.updated(absent, Map.empty[Ref, EntityInstance])
    assert(t2.sawWholeDb)
  }

  test("rawDb delegates values untouched — inner maps are reference-identical") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    assert(tracking.rawDb(members) eq sample(members))
    assert(tracking.rawDb.get(posts).get eq sample(posts))
  }

  test("staleness uses exact entity-map identity and fences misses plus whole-db reads") {
    val memberRead = new TrackingDb(TypedDb.detached(sample))
    val _ = memberRead.rawDb.get(members)
    assert(!memberRead.isStaleAgainst(sample))
    assert(
      !memberRead.isStaleAgainst(sample.updated(posts, Map(Ref("p2") -> row("new")))),
      "an untouched entity may change"
    )
    assert(
      memberRead.isStaleAgainst(
        sample.updated(members, sample(members).updated(Ref("m2"), row("b")))
      )
    )
    val equalButDistinct = scala.collection.immutable.HashMap.from(sample(members))
    assertEquals(equalButDistinct, sample(members))
    assert(!(equalButDistinct eq sample(members)))
    assert(memberRead.isStaleAgainst(sample.updated(members, equalButDistinct)))

    val missRead = new TrackingDb(TypedDb.detached(sample))
    val _ = missRead.rawDb.get(absent)
    assert(missRead.isStaleAgainst(sample.updated(absent, Map(Ref("g1") -> row("appeared")))))

    val wholeRead = new TrackingDb(TypedDb.detached(sample))
    val _ = wholeRead.rawDb.keySet
    assert(wholeRead.isStaleAgainst(sample.updated(posts, Map(Ref("p2") -> row("changed")))))
  }

  test("acquiring keysIterator marks the whole db read before a single element is consumed") {
    // The view is LAZY: nothing flows through `iterator`, but the handler now holds a window onto
    // every entity, so the read must be recorded at acquisition time or the conflict check would
    // miss a concurrent write to an entity the handler later walks.
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val keys = tracking.rawDb.keysIterator
    assert(tracking.sawWholeDb, "acquiring keysIterator must set sawWholeDb")
    assertEquals(tracking.readSet, Set(members, posts))
    assertEquals(keys.toSet, Set(members, posts))
  }

  test("acquiring valuesIterator marks the whole db read before a single element is consumed") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val values = tracking.rawDb.valuesIterator
    assert(tracking.sawWholeDb, "acquiring valuesIterator must set sawWholeDb")
    assertEquals(tracking.readSet, Set(members, posts))
    assertEquals(values.toList.map(_.size), List(1, 1))
  }

  test("an entity-map obtained through valuesIterator is the untouched underlying instance") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val values = tracking.rawDb.valuesIterator.toList
    assert(
      values.exists(rows => rows eq sample(members)),
      "valuesIterator must delegate the inner maps by reference, not copy them"
    )
  }

  test("observed entities judge a later state without the state the run read") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val _ = tracking.rawDb.get(members)
    val _ = tracking.rawDb.get(absent)
    val observed = tracking.observed
    assertEquals(
      observed,
      ObservedEntities.Entities(Map(members -> sample.get(members), absent -> None))
    )
    assert(!observed.isStaleAgainst(sample))
    assert(!observed.isStaleAgainst(sample.updated(posts, Map(Ref("p2") -> row("elsewhere")))))
    assert(observed.isStaleAgainst(sample.updated(members, Map(Ref("m1") -> row("alice")))))
    assert(observed.isStaleAgainst(sample.removed(members)))
    assert(observed.isStaleAgainst(sample.updated(absent, Map(Ref("g1") -> row("appeared")))))
  }

  test("observing a whole-db read keeps nothing and is stale against every state") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    assertEquals(tracking.rawDb.iterator.size, 2)
    assertEquals(tracking.observed, ObservedEntities.WholeDb)
    assert(tracking.observed.isStaleAgainst(sample))
  }

  private val stubLog = new CommittedLog:
    def history[E](entityDef: EntityDef[E], ref: RefTo[E], upTo: EventId)(using
        HasHistory[E]
    ): Either[HistoryReadFailure, List[HistoryEntry[E]]] = Right(Nil)

  private val memberDef = EntityDef[Json](members, Map("name" -> FieldDef.Str(required = true)))
  private val atCursor = CommittedState(sample, EventId("cursor-1"), Some(stubLog))
  private val movedCursor = CommittedState(sample, EventId("cursor-2"), Some(stubLog))

  test("a history read marks the tracker, and the cursor moving alone makes it stale") {
    val tracking = new TrackingDb(atCursor.db)
    assert(!tracking.isStaleForCommand(atCursor))
    val _ = tracking.db.view(using memberDef).history(RefTo[Json]("m1"))
    assertEquals(tracking.readSet, Set(members))
    assertEquals(tracking.observed, ObservedEntities.WholeDb)
    assert(!tracking.isStaleForCommand(atCursor))
    assert(tracking.isStaleForCommand(movedCursor))
  }

  test("a handler that read no history is not stale when only the cursor moved") {
    val tracking = new TrackingDb(atCursor.db)
    val _ = tracking.db.view(using memberDef).find(RefTo[Json]("m1"))
    assert(!tracking.isStaleForCommand(movedCursor))
  }
