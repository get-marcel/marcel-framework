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

  private def isStaleAfter(read: RawDb => Any)(change: RawDb => RawDb): Boolean =
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val _ = read(tracking.rawDb)
    tracking.isStaleForCommand(CommittedState(change(sample), EventId("later"), None))

  private def withMember(ref: String, name: String)(db: RawDb): RawDb =
    db.updated(members, db(members).updated(Ref(ref), row(name)))

  private def withoutMember(ref: String)(db: RawDb): RawDb =
    db.updated(members, db(members).removed(Ref(ref)))

  test("a row looked up by ref is stale for a command only when that row changed") {
    val lookups = List[RawDb => Any](
      _(members).get(Ref("m1")),
      _(members).contains(Ref("m1")),
      db => EntityRows.absent(db(members), Set(Ref("m1"))),
      db => TypedDb.detached[Any](db).view(using memberDef).find(RefTo[Json]("m1"))
    )
    lookups.foreach { lookup =>
      assert(!isStaleAfter(lookup)(identity))
      assert(!isStaleAfter(lookup)(withMember("m2", "bob")))
      assert(isStaleAfter(lookup)(withMember("m1", "alicia")))
      assert(isStaleAfter(lookup)(withoutMember("m1")))
      assert(isStaleAfter(lookup)(_.removed(members)))
    }
  }

  test("a row looked up outside a command is stale when any row of the entity changed") {
    val tracking = new TrackingDb(TypedDb.detached(sample))
    val _ = tracking.rawDb(members).get(Ref("m1"))
    assert(tracking.isStaleAgainst(withMember("m2", "bob")(sample)))
    assert(!tracking.isStaleAgainst(sample.updated(posts, Map.empty)))
  }

  test("a ref that had no row is stale once it has one") {
    val lookup = (db: RawDb) => db(members).get(Ref("m2"))
    assert(isStaleAfter(lookup)(withMember("m2", "bob")))
    assert(!isStaleAfter(lookup)(withMember("m3", "carol")))
  }

  test("any read but a lookup by ref is stale when any row of the entity changed") {
    def view(db: RawDb) = TypedDb.detached[Any](db).view(using memberDef)
    val reads = List[RawDb => Any](
      _(members).iterator,
      _(members).keysIterator,
      _(members).valuesIterator,
      _(members).keySet,
      _(members).size,
      _(members).isEmpty,
      _(members).filter(_ => false),
      _(members).updated(Ref("m9"), row("derived")),
      _(members).removed(Ref("m1")),
      view(_).all,
      view(_).count,
      view(_).referencingByField("name", Ref("nobody"))
    )
    reads.zipWithIndex.foreach { (read, index) =>
      assert(isStaleAfter(read)(withMember("m2", "bob")), s"read $index")
      assert(!isStaleAfter(read)(_.updated(posts, Map.empty)), s"read $index")
    }
  }

  test("a lookup by ref does not narrow another read of the same entity") {
    val read = (db: RawDb) => (db(members).size, db(members).get(Ref("m1")))
    assert(isStaleAfter(read)(withMember("m2", "bob")))
  }

  test("an entity's absence and a whole-db read are fenced") {
    assert(isStaleAfter(_.get(absent))(_.updated(absent, Map(Ref("g1") -> row("appeared")))))
    assert(isStaleAfter(_.keySet)(_.updated(posts, Map(Ref("p2") -> row("changed")))))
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
    assert(tracking.isStaleForCommand(atCursor.copy(rows = sample.updated(posts, Map.empty))))
  }

  test("a handler that read no history is not stale when only the cursor moved") {
    val tracking = new TrackingDb(atCursor.db)
    val _ = tracking.db.view(using memberDef).find(RefTo[Json]("m1"))
    assert(!tracking.isStaleForCommand(movedCursor))
  }
