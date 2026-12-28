package marcel.test

import java.time.Instant

import io.circe.{Decoder, Encoder, Json}
import marcel.core.*
import marcel.read.*
import marcel.write.*
import munit.FunSuite

class ReverseRefIndexSpec extends FunSuite:

  // Ref targets are just phantom types; no schema needed for them here.
  final class Thread
  final class Author

  final case class Msg(
      id: RefTo[Msg],
      chatId: Option[RefTo[Thread]], // optional ref
      authorId: RefTo[Author], // required ref
      body: String
  ):
    // Not a persisted field — exists to prove the selector macro rejects body-defined aliases.
    def authorAlias: RefTo[Author] = authorId

  private given Encoder[Msg] = Encoder.instance { m =>
    val base = Json.obj(
      "id" -> Json.fromString(m.id.value),
      "authorId" -> Json.fromString(m.authorId.value),
      "body" -> Json.fromString(m.body)
    )
    m.chatId.fold(base)(c => base.deepMerge(Json.obj("chatId" -> Json.fromString(c.value))))
  }
  private var decodeCalls = 0

  private given Decoder[Msg] = Decoder.instance { c =>
    decodeCalls += 1
    for
      id <- c.get[String]("id")
      chat <- c.get[Option[String]]("chatId")
      author <- c.get[String]("authorId")
      body <- c.get[String]("body")
    yield Msg(RefTo(id), chat.map(RefTo(_)), RefTo(author), body)
  }

  private given msgDef: EntityDef[Msg] = EntityDef[Msg](
    EntityName("msg"),
    Map(
      "chatId" -> FieldDef.Ref(false, EntityName("thread"), OnDeleteRule.Nullify),
      "authorId" -> FieldDef.Ref(true, EntityName("author"), OnDeleteRule.Restrict),
      "body" -> FieldDef.Str(true)
    ),
    frameworkFields = Some(FrameworkFieldNames("id", "createdAt", "updatedAt"))
  )

  private val defs: Map[EntityName, EntityDef[?]] = Map(EntityName("msg") -> msgDef)

  private def view(db: RawDb): EntityView[Msg] = TypedDb.detached[Any](db).view[Msg]

  /** Hand-built instance (pure path). `_createdAt` controls the `RawDb.all` sort order. `None`
    * chatId is left ABSENT from the JSON (an optional ref that points nowhere).
    */
  private def msgInst(
      id: String,
      chatId: Option[String],
      author: String,
      body: String,
      t: Long
  ): EntityInstance =
    val base = Map(
      "id" -> Json.fromString(id),
      "authorId" -> Json.fromString(author),
      "body" -> Json.fromString(body),
      EntityRecord.CreatedAtField -> Json.fromLong(t)
    )
    chatId.fold(base)(c => base.updated("chatId", Json.fromString(c)))

  private def dbOf(rows: (String, EntityInstance)*): RawDb =
    Map(EntityName("msg") -> rows.map { case (r, inst) => Ref(r) -> inst }.toMap)

  override def beforeEach(context: BeforeEach): Unit =
    ReverseRefIndex.clear()
    ReverseRefIndex.builds = 0
    DecodedAllCache.clear()
    DecodedByRefCache.clear()
    decodeCalls = 0

  private val matrixDb: RawDb = dbOf(
    "m0" -> msgInst("m0", Some("t1"), "a1", "hi", t = 10),
    "m1" -> msgInst("m1", Some("t1"), "a2", "yo", t = 5),
    "m2" -> msgInst("m2", Some("t2"), "a1", "sup", t = 20),
    "m3" -> msgInst("m3", None, "a1", "no thread", t = 1), // absent optional ref
    "m4" -> msgInst("m4", Some("tX"), "a3", "dangling target", t = 15), // dangling
    "m5" -> msgInst("m5", Some("t1"), "a1", "same createdAt as m0", t = 10) // tie -> ref order
  )

  private val chatTargets = List("t1", "t2", "tX", "tMissing")
  private val authorTargets = List("a1", "a2", "a3", "aMissing")

  test("equivalence (optional ref): referencing(_.chatId, t) == where(_.chatId.contains(t))") {
    val v = view(matrixDb)
    chatTargets.foreach { tv =>
      val target = RefTo[Thread](tv)
      val oldScan = v.where(_.chatId.contains(target))
      val viaSelector = v.referencing(_.chatId, target)
      val viaString = v.referencingByField("chatId", target.toRef)
      assertEquals(viaSelector, oldScan, s"selector form mismatch for chatId=$tv")
      assertEquals(viaString, oldScan, s"string form mismatch for chatId=$tv")
    }
  }

  test("equivalence (required ref): referencing(_.authorId, a) == where(_.authorId == a)") {
    val v = view(matrixDb)
    authorTargets.foreach { av =>
      val target = RefTo[Author](av)
      val oldScan = v.where(_.authorId == target)
      val viaSelector = v.referencing(_.authorId, target)
      assertEquals(viaSelector, oldScan, s"mismatch for authorId=$av")
    }
  }

  test("empty entity: referencing returns Nil without building an index") {
    val v = view(Map.empty)
    assertEquals(v.referencing(_.chatId, RefTo[Thread]("t1")), Nil)
    assertEquals(ReverseRefIndex.builds, 0)
  }

  test("ordering: hits come back in (createdAt, ref) order — the RawDb.all order") {
    val v = view(matrixDb)
    // t1 referrers: m1 (t=5), then m0 (t=10), then m5 (t=10, ref-tie after m0), by (createdAt, ref).
    val ids = v.referencing(_.chatId, RefTo[Thread]("t1")).map(_.id.value)
    assertEquals(ids, List("m1", "m0", "m5"))
  }

  test("identity hit: repeated lookups on the same snapshot build the index exactly once") {
    val v = view(matrixDb)
    val _ = v.referencing(_.chatId, RefTo[Thread]("t1"))
    assertEquals(ReverseRefIndex.builds, 1)
    // Different field, different target, same snapshot -> still the same index, no rebuild.
    val _ = v.referencing(_.chatId, RefTo[Thread]("t2"))
    val _ = v.referencing(_.authorId, RefTo[Author]("a1"))
    assertEquals(ReverseRefIndex.builds, 1, "same snapshot must not rebuild")
  }

  test("selector macro rejects a body-defined alias (not a persisted case field)") {
    // `authorAlias` is a direct Select off the lambda param, but not a constructor case field —
    // accepting it would compile and silently return Nil (the index only knows EntityDef.fields).
    val errors = compileErrors("""view(matrixDb).referencing(_.authorAlias, RefTo[Author]("a1"))""")
    assert(errors.contains("not a persisted field"), s"unexpected compile output: $errors")
  }

  test("hot snapshot: repeated referencing lookups pay zero additional decodes") {
    val v = view(matrixDb)
    val _ = v.referencing(_.chatId, RefTo[Thread]("t1"))
    val callsAfterFirst = decodeCalls
    assert(callsAfterFirst > 0, "first lookup decodes the snapshot (via the shared all/byRef memo)")
    // Any further lookup on the same snapshot — same field, other field, other target — must be
    // index hit + by-ref map hit: no circe decode at all. This is the guarantee that back-ref
    // accessors in a per-keystroke Tyrian render don't reintroduce the per-frame decode cost
    // DecodedAllCache eliminated.
    val _ = v.referencing(_.chatId, RefTo[Thread]("t1"))
    val _ = v.referencing(_.chatId, RefTo[Thread]("t2"))
    val _ = v.referencing(_.authorId, RefTo[Author]("a1"))
    assertEquals(decodeCalls, callsAfterFirst, "hot lookups must not decode again")
  }

  private var seq = 0
  private def env(t: Long): EventEnvelope =
    seq += 1
    EventEnvelope(EventId(s"e$seq"), Instant.ofEpochMilli(t), TxnId("txn"), None)

  private def createData(chatId: Option[String], author: String, body: String): Map[String, Json] =
    val base = Map("authorId" -> Json.fromString(author), "body" -> Json.fromString(body))
    chatId.fold(base)(c => base.updated("chatId", Json.fromString(c)))

  private def created(ref: String, chatId: Option[String], author: String, t: Long): Event =
    Event.EntityCreated(
      env(t),
      EntityName("msg"),
      Ref(ref),
      createData(chatId, author, "b"),
      Version(1)
    )

  private def stateOf(events: Event*): RawDb =
    events.foldLeft(Map.empty: RawDb)(Projection.applyEvent(_, _, defs))

  test("invalidation: a real create is a miss; the same prior snapshot stays a hit") {
    val s1 = stateOf(created("m0", Some("t1"), "a1", t = 1), created("m1", Some("t1"), "a2", t = 2))
    assertEquals(
      view(s1).referencing(_.chatId, RefTo[Thread]("t1")).map(_.id.value),
      List("m0", "m1")
    )
    assertEquals(ReverseRefIndex.builds, 1)

    val s2 = Projection.applyEvent(s1, created("m2", Some("t1"), "a3", t = 3), defs)
    assertEquals(
      view(s2).referencing(_.chatId, RefTo[Thread]("t1")).map(_.id.value),
      List("m0", "m1", "m2")
    )
    assertEquals(ReverseRefIndex.builds, 2, "new snapshot is a miss")

    // s1 is untouched by that event — re-querying it is still a hit and still the old content.
    assertEquals(
      view(s1).referencing(_.chatId, RefTo[Thread]("t1")).map(_.id.value),
      List("m0", "m1")
    )
    assertEquals(ReverseRefIndex.builds, 2, "prior snapshot still cached")
  }

  test("cross-entity write does not rebuild this entity's index") {
    val s1 = stateOf(created("m0", Some("t1"), "a1", t = 1))
    val _ = view(s1).referencing(_.chatId, RefTo[Thread]("t1"))
    assertEquals(ReverseRefIndex.builds, 1)

    // A commit touching a DIFFERENT entity: msg's inner map keeps its reference.
    val s2 = s1.updated(EntityName("thread"), Map(Ref("t1") -> Map("id" -> Json.fromString("t1"))))
    assert(s2(EntityName("msg")) eq s1(EntityName("msg")), "unrelated write must not touch msg")
    val _ = view(s2).referencing(_.chatId, RefTo[Thread]("t1"))
    assertEquals(ReverseRefIndex.builds, 1, "msg's index still cached")
  }

  test("update that re-points a ref moves the row from the old target to the new one") {
    val s1 = stateOf(created("m0", Some("t1"), "a1", t = 1))
    assertEquals(view(s1).referencing(_.chatId, RefTo[Thread]("t1")).map(_.id.value), List("m0"))

    val repoint = Event.FieldUpdated(
      env(2),
      EntityName("msg"),
      Ref("m0"),
      Map("chatId" -> Json.fromString("t2")),
      Version(1),
      None
    )
    val s2 = Projection.applyEvent(s1, repoint, defs)
    assertEquals(view(s2).referencing(_.chatId, RefTo[Thread]("t1")), Nil, "gone from old target")
    assertEquals(view(s2).referencing(_.chatId, RefTo[Thread]("t2")).map(_.id.value), List("m0"))
  }

  test("delete removes the row from its target's result") {
    val s1 = stateOf(created("m0", Some("t1"), "a1", t = 1), created("m1", Some("t1"), "a2", t = 2))
    assertEquals(
      view(s1).referencing(_.chatId, RefTo[Thread]("t1")).map(_.id.value),
      List("m0", "m1")
    )

    val del = Event.EntityDeleted(env(3), EntityName("msg"), Ref("m0"), Version(1))
    val s2 = Projection.applyEvent(s1, del, defs)
    assertEquals(view(s2).referencing(_.chatId, RefTo[Thread]("t1")).map(_.id.value), List("m1"))
  }

  test("ring is bounded: older snapshots eventually evict and rebuild") {
    val snapshots = (0 until ReverseRefIndex.MaxEntriesPerEntity + 2).map { n =>
      dbOf((0 to n).map(i => s"m$i" -> msgInst(s"m$i", Some("t1"), "a1", "b", t = i.toLong))*)
    }
    snapshots.foreach(s => view(s).referencing(_.chatId, RefTo[Thread]("t1")))
    val afterWarm = ReverseRefIndex.builds
    // The oldest snapshot has been pushed out of the ring, so it must rebuild.
    val _ = view(snapshots.head).referencing(_.chatId, RefTo[Thread]("t1"))
    assert(ReverseRefIndex.builds > afterWarm, "oldest snapshot was evicted and had to rebuild")
  }
