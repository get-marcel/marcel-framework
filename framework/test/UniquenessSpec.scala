package marcel.test

import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.immutable.AbstractMap

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.PermissionScopes
import marcel.read.TypedDb
import marcel.rules.InvariantSet
import marcel.runtime.Runtime
import marcel.values.Email
import marcel.write.Projection
import munit.FunSuite

class UniquenessSpec extends FunSuite:

  // Helpers (mirror WriterValidationSpec for consistency)

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(id = EventId(id), t = Instant.EPOCH, txn = TxnId("txn"), causation = None)

  private def created(
      entity: String,
      ref: String,
      data: Map[String, Json]
  ): Event =
    Event.EntityCreated(envelope(ref), EntityName(entity), Ref(ref), data, Version(1))

  private def updated(
      entity: String,
      ref: String,
      data: Map[String, Json]
  ): Event =
    Event.FieldUpdated(envelope("u-" + ref), EntityName(entity), Ref(ref), data, Version(1))

  private def deleted(entity: String, ref: String): Event =
    Event.EntityDeleted(envelope("d-" + ref), EntityName(entity), Ref(ref), Version(1))

  private def userDef(uniqueness: List[UniqueKey]): EntityDef[Json] =
    EntityDef[Json](
      name = EntityName("user"),
      fields = Map(
        "email" -> FieldDef.Str(required = true),
        "workspaceId" -> FieldDef.Str(required = false),
        "name" -> FieldDef.Str(required = false)
      ),
      uniqueness = uniqueness
    )

  private def assertOk(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event]
  ): Unit =
    Uniqueness.validate(defs, state, events) match
      case Right(()) => ()
      case Left(err) => fail(s"expected OK, got: $err")

  private def assertConflict(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event]
  ): OperationError.Conflict =
    Uniqueness.validate(defs, state, events) match
      case Right(()) => fail("expected Conflict, got Right(())")
      case Left(err: OperationError.Conflict) => err
      case Left(other) => fail(s"expected Conflict, got: $other")

  test("records hold the same key when each part agrees, empty parts included") {
    val key = UniqueKey(List("email", "workspaceId"))
    val ed = userDef(List(key))
    def holds(left: Map[String, Json], right: Map[String, Json]): Boolean =
      Uniqueness.holdSameKey(ed, key, left, right)
    val inA = Map("email" -> "a@x.com".asJson, "workspaceId" -> "w-1".asJson)
    val unassigned = Map("email" -> "a@x.com".asJson, "workspaceId" -> Json.Null)
    assert(holds(inA, inA + ("name" -> "Ana".asJson)))
    assert(holds(unassigned, Map("email" -> "a@x.com".asJson)))
    assert(!holds(inA, unassigned))
    assert(!holds(Map.empty, Map.empty))
  }

  test("only writes that never held a value of the key rule a record out") {
    val key = UniqueKey(List("email", "workspaceId"), normalized = true)
    val row = Map("email" -> "a@x.com".asJson, "workspaceId" -> "w-1".asJson)
    def mayHaveHeld(writes: Map[String, Json]*): Boolean =
      Uniqueness.mayHaveHeldKey(key, writes.toList, row)
    val inW1 = Map("workspaceId" -> "w-1".asJson)
    assert(mayHaveHeld(inW1 + ("email" -> "A@x.com".asJson)))
    assert(mayHaveHeld(inW1 + ("email" -> "b@x.com".asJson), Map("email" -> "a@x.com".asJson)))
    assert(mayHaveHeld(inW1))
    assert(!mayHaveHeld(inW1 + ("email" -> "b@x.com".asJson)))
  }

  // Single-field uniqueness

  test("single-field: second create with same email is rejected") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb =
      Map(EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("a@b.c"))))
    val err = assertConflict(
      defs,
      state,
      List(created("user", "u2", Map("email" -> Json.fromString("a@b.c"))))
    )
    assertEquals(err.code, "UNIQUENESS_VIOLATION")
    assertEquals(err.field, Some("email"))
    // The sentence a person reads names the field, in both languages the framework ships.
    FrameworkCatalog.assertRenders(err.message, "email is already taken", "email já está em uso")
  }

  test("single-field: distinct values accepted") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb =
      Map(EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("a@b.c"))))
    assertOk(
      defs,
      state,
      List(created("user", "u2", Map("email" -> Json.fromString("d@e.f"))))
    )
  }

  // Composite uniqueness

  test("composite: same (workspaceId, name) is rejected") {
    val defs = Map(
      EntityName("user") -> userDef(List(UniqueKey(List("workspaceId", "name"))))
    )
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map(
          "workspaceId" -> Json.fromString("w1"),
          "name" -> Json.fromString("alice")
        )
      )
    )
    val err = assertConflict(
      defs,
      state,
      List(
        created(
          "user",
          "u2",
          Map(
            "email" -> Json.fromString("z@z.z"),
            "workspaceId" -> Json.fromString("w1"),
            "name" -> Json.fromString("alice")
          )
        )
      )
    )
    assertEquals(err.code, "UNIQUENESS_VIOLATION")
    assertEquals(err.field, None) // composite — no single field hint
    FrameworkCatalog.assertRenders(
      err.message,
      "(workspaceId, name) is already taken",
      "(workspaceId, name) já está em uso"
    )
  }

  test("composite: same name in different workspace is accepted") {
    val defs = Map(
      EntityName("user") -> userDef(List(UniqueKey(List("workspaceId", "name"))))
    )
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map(
          "workspaceId" -> Json.fromString("w1"),
          "name" -> Json.fromString("alice")
        )
      )
    )
    assertOk(
      defs,
      state,
      List(
        created(
          "user",
          "u2",
          Map(
            "email" -> Json.fromString("z@z.z"),
            "workspaceId" -> Json.fromString("w2"),
            "name" -> Json.fromString("alice")
          )
        )
      )
    )
  }

  // Updates: self-exclusion

  test("update: changing email to a value held by another entity is rejected") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map("email" -> Json.fromString("a@b.c")),
        Ref("u2") -> Map("email" -> Json.fromString("d@e.f"))
      )
    )
    assertConflict(
      defs,
      state,
      List(updated("user", "u2", Map("email" -> Json.fromString("a@b.c"))))
    )
  }

  test("update: re-setting same value on same entity is accepted (self-exclusion)") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map("email" -> Json.fromString("a@b.c"))
      )
    )
    assertOk(
      defs,
      state,
      List(updated("user", "u1", Map("email" -> Json.fromString("a@b.c"))))
    )
  }

  // In-batch duplicates

  test("in-batch: two creates with same email in one command are rejected") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val batch = List(
      created("user", "u1", Map("email" -> Json.fromString("a@b.c"))),
      created("user", "u2", Map("email" -> Json.fromString("a@b.c")))
    )
    assertConflict(defs, Map.empty, batch)
  }

  test("delete-then-recreate: deletion frees the value for reuse later in the batch") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb = Map(
      EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("a@b.c")))
    )
    val batch = List(
      deleted("user", "u1"),
      created("user", "u2", Map("email" -> Json.fromString("a@b.c")))
    )
    assertOk(defs, state, batch)
  }

  private val emailKey = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))

  private def email(value: String): Map[String, Json] = Map("email" -> Json.fromString(value))

  private def stored(rows: (String, Map[String, Json])*): RawDb =
    Map(EntityName("user") -> rows.map((ref, row) => Ref(ref) -> row).toMap)

  test("in-batch: a value taken by an update is held for the rest of the batch") {
    val batch = List(updated("user", "u1", email("new")), created("user", "u2", email("new")))
    assertConflict(emailKey, stored("u1" -> email("old")), batch)
  }

  test("in-batch: a value that an update gives up is free, also when the batch wrote it") {
    val batch = List(
      updated("user", "u1", email("second")),
      created("user", "u2", email("first")),
      updated("user", "u1", email("third")),
      created("user", "u3", email("second"))
    )
    assertOk(emailKey, stored("u1" -> email("first")), batch)
  }

  test("in-batch: a value given up and taken back is held again") {
    val batch = List(
      updated("user", "u1", email("other")),
      updated("user", "u1", email("first")),
      created("user", "u2", email("first"))
    )
    assertConflict(emailKey, stored("u1" -> email("first")), batch)
  }

  test("in-batch: a row created and deleted by the batch frees its value") {
    val batch = List(
      created("user", "u1", email("a")),
      deleted("user", "u1"),
      created("user", "u2", email("a"))
    )
    assertOk(emailKey, Map.empty, batch)
  }

  test("in-batch: an update that leaves the key alone keeps the value of its row") {
    val batch = List(
      created("user", "u1", email("a")),
      updated("user", "u1", Map("name" -> Json.fromString("Ana"))),
      created("user", "u2", email("a"))
    )
    assertEquals(
      assertConflict(emailKey, Map.empty, batch).detail,
      Some("entity=user key=(email) values=(\"a\") conflictsWith=u1")
    )
  }

  test("in-batch: numbers are compared by value, whatever their text") {
    val seat = EntityDef[Json](
      EntityName("seat"),
      Map("row" -> FieldDef.Num(required = true, NumberKind.Decimal)),
      uniqueness = List(UniqueKey(List("row")))
    )
    def row(value: Json) = Map("row" -> value)
    val batch = List(
      created("seat", "s1", row(Json.fromInt(1))),
      created("seat", "s2", row(Json.fromDoubleOrNull(1.0)))
    )
    assertConflict(Map(seat.name -> seat), Map.empty, batch)
  }

  test("in-batch: a large batch reads each of its rows a bounded number of times") {
    final class CountedRow[+V](row: Map[String, V], reads: AtomicInteger)
        extends AbstractMap[String, V]:
      def get(field: String): Option[V] =
        val _ = reads.incrementAndGet()
        row.get(field)
      def iterator: Iterator[(String, V)] = row.iterator
      def removed(field: String): Map[String, V] = CountedRow(row.removed(field), reads)
      def updated[W >: V](field: String, value: W): Map[String, W] =
        CountedRow(row.updated(field, value), reads)
    val reads = AtomicInteger()
    val rowCount = 2_000
    val batch = List.tabulate(rowCount)(i =>
      created("user", s"u$i", CountedRow(email(s"$i@example.com"), reads))
    )
    assertOk(emailKey, Map.empty, batch)
    assert(reads.get <= 10 * rowCount, s"${reads.get} reads of $rowCount rows")
  }

  // Postgres-style NULL semantics

  test("null: composite key with one missing field is skipped from check") {
    val defs = Map(
      EntityName("user") -> userDef(List(UniqueKey(List("workspaceId", "name"))))
    )
    // Two users, both with workspaceId absent. Postgres-default: not a conflict.
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map("name" -> Json.fromString("alice"))
      )
    )
    assertOk(
      defs,
      state,
      List(created("user", "u2", Map("name" -> Json.fromString("alice"))))
    )
  }

  test("null: explicit Json.Null in key field is treated as missing") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb = Map(
      EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.Null))
    )
    assertOk(
      defs,
      state,
      List(created("user", "u2", Map("email" -> Json.Null)))
    )
  }

  // Boot-time state validation

  test("validateState: detects duplicates already present in projected state") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map("email" -> Json.fromString("a@b.c")),
        Ref("u2") -> Map("email" -> Json.fromString("a@b.c"))
      )
    )
    Uniqueness.validateState(defs, state) match
      case Left(err: OperationError.Conflict) =>
        assertEquals(err.code, "UNIQUENESS_VIOLATION")
      case other => fail(s"expected Conflict, got: $other")
  }

  test("validateState: clean state passes") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map("email" -> Json.fromString("a@b.c")),
        Ref("u2") -> Map("email" -> Json.fromString("d@e.f"))
      )
    )
    Uniqueness.validateState(defs, state) match
      case Right(()) => ()
      case Left(err) => fail(s"expected OK, got: $err")
  }

  // No-op when no uniqueness declared

  test("entity without uniqueness: never rejects") {
    val defs = Map(EntityName("user") -> userDef(Nil))
    val state: RawDb = Map(
      EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("a@b.c")))
    )
    assertOk(
      defs,
      state,
      List(created("user", "u2", Map("email" -> Json.fromString("a@b.c"))))
    )
  }

  private val typedUser = Map(EntityName("user") -> MarcelEntity.of[User])

  private def user(email: String): Map[String, Json] =
    Map(
      "email" -> email.asJson,
      "isActive" -> true.asJson,
      "scopes" -> PermissionScopes.empty.asJson
    )

  private def projected(events: Event*): RawDb =
    Projection.projectAll(events.toList, typedUser)

  private val storedUser = projected(created("user", "u1", user("bob@x.com")))

  test("two spellings of one value conflict in a batch, in the state and at boot"):
    val other = created("user", "u2", user(" Bob@X.com"))
    val shouted = created("user", "u1", user("BOB@x.com"))
    val conflicts = List(
      storedUser -> List(other),
      projected(shouted) -> List(other),
      Map.empty -> List(shouted, other)
    ).map(assertConflict(typedUser, _, _).field)
    assertEquals(conflicts, List.fill(3)(Some("email")))
    assert(
      Uniqueness
        .validateState(typedUser, projected(created("user", "u1", user("bob@x.com")), other))
        .isLeft
    )

  test("boot names two rows that read as one unique value, and how to repair them"):
    val rows =
      projected(created("user", "u1", user("bob@x.com")), created("user", "u2", user("Bob@x.com")))
    assertEquals(
      Runtime.validateBootState(typedUser, InvariantSet.empty, TypedDb.detached(rows)),
      Left(
        "uniqueness constraint violated by existing data — UNIQUENESS_VIOLATION: email is already " +
          "taken (entity=user key=(email) values=(\"bob@x.com\") conflictsWith=u1 and u2) — in a " +
          "migration, give one of these rows another value or delete it"
      )
    )

  test("a write decodes the whole record of no row that holds other values of the key"):
    val decodings = AtomicInteger()
    final case class Body(text: String)
    given Decoder[Body] = Decoder.decodeString.map { text =>
      decodings.incrementAndGet(): Unit
      Body(text)
    }
    given Encoder[Body] = Encoder.encodeString.contramap(_.text)
    @uniqueKeys("owner")
    final case class Page(
        id: RefTo[Page],
        createdAt: Instant,
        updatedAt: Instant,
        owner: Email,
        body: Body
    ) extends Entity[Page] derives MarcelCodec, MarcelEntity
    val page = MarcelEntity.of[Page]
    val defs = Map(page.name -> page)
    def pageOf(index: Int, owner: String) =
      created(page.name.value, s"p$index", Map("owner" -> owner.asJson, "body" -> "text".asJson))
    val state = Projection.projectAll(List.tabulate(50)(n => pageOf(n, s"Owner$n@x.com")), defs)
    def decodingsOf(owner: String) =
      decodings.set(0)
      val isAccepted = Uniqueness.validate(defs, state, List(pageOf(50, owner))).isRight
      (isAccepted, decodings.get)
    // The new row alone, and then the one that holds the value too.
    assertEquals(decodingsOf("owner50@x.com"), (true, 1))
    assertEquals(decodingsOf("owner7@X.com"), (false, 2))

  test("another spelling of a row's own value, and other values, are accepted"):
    assertOk(
      typedUser,
      storedUser,
      List(
        updated("user", "u1", Map("email" -> "Bob@x.com".asJson)),
        created("user", "u2", user("ana@x.com"))
      )
    )

  test("a record that does not decode is compared as it was written"):
    def broken(email: String) = user(email) - "isActive"
    val state = projected(created("user", "u1", broken("Bob@x.com")))
    val conflict =
      assertConflict(typedUser, state, List(created("user", "u2", broken("Bob@x.com"))))
    assertEquals(conflict.field, Some("email"))
    assertOk(typedUser, state, List(created("user", "u2", broken("bob@x.com"))))

  test("a row that takes its key from the default of the field holds it"):
    val desk = EntityDef[Json](
      EntityName("desk"),
      Map("label" -> FieldDef.Str(required = false, Some("free"))),
      uniqueness = List(UniqueKey(List("label")))
    )
    val batch = List("d1", "d2").map(created("desk", _, Map.empty))
    assertConflict(Map(desk.name -> desk), Map.empty, batch)

  // Normalized keys (trim + lowercase on string values)

  test("normalized: casing variants of the same email are rejected") {
    val defs =
      Map(EntityName("user") -> userDef(List(UniqueKey(List("email"), normalized = true))))
    val state: RawDb =
      Map(EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("bob@x.com"))))
    val err = assertConflict(
      defs,
      state,
      List(created("user", "u2", Map("email" -> Json.fromString("Bob@X.com"))))
    )
    assertEquals(err.code, "UNIQUENESS_VIOLATION")
    assertEquals(err.field, Some("email"))
  }

  test("normalized: surrounding whitespace is trimmed before comparison") {
    val defs =
      Map(EntityName("user") -> userDef(List(UniqueKey(List("email"), normalized = true))))
    val state: RawDb =
      Map(EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("bob@x.com"))))
    val _ = assertConflict(
      defs,
      state,
      List(created("user", "u2", Map("email" -> Json.fromString("  bob@x.com "))))
    )
  }

  test("non-normalized key keeps raw comparison: casing variants accepted") {
    val defs = Map(EntityName("user") -> userDef(List(UniqueKey(List("email")))))
    val state: RawDb =
      Map(EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("bob@x.com"))))
    assertOk(
      defs,
      state,
      List(created("user", "u2", Map("email" -> Json.fromString("Bob@x.com"))))
    )
  }

  test("normalized composite: string fields fold, distinct values still accepted") {
    val defs = Map(
      EntityName("user") -> userDef(
        List(UniqueKey(List("workspaceId", "name"), normalized = true))
      )
    )
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map(
          "workspaceId" -> Json.fromString("ws1"),
          "name" -> Json.fromString("Alpha")
        )
      )
    )
    val _ = assertConflict(
      defs,
      state,
      List(
        created(
          "user",
          "u2",
          Map("workspaceId" -> Json.fromString("WS1"), "name" -> Json.fromString("alpha "))
        )
      )
    )
    assertOk(
      defs,
      state,
      List(
        created(
          "user",
          "u2",
          Map("workspaceId" -> Json.fromString("ws1"), "name" -> Json.fromString("Beta"))
        )
      )
    )
  }

  test("normalized: update self-exclusion still applies across casing change") {
    val defs =
      Map(EntityName("user") -> userDef(List(UniqueKey(List("email"), normalized = true))))
    val state: RawDb =
      Map(EntityName("user") -> Map(Ref("u1") -> Map("email" -> Json.fromString("bob@x.com"))))
    // u1 re-casing its own email does not conflict with itself.
    assertOk(
      defs,
      state,
      List(updated("user", "u1", Map("email" -> Json.fromString("BOB@x.com"))))
    )
  }

  test("normalized: in-batch casing duplicates are rejected") {
    val defs =
      Map(EntityName("user") -> userDef(List(UniqueKey(List("email"), normalized = true))))
    val _ = assertConflict(
      defs,
      Map.empty,
      List(
        created("user", "u1", Map("email" -> Json.fromString("a@b.c"))),
        created("user", "u2", Map("email" -> Json.fromString("A@B.C")))
      )
    )
  }

  test("normalized: validateState catches pre-existing casing duplicates") {
    val defs =
      Map(EntityName("user") -> userDef(List(UniqueKey(List("email"), normalized = true))))
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map("email" -> Json.fromString("a@b.c")),
        Ref("u2") -> Map("email" -> Json.fromString("A@b.c"))
      )
    )
    Uniqueness.validateState(defs, state) match
      case Right(()) => fail("expected duplicate to be caught")
      case Left(err) => assertEquals(err.code, "UNIQUENESS_VIOLATION")
  }
