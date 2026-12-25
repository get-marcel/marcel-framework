package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.core.*
import marcel.entity.*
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
