package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.core.*
import marcel.evolution.*
import marcel.values.*
import marcel.write.*
import munit.FunSuite

import java.time.{LocalDate, LocalTime}
import IntervalTestSupport.built

/** Covers `Projection.applyEvent`'s migration path: each `SchemaEvolutionStep` in isolation,
  * multi-hop chains through `MigrationRegistry`, `withDefaults` (per FieldDef kind), and the
  * founding-principle invariant that the original event list is never mutated (lazy on read = log
  * never rewritten).
  *
  * All tests are pure; no Runtime / IO involved — `Projection.applyEvent` and
  * `Projection.projectAll` are called directly with synthetic event lists and a hand-built
  * `MigrationRegistry`.
  */
class SchemaMigrationsSpec extends FunSuite:

  private def eventEnvelope(id: String): EventEnvelope =
    EventEnvelope(id = EventId(id), t = Instant.EPOCH, txn = TxnId("txn-" + id), causation = None)

  private def created(
      entity: String,
      ref: String,
      data: Map[String, Json],
      version: Int
  ): Event =
    Event.EntityCreated(eventEnvelope(ref), EntityName(entity), Ref(ref), data, Version(version))

  private def updated(
      entity: String,
      ref: String,
      data: Map[String, Json],
      version: Int
  ): Event =
    Event.FieldUpdated(
      eventEnvelope("u-" + ref),
      EntityName(entity),
      Ref(ref),
      data,
      Version(version)
    )

  /** Build a registry directly from `(entity, evolutions)` pairs. The runtime constructs the
    * registry from `List[Migration[?]]`, but for projection-layer unit tests we hand it the indexed
    * structure directly.
    */
  private def registryOf(pairs: (String, List[SchemaEvolution])*): MigrationRegistry =
    MigrationRegistry(pairs.toMap.map { case (n, es) => EntityName(n) -> es })

  // Multi-hop migration chain (v1 -> v2 -> v3)

  test("multi-hop chain: event written at v1 is migrated through v2 and v3 on read") {
    val def_ = EntityDef[Json](
      name = EntityName("user"),
      fields = Map(
        "fullName" -> FieldDef.Str(required = true), // result of rename + transform
        "active" -> FieldDef.Bool(required = false) // added in v2
      )
    )
    // Two evolutions on `user` ⇒ currentVersion = 3.
    val registry = registryOf(
      "user" -> List(
        SchemaEvolution(
          EntityName("user"),
          List(
            SchemaEvolutionStep.AddField("active", Json.fromBoolean(true)),
            SchemaEvolutionStep.RenameField("name", "fullName")
          )
        ),
        SchemaEvolution(
          EntityName("user"),
          List(
            SchemaEvolutionStep.TransformField(
              "fullName",
              j => Json.fromString(j.asString.getOrElse("") + "!")
            )
          )
        )
      )
    )

    val event = created("user", "u1", Map("name" -> Json.fromString("Alice")), version = 1)
    val db = Projection.projectAll(List(event), Map(EntityName("user") -> def_), registry)

    val inst = db(EntityName("user"))(Ref("u1"))
    assertEquals(inst.get("fullName").flatMap(_.asString), Some("Alice!"))
    assertEquals(inst.get("active").flatMap(_.asBoolean), Some(true))
    assert(!inst.contains("name"), "old field 'name' must be gone after rename")
  }

  test("short circuit: eventVersion >= currentVersion leaves data untouched") {
    val def_ = EntityDef[Json](
      name = EntityName("user"),
      fields = Map("name" -> FieldDef.Str(required = true))
    )
    val event = created("user", "u1", Map("name" -> Json.fromString("Bob")), version = 1)
    val db = Projection.projectAll(List(event), Map(EntityName("user") -> def_))
    assertEquals(db(EntityName("user"))(Ref("u1")).get("name").flatMap(_.asString), Some("Bob"))
  }

  test("short circuit: eventVersion > currentVersion (forward-compat) leaves data untouched") {
    // Defensive: shouldn't normally happen, but the code path is `if eventVersion >= target`, so a
    // v2 event read by a v1 def must NOT downgrade.
    val def_ = EntityDef[Json](
      name = EntityName("user"),
      fields = Map("name" -> FieldDef.Str(required = true))
    )
    val event = created("user", "u1", Map("name" -> Json.fromString("Bob")), version = 2)
    val db = Projection.projectAll(List(event), Map(EntityName("user") -> def_))
    assertEquals(db(EntityName("user"))(Ref("u1")).get("name").flatMap(_.asString), Some("Bob"))
  }

  // Each SchemaEvolutionStep in isolation

  private def migrate(
      step: SchemaEvolutionStep,
      data: Map[String, Json],
      defOverride: Option[EntityDef[Json]] = None
  ): Map[String, Json] =
    val def_ = defOverride.getOrElse(
      EntityDef[Json](name = EntityName("x"), fields = Map.empty)
    )
    val registry = registryOf(
      "x" -> List(SchemaEvolution(EntityName("x"), List(step)))
    )
    val event = created("x", "ref", data, version = 1)
    val db = Projection.projectAll(List(event), Map(EntityName("x") -> def_), registry)
    db(EntityName("x"))(Ref("ref")).filterNot { case (k, _) =>
      def_.fields.contains(k) && !data.contains(k)
    }
      // remove fields injected by withDefaults so the test asserts only the migration step
      .toMap

  test("AddField: applies default when field absent") {
    val out = migrate(
      SchemaEvolutionStep.AddField("age", Json.fromInt(30)),
      Map("name" -> Json.fromString("X"))
    )
    assertEquals(out.get("age").flatMap(_.asNumber).flatMap(_.toInt), Some(30))
  }

  test("AddField: idempotent — does NOT overwrite existing value") {
    val out = migrate(
      SchemaEvolutionStep.AddField("age", Json.fromInt(30)),
      Map("age" -> Json.fromInt(99))
    )
    assertEquals(out.get("age").flatMap(_.asNumber).flatMap(_.toInt), Some(99))
  }

  test("RemoveField: drops field; no-op when already absent") {
    val present = migrate(
      SchemaEvolutionStep.RemoveField("legacy"),
      Map("legacy" -> Json.fromString("x"), "keep" -> Json.True)
    )
    assert(!present.contains("legacy"))
    assertEquals(present.get("keep"), Some(Json.True))

    val absent = migrate(SchemaEvolutionStep.RemoveField("legacy"), Map("keep" -> Json.True))
    assertEquals(absent.get("keep"), Some(Json.True))
    assert(!absent.contains("legacy"))
  }

  test("RenameField: from -> to; preserves value; no-op when 'from' absent") {
    val present = migrate(
      SchemaEvolutionStep.RenameField("name", "fullName"),
      Map("name" -> Json.fromString("Alice"))
    )
    assert(!present.contains("name"))
    assertEquals(present.get("fullName").flatMap(_.asString), Some("Alice"))

    val absent = migrate(
      SchemaEvolutionStep.RenameField("name", "fullName"),
      Map("other" -> Json.fromInt(1))
    )
    assert(!absent.contains("fullName"))
    assertEquals(absent.get("other").flatMap(_.asNumber).flatMap(_.toInt), Some(1))
  }

  test("RenameField: both keys present with DIFFERENT values throws RenameFieldCollisionError") {
    // A row carrying both the old and the new key with diverging values is ambiguous —
    // silently letting one win (the old behavior) hides data loss. The error must carry
    // entity/ref plus both values so the failing row is identifiable from the boot error.
    val err = intercept[RenameFieldCollisionError] {
      migrate(
        SchemaEvolutionStep.RenameField("name", "fullName"),
        Map("name" -> Json.fromString("Alice"), "fullName" -> Json.fromString("Bob"))
      )
    }
    assert(err.detail.startsWith("x/ref:"), err.detail)
    assert(err.detail.contains("\"name\" -> \"fullName\""), err.detail)
    assert(err.detail.contains("\"Alice\""), err.detail)
    assert(err.detail.contains("\"Bob\""), err.detail)
  }

  test("RenameField: both keys present with the SAME value proceeds (drops 'from')") {
    // No ambiguity when the values agree — the rename just collapses the duplicate.
    val out = migrate(
      SchemaEvolutionStep.RenameField("name", "fullName"),
      Map("name" -> Json.fromString("Alice"), "fullName" -> Json.fromString("Alice"))
    )
    assert(!out.contains("name"))
    assertEquals(out.get("fullName").flatMap(_.asString), Some("Alice"))
  }

  test("TransformField: applies fn; no-op when field absent") {
    val present = migrate(
      SchemaEvolutionStep
        .TransformField("count", j => Json.fromInt(j.asNumber.flatMap(_.toInt).get * 2)),
      Map("count" -> Json.fromInt(5))
    )
    assertEquals(present.get("count").flatMap(_.asNumber).flatMap(_.toInt), Some(10))

    val absent = migrate(
      SchemaEvolutionStep.TransformField("count", _ => Json.fromInt(999)),
      Map("other" -> Json.True)
    )
    assert(!absent.contains("count"))
  }

  test("TransformField: TransformFieldDecodeError is enriched with entity/ref context") {
    // The macro-generated adapter throws TransformFieldDecodeError with field/type/value
    // context but doesn't know which row was being projected; the projection layer must
    // prefix entity/ref so the failing row is identifiable from the boot error alone.
    val err = intercept[TransformFieldDecodeError] {
      migrate(
        SchemaEvolutionStep.TransformField(
          "count",
          _ => throw TransformFieldDecodeError("does not decode as Int")
        ),
        Map("count" -> Json.fromString("oops"))
      )
    }
    assertEquals(err.detail, "x/ref: does not decode as Int")
  }

  test("Custom: arbitrary lambda runs over the whole data map") {
    val out = migrate(
      SchemaEvolutionStep.Custom(d =>
        d.map { (k, v) =>
          if k == "n" then k -> Json.fromInt(v.asNumber.flatMap(_.toInt).get + 1) else k -> v
        }.toMap
          .updated("custom", Json.True)
      ),
      Map("n" -> Json.fromInt(1))
    )
    assertEquals(out.get("n").flatMap(_.asNumber).flatMap(_.toInt), Some(2))
    assertEquals(out.get("custom"), Some(Json.True))
  }

  // withDefaults — applied on EntityCreated (NOT on FieldUpdated)

  test("withDefaults: each FieldDef kind applies default when absent") {
    val def_ = EntityDef[Json](
      name = EntityName("k"),
      fields = Map(
        "s" -> FieldDef.Str(required = false, default = Some("hi")),
        "n" -> FieldDef.Num(required = false, kind = NumberKind.Decimal, default = Some(1.5)),
        "b" -> FieldDef.Bool(required = false, default = Some(true)),
        "d" -> FieldDef.DateOnly(required = false, default = Some("2026-01-01")),
        "dt" -> FieldDef.DateTime(required = false, default = Some(123L)),
        "m" -> FieldDef.Money(required = false, currency = "USD", default = Some(500L)),
        "du" -> FieldDef.Duration(required = false, default = Some(60_000L)),
        "e" -> FieldDef.Enum(
          required = false,
          enumName = EnumName("Letter"),
          values = List("a", "b"),
          default = Some("a")
        ),
        "r" -> FieldDef.Ref(required = false, entity = EntityName("other")) // never has default
      )
    )
    val event = created("k", "id1", Map.empty, version = 1)
    val db = Projection.projectAll(List(event), Map(EntityName("k") -> def_))
    val inst = db(EntityName("k"))(Ref("id1"))
    assertEquals(inst.get("s").flatMap(_.asString), Some("hi"))
    assertEquals(inst.get("n").flatMap(_.asNumber).map(_.toDouble), Some(1.5))
    assertEquals(inst.get("b").flatMap(_.asBoolean), Some(true))
    assertEquals(inst.get("d").flatMap(_.asString), Some("2026-01-01"))
    assertEquals(inst.get("dt").flatMap(_.asNumber).flatMap(_.toLong), Some(123L))
    assertEquals(inst.get("m").flatMap(_.asNumber).flatMap(_.toLong), Some(500L))
    assertEquals(inst.get("du").flatMap(_.asNumber).flatMap(_.toLong), Some(60_000L))
    assertEquals(inst.get("e").flatMap(_.asString), Some("a"))
    assert(!inst.contains("r"), "Ref never defaults")
  }

  test("withDefaults: interval fields default to their wire shape") {
    val stay =
      built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
    val hours = built(TimeOfDayInterval.exclusive(LocalTime.of(22, 0), LocalTime.of(2, 0)))
    val def_ = EntityDef[Json](
      name = EntityName("k"),
      fields = Map(
        "stay" -> FieldDef
          .DateInterval(required = true, IntervalEnd.Inclusive, default = Some(stay)),
        "hours" -> FieldDef.TimeOfDayInterval(required = false, default = Some(hours)),
        "slot" -> FieldDef.DateTimeInterval(required = false)
      )
    )
    val event = created("k", "id1", Map.empty, version = 1)
    val db = Projection.projectAll(List(event), Map(EntityName("k") -> def_))
    val inst = db(EntityName("k"))(Ref("id1"))
    assertEquals(
      inst.get("stay"),
      Some(
        Json.obj("start" -> Json.fromString("2026-11-01"), "end" -> Json.fromString("2026-11-04"))
      )
    )
    assertEquals(
      inst.get("hours"),
      Some(Json.obj("start" -> Json.fromString("22:00"), "end" -> Json.fromString("02:00")))
    )
    assert(!inst.contains("slot"))
  }

  test("withDefaults: does NOT overwrite explicit values supplied by the event") {
    val def_ = EntityDef[Json](
      name = EntityName("k"),
      fields = Map("s" -> FieldDef.Str(required = false, default = Some("default")))
    )
    val event = created("k", "id1", Map("s" -> Json.fromString("explicit")), version = 1)
    val db = Projection.projectAll(List(event), Map(EntityName("k") -> def_))
    assertEquals(db(EntityName("k"))(Ref("id1")).get("s").flatMap(_.asString), Some("explicit"))
  }

  test("withDefaults: NOT applied on FieldUpdated (partial update semantics preserved)") {
    val def_ = EntityDef[Json](
      name = EntityName("k"),
      fields = Map(
        "s" -> FieldDef.Str(required = false, default = Some("default")),
        "n" -> FieldDef.Num(required = false, kind = NumberKind.Decimal)
      )
    )
    val createEvent = created("k", "id1", Map("n" -> Json.fromInt(1)), version = 1)
    // s gets default at create-time
    val afterCreate =
      Projection.projectAll(List(createEvent), Map(EntityName("k") -> def_))(EntityName("k"))(
        Ref("id1")
      )
    assertEquals(afterCreate.get("s").flatMap(_.asString), Some("default"))

    // Now update n only. If withDefaults ran here, s would be re-defaulted on top of any prior
    // FieldUpdated that had cleared it. Asserting it is NOT applied means the merge semantics
    // stay "update only the fields supplied".
    val updateEvent = updated("k", "id1", Map("n" -> Json.fromInt(2)), version = 1)
    val final_ =
      Projection.projectAll(List(createEvent, updateEvent), Map(EntityName("k") -> def_))(
        EntityName("k")
      )(Ref("id1"))
    assertEquals(final_.get("n").flatMap(_.asNumber).flatMap(_.toInt), Some(2))
    assertEquals(final_.get("s").flatMap(_.asString), Some("default")) // from create
  }

  // Founding principle #4: lazy on read — log never rewritten

  test("lazy on read: original event list is not mutated by projection") {
    val def_ = EntityDef[Json](
      name = EntityName("u"),
      fields = Map("fullName" -> FieldDef.Str(required = true))
    )
    val registry = registryOf(
      "u" -> List(
        SchemaEvolution(
          EntityName("u"),
          List(SchemaEvolutionStep.RenameField("name", "fullName"))
        )
      )
    )
    val original = created("u", "u1", Map("name" -> Json.fromString("Alice")), version = 1)
    val events = List(original)

    val _ = Projection.projectAll(events, Map(EntityName("u") -> def_), registry)

    // The original event still carries the old shape. Re-projecting it must yield the same
    // migrated state — proving migration runs over a copy, not in place.
    val originalAgain = events.head match
      case ec: Event.EntityCreated => ec
      case _ => fail("event mutated to a different kind")
    assertEquals(originalAgain.data.get("name").flatMap(_.asString), Some("Alice"))
    assertEquals(originalAgain.version, Version(1))
    assert(!originalAgain.data.contains("fullName"), "event.data must NOT carry migrated fields")
  }

  test("lazy on read: same event re-projected against a NEWER registry keeps migrating fresh") {
    val def_ = EntityDef[Json](
      name = EntityName("u"),
      fields = Map(
        "name" -> FieldDef.Str(required = false),
        "fullName" -> FieldDef.Str(required = false)
      )
    )
    val emptyRegistry = MigrationRegistry.empty
    val v2Registry = registryOf(
      "u" -> List(
        SchemaEvolution(
          EntityName("u"),
          List(SchemaEvolutionStep.RenameField("name", "fullName"))
        )
      )
    )
    val event = created("u", "u1", Map("name" -> Json.fromString("Alice")), version = 1)

    val asV1 =
      Projection.projectAll(List(event), Map(EntityName("u") -> def_), emptyRegistry)(
        EntityName("u")
      )(
        Ref("u1")
      )
    val asV2 =
      Projection.projectAll(List(event), Map(EntityName("u") -> def_), v2Registry)(
        EntityName("u")
      )(
        Ref("u1")
      )

    assertEquals(asV1.get("name").flatMap(_.asString), Some("Alice"))
    assert(!asV1.contains("fullName"))

    assertEquals(asV2.get("fullName").flatMap(_.asString), Some("Alice"))
    assert(!asV2.contains("name"))
  }
