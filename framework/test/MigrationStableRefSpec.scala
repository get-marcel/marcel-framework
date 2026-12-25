package marcel.test

import java.time.Instant

import marcel.effects.TestOnlyEffectCapabilities.given

import io.circe.Codec
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.read.*
import munit.FunSuite

import java.time.LocalDate
import java.util.UUID

/** Covers `Migration#stableRef[E](slot)`: deterministic UUIDv7 derived from `(date, name, slot)`,
  * collision detection within a single migration, and end-to-end use as a bridge between an
  * `addField` default and a `run`-emitted `refOverride`.
  *
  * The macro-level checks (slot must be literal kebab-case) live in compile-error specs upstream;
  * this spec exercises only the runtime guarantees.
  */
class MigrationStableRefSpec extends FunSuite:

  // Sample migrations covering the variants the tests probe.

  // Dummy entity types — we never project against them in this spec; they only
  // exist to give `stableRef[E]` a phantom argument.
  case class Thread(id: RefTo[Thread]) extends Entity[Thread]
  case class Workspace(id: RefTo[Workspace]) extends Entity[Workspace]

  // Used by determinism tests. Two distinct slots so we can compare them.
  class SampleMigration extends Migration[Any]:
    val date = LocalDate.of(2026, 5, 11)
    val slug = "sample"
    val bridge = stableRef[Thread]("initial-thread")
    val other = stableRef[Workspace]("default-workspace")

  // Same date+slug as SampleMigration, but the test never instantiates both
  // simultaneously — each `new` builds fresh `usedSlots`.

  class AnotherSlugMigration extends Migration[Any]:
    val date = LocalDate.of(2026, 5, 11)
    val slug = "another"
    val bridge = stableRef[Thread]("initial-thread")

  class AnotherDateMigration extends Migration[Any]:
    val date = LocalDate.of(2026, 5, 12)
    val slug = "sample"
    val bridge = stableRef[Thread]("initial-thread")

  class DupSlotMigration extends Migration[Any]:
    val date = LocalDate.of(2026, 5, 11)
    val slug = "dup_slot"
    val a = stableRef[Thread]("repeat")
    val b = stableRef[Thread]("repeat")

  // Determinism: same (date, slug, slot) → same UUID across instances

  test("stableRef is deterministic across instances of the same migration"):
    val a = new SampleMigration
    val b = new SampleMigration
    assertEquals(a.bridge, b.bridge)
    assertEquals(a.other, b.other)

  // Sensitivity

  test("different slot in the same migration → different UUID"):
    val m = new SampleMigration
    assertNotEquals(m.bridge.value, m.other.value)

  test("different slug (same date, same slot) → different UUID"):
    assertNotEquals(
      new SampleMigration().bridge,
      new AnotherSlugMigration().bridge
    )

  test("different date (same slug, same slot) → different UUID"):
    assertNotEquals(
      new SampleMigration().bridge,
      new AnotherDateMigration().bridge
    )

  // UUIDv7 format

  test("derived ref is a valid UUIDv7 (version=7, variant=10)"):
    val u = UUID.fromString(new SampleMigration().bridge.value)
    assertEquals(u.version(), 7)
    assertEquals(u.variant(), 2) // IETF variant 10

  test("timestamp prefix matches the migration date at midnight UTC"):
    val m = new SampleMigration
    val u = UUID.fromString(m.bridge.value)
    val tsHi = (u.getMostSignificantBits >>> 16) & 0xffffffffffffL
    val expected = m.date.atStartOfDay(java.time.ZoneOffset.UTC).toInstant.toEpochMilli
    assertEquals(tsHi, expected)

  test("stableRef lex-sorts before a runtime UUIDv7 minted on a later day"):
    val stable = new SampleMigration().bridge.value
    // Build a UUIDv7 prefix at 2026-05-12T00:00:00Z (the morning after the migration date).
    val later =
      LocalDate.of(2026, 5, 12).atStartOfDay(java.time.ZoneOffset.UTC).toInstant.toEpochMilli
    val laterMsb = (later << 16) | (0x7L << 12)
    val laterLsb = 0x8000000000000000L
    val laterRef = new UUID(laterMsb, laterLsb).toString
    assert(stable < laterRef, s"$stable should lex-sort before $laterRef")

  // Slot collision tracking

  test("two stableRef calls with the same slot in one migration → throws"):
    val crash = intercept[IllegalStateException](new DupSlotMigration)
    assert(
      crash.getMessage.contains("repeat"),
      s"error must name the duplicated slot; got: ${crash.getMessage}"
    )
    assert(
      crash.getMessage.contains("twice") || crash.getMessage.contains("used"),
      s"error must explain the duplicate; got: ${crash.getMessage}"
    )

  test("same slot string in DIFFERENT migrations is fine (per-migration scope)"):
    // `SampleMigration` and `AnotherSlugMigration` both use slot "initial-thread";
    // each maintains its own usedSlots — neither construction throws, and the
    // resulting UUIDs differ because the migration names differ.
    val a = new SampleMigration().bridge
    val b = new AnotherSlugMigration().bridge
    assert(a != b, s"slot reuse across migrations should produce distinct UUIDs ($a vs $b)")

  // End-to-end: a `run` that creates an entity at a stableRef can be reasoned
  // about as "the projected ChatThread has the stableRef's UUID as its id".
  // We don't run `runAllPure` here — that would require a full Schema + codec
  // setup. The cheaper check: the EventDraft's refOverride carries the same
  // RefTo[E] string as the val.

  case class Body(id: RefTo[Body], createdAt: Instant, updatedAt: Instant, label: String)
      extends Entity[Body] derives MarcelCodec, MarcelEntity

  case class NewBody(label: String) derives Codec.AsObject

  class BridgeMigration extends Migration[Any]:
    val date = LocalDate.of(2026, 5, 11)
    val slug = "bridge"
    val theBody = stableRef[Body]("the-body")
    override def run(using
        db: TypedDb[Any],
        clock: marcel.effects.Clock,
        random: marcel.effects.Random,
        cap: marcel.effects.ReadEffect
    ): List[EventDraft] =
      List(
        EventDraft
          .createEntity[Body](
            NewBody("only"),
            refOverride = Some(RefTarget.Resolved(theBody))
          )
          .draft
      )

  test("run's refOverride and the val share the same UUID"):
    val m = new BridgeMigration
    val drafts = m.runOn(
      TypedDb.detached(Map.empty),
      marcel.effects.SystemClock,
      marcel.effects.SecureRandomPort
    )
    val created = drafts.collectFirst { case d: EventDraft.EntityCreated => d }.get
    created.refOverride match
      case Some(RefTarget.Resolved(ref)) =>
        assertEquals(ref.value, m.theBody.value)
      case other =>
        fail(s"expected Resolved override matching stableRef, got $other")
