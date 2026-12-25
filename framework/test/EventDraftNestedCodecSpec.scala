package marcel.test

import java.time.Instant

import io.circe.syntax.*
import io.circe.{Decoder, DecodingFailure, Json}
import marcel.core.*
import marcel.codec.Codecs.given
import munit.FunSuite

/** The recursive half of the `EventDraft` codec: `delayed.emission`, `delayed.emission.after` and
  * `cron.scheduled` carry a LIST of nested drafts, decoded by a mutually-recursive helper inside
  * `decodeEventDraft`. Scheduled emission is the one path that persists drafts as JSON, so a
  * regression here silently changes what a due timer appends.
  *
  * The helper is not reachable on its own — it is a local `def` inside the private
  * `decodeEventDraft` — so every assertion goes through the public `Decoder[EventDraft]`.
  */
class EventDraftNestedCodecSpec extends FunSuite:

  private val decoder: Decoder[EventDraft] = summon[Decoder[EventDraft]]

  private val created: EventDraft =
    EventDraft.EntityCreated(EntityName("task"), Map("title" -> Json.fromString("Draft")), None)

  private val updated: EventDraft =
    EventDraft.FieldUpdated(
      EntityName("task"),
      Ref("t1"),
      Map("status" -> Json.fromString("Done")),
      transition = Some("finish")
    )

  private val deleted: EventDraft = EventDraft.EntityDeleted(EntityName("task"), Ref("t2"))

  private def decodeOrFail(json: Json): EventDraft =
    decoder.decodeJson(json) match
      case Right(draft) => draft
      case Left(failure) => fail(s"expected a decodable draft, got ${failure.message}")

  test("a delayed emission round-trips its nested drafts in declaration order"):
    val scheduled: EventDraft =
      EventDraft.DelayedEmission(List(created, updated, deleted), Instant.ofEpochMilli(1234L))
    assertEquals(decodeOrFail(scheduled.asJson), scheduled)

  test("a delayed emission with an empty draft list round-trips as empty, not as a failure"):
    val scheduled: EventDraft = EventDraft.DelayedEmission(Nil, Instant.ofEpochMilli(1234L), "g", 3)
    assertEquals(decodeOrFail(scheduled.asJson), scheduled)

  test("a relative delayed emission round-trips its nested drafts"):
    val scheduled: EventDraft = EventDraft.DelayedEmissionAfter(List(created, deleted), 9000L)
    assertEquals(decodeOrFail(scheduled.asJson), scheduled)

  test("a cron schedule round-trips its nested drafts"):
    val scheduled: EventDraft =
      EventDraft.CronScheduled(
        List(created),
        Instant.ofEpochMilli(10L),
        60000L,
        Some(3),
        "nightly",
        1
      )
    assertEquals(decodeOrFail(scheduled.asJson), scheduled)

  test("nesting is recursive: a schedule carrying a schedule round-trips both levels"):
    val inner: EventDraft = EventDraft.DelayedEmissionAfter(List(created), 500L)
    val outer: EventDraft =
      EventDraft.DelayedEmission(List(inner, updated), Instant.ofEpochMilli(42L))
    assertEquals(decodeOrFail(outer.asJson), outer)

  test("nested order is preserved, not reversed by the fold that decodes the list"):
    val first: EventDraft = EventDraft.EntityDeleted(EntityName("task"), Ref("first"))
    val second: EventDraft = EventDraft.EntityDeleted(EntityName("task"), Ref("second"))
    val scheduled: EventDraft = EventDraft.DelayedEmission(List(first, second), Instant.EPOCH)
    decodeOrFail(scheduled.asJson) match
      case EventDraft.DelayedEmission(drafts, _, _, _) => assertEquals(drafts, List(first, second))
      case other => fail(s"expected a DelayedEmission, got $other")

  test("an unknown kind inside the nested list fails the whole schedule"):
    val json = Json.obj(
      "kind" -> Json.fromString("delayed.emission"),
      "drafts" -> Json.arr(Json.obj("kind" -> Json.fromString("banana.split"))),
      "runAt" -> Json.fromLong(1L)
    )
    decoder.decodeJson(json) match
      case Right(draft) => fail(s"expected the unknown nested kind to fail, got $draft")
      case Left(failure) => assert(clue(failure.message).contains("banana.split"))

  test("a nested draft missing its kind fails the whole schedule"):
    val json = Json.obj(
      "kind" -> Json.fromString("cron.scheduled"),
      "drafts" -> Json.arr(Json.obj("entity" -> Json.fromString("task"))),
      "firstRunAt" -> Json.fromLong(1L),
      "intervalMs" -> Json.fromLong(60000L)
    )
    assert(decoder.decodeJson(json).isLeft)

  test("the scope-grant ban survives nesting: a scheduled grant cannot be decoded"):
    // Decoding would re-mint the ScopeGrantProof; hiding it one level down inside a schedule must
    // not smuggle it past the top-level refusal.
    val json = Json.obj(
      "kind" -> Json.fromString("delayed.emission"),
      "drafts" -> Json.arr(Json.obj("kind" -> Json.fromString("scopes.granted"))),
      "runAt" -> Json.fromLong(1L)
    )
    decoder.decodeJson(json) match
      case Right(draft) => fail(s"expected the nested scope grant to be refused, got $draft")
      case Left(failure) =>
        assert(clue(failure.message).contains("scope-grant drafts cannot be deserialized"))

  test("a nested value that is not a JSON object fails rather than being skipped"):
    val json = Json.obj(
      "kind" -> Json.fromString("delayed.emission"),
      "drafts" -> Json.arr(Json.fromString("not-a-draft")),
      "runAt" -> Json.fromLong(1L)
    )
    val outcome: Either[DecodingFailure, EventDraft] = decoder.decodeJson(json)
    assert(clue(outcome).isLeft)
