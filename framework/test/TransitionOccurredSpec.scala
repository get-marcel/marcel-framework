package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.core.*
import marcel.events.*
import marcel.events.TransitionOccurred
import munit.FunSuite

/** `TransitionOccurred.eventTypeFor` / `metaFor` — the two pure functions that decide WHICH event
  * type a workflow transition publishes and how it is carried.
  *
  * The event type is the subscription key: `OnTransition` builds its `AppEventMeta` from `metaFor`
  * at construction and the runtime emits under the same name when it persists a transition. A
  * change in this rendering silently disconnects every reaction (the handler subscribes to a name
  * nothing emits), which is exactly the failure `OnTransition`'s constructor check cannot see —
  * hence a direct test on the string.
  */
class TransitionOccurredSpec extends FunSuite:

  private val ticket = EntityName("ticket")
  private val ref = Ref("01890f4c-0000-7000-8000-000000000001")

  test("eventTypeFor renders the reserved __marcel.transition.<entity>.<transition> name") {
    assertEquals(
      TransitionOccurred.eventTypeFor(ticket, "approve"),
      "__marcel.transition.ticket.approve"
    )
  }

  test("eventTypeFor keeps parallel edges of the same entity apart") {
    // Splitting `cancel` into `customer-cancel`/`admin-cancel` must yield distinct event types —
    // otherwise a reaction to one fires on the other.
    assertNotEquals(
      TransitionOccurred.eventTypeFor(ticket, "customer-cancel"),
      TransitionOccurred.eventTypeFor(ticket, "admin-cancel")
    )
    assertEquals(
      TransitionOccurred.eventTypeFor(ticket, "customer-cancel"),
      "__marcel.transition.ticket.customer-cancel"
    )
  }

  test("eventTypeFor keeps the same transition name on different entities apart") {
    assertNotEquals(
      TransitionOccurred.eventTypeFor(ticket, "approve"),
      TransitionOccurred.eventTypeFor(EntityName("invoice"), "approve")
    )
  }

  test("metaFor publishes under exactly the eventTypeFor name") {
    assertEquals(
      TransitionOccurred.metaFor(ticket, "approve").eventType,
      TransitionOccurred.eventTypeFor(ticket, "approve")
    )
  }

  test("metaFor extracts the transitioned row as the event's only job context") {
    val meta = TransitionOccurred.metaFor(ticket, "approve")
    assertEquals(meta.extractContext(TransitionOccurred(ticket, ref, "approve")), List(ref))
  }

  test("metaFor encodes the entity, ref and transition of the event it is given") {
    val meta = TransitionOccurred.metaFor(ticket, "approve")
    assertEquals(
      meta.encoder(TransitionOccurred(ticket, ref, "approve")),
      Json.obj(
        "entity" -> "ticket".asJson,
        "ref" -> ref.value.asJson,
        "transition" -> "approve".asJson
      )
    )
  }

  test("metaFor round-trips an event through its own encoder and decoder") {
    val meta = TransitionOccurred.metaFor(ticket, "approve")
    val event = TransitionOccurred(ticket, ref, "approve")
    assertEquals(meta.decoder.decodeJson(meta.encoder(event)), Right(event))
  }

  test("metaFor's decoder rejects a payload that is missing a field") {
    val meta = TransitionOccurred.metaFor(ticket, "approve")
    val incomplete = Json.obj("entity" -> "ticket".asJson, "ref" -> ref.value.asJson)
    meta.decoder.decodeJson(incomplete) match
      case Left(failure) => assert(failure.getMessage.contains("transition"), failure.getMessage)
      case Right(decoded) => fail(s"expected a decoding failure, got $decoded")
  }

  test("metaFor's codec is keyed by nothing but the event type: the payload carries the edge") {
    // The meta is per-(entity, transition), but its encoder/decoder are the companion's generic
    // ones — a meta built for one edge still encodes an event that names another. The event type
    // (not the payload) is what routes the dispatch, so this is the intended split.
    val approveMeta = TransitionOccurred.metaFor(ticket, "approve")
    val rejected = TransitionOccurred(ticket, ref, "reject")
    assertEquals(
      approveMeta.encoder(rejected).hcursor.get[String]("transition"),
      Right("reject")
    )
  }

  test("an event drafted with metaFor lands as AppEventProduced under the transition event type") {
    given AppEventMeta[TransitionOccurred] = TransitionOccurred.metaFor(ticket, "approve")
    val event = TransitionOccurred(ticket, ref, "approve")
    assertEquals(
      AppEvent.toDraft(event),
      EventDraft.AppEventProduced(
        eventType = "__marcel.transition.ticket.approve",
        payload = Json.obj(
          "entity" -> "ticket".asJson,
          "ref" -> ref.value.asJson,
          "transition" -> "approve".asJson
        ),
        context = List(ref)
      )
    )
  }
