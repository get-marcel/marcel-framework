package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.write.*
import munit.FunSuite

class EventDraftTypedSpec extends FunSuite:

  case class User(
      id: RefTo[User],
      createdAt: Instant,
      updatedAt: Instant,
      email: String
  ) extends Entity[User] derives MarcelCodec, MarcelEntity

  case class NewUser(email: String) derives MarcelCodec

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      ownerId: RefTo[User]
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  case class NewProject(name: String, ownerId: RefTo[User]) derives MarcelCodec

  // Input shape that swaps the entity's `RefTo[User]` for the wider `RefTarget[User]`,
  // letting the handler pass either a real ref or a tempid. The macro must accept this
  // divergence (it's the only relaxation of `=:=` allowed in `validateExactMatch`).
  case class NewProjectViaTemp(name: String, ownerId: RefTarget[User]) derives MarcelCodec

  test("createEntity[A](newValue) resolves entity name and encodes the data fields"):
    // No `refOverride` was passed: the macro mints an internal tempid and threads it through the
    // draft's `refOverride` so the preview's `entity.id` and any same-batch references stay
    // consistent. The previous "refOverride = None" semantic is now "refOverride = Some(Pending)"
    // — substitution still produces a single fresh UUIDv7 at append.
    val draft = EventDraft
      .createEntity[Project](NewProject(name = "Marcel", ownerId = RefTo("u-1")))
      .draft
    draft match
      case EventDraft.EntityCreated(en, d, refO) =>
        assertEquals(en, EntityName("project"))
        assertEquals(d("name"), "Marcel".asJson)
        assertEquals(d("ownerId"), "u-1".asJson)
        // Framework fields are NOT in the event payload — runtime owns them.
        assert(!d.contains("id"))
        assert(!d.contains("createdAt"))
        assert(!d.contains("updatedAt"))
        // refOverride is now always `Some(Pending(...))` when the caller passed nothing — the
        // auto-injected tempid links the preview's `entity.id` to the substituted ref at append.
        assert(refO.isDefined, "expected an auto-injected Pending refOverride, got None")
      case other => fail(s"expected EntityCreated, got: $other")

  test("createEntity with refOverride threads a Resolved RefTo[A] through"):
    val draft = EventDraft
      .createEntity[User](
        NewUser(email = "alice@x.com"),
        refOverride = Some(RefTarget.Resolved(RefTo[User]("u-alice")))
      )
      .draft
    draft match
      case EventDraft.EntityCreated(_, _, Some(RefTarget.Resolved(r))) =>
        // refOverride is `Option[RefTarget[?]]` — the existential drops the `User`
        // phantom, so compare on the underlying ref value.
        assertEquals(r.toRef, Ref("u-alice"))
      case other => fail(s"expected EntityCreated with Resolved refOverride, got: $other")

  case class Doc(
      id: RefTo[Doc],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      note: Option[String]
  ) extends Entity[Doc] derives MarcelCodec, MarcelEntity

  case class DocText(title: String, note: Option[String]) extends PatchShape[Doc]
      derives PatchSchema

  test("updateEntity clear round-trips: writer accepts, projection clears, decoder reads None"):
    val ed = MarcelEntity.of[Doc]
    val defs: Map[EntityName, EntityDef[?]] = Map(ed.name -> ed)
    val state: RawDb = Map(
      ed.name -> Map(
        Ref("d-1") -> Map(
          "id" -> Json.fromString("d-1"),
          "createdAt" -> Json.fromLong(0L),
          "updatedAt" -> Json.fromLong(0L),
          "title" -> Json.fromString("hello"),
          "note" -> Json.fromString("world")
        )
      )
    )
    val data = EventDraft.updateEntity(Patch.of[DocText](RefTo("d-1")).clear(_.note)) match
      case EventDraft.FieldUpdated(_, _, d, _) => d
      case other => fail(s"expected FieldUpdated, got: $other")
    val event = Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("e-1"), Instant.ofEpochMilli(1L), TxnId("t-1")),
      entity = ed.name,
      ref = Ref("d-1"),
      data = data,
      version = Version(1)
    )
    val result =
      Writer.validateBatch(defs, TypedDb.detached(state), List(event), allowSystemEntities = false)
    assert(result.isRight, s"writer should accept Json.Null clear on optional field, got: $result")
    val projected = Projection.applyEvent(state, event, defs)
    val doc = ed.decoder.decodeJson(Json.fromFields(projected(ed.name)(Ref("d-1")))).toOption.get
    assertEquals(doc.note, None, "projection must actually clear the optional field")
    assertEquals(doc.title, "hello", "untouched field must survive the patch")

  test("FieldUpdated preserves createdAt from the legacy key when the named key is absent"):
    val ed = MarcelEntity.of[Doc]
    val defs: Map[EntityName, EntityDef[?]] = Map(ed.name -> ed)
    // Row carries ONLY the legacy `_createdAt` key (no user-named `createdAt`) — e.g. state
    // not produced by `injectFrameworkOnCreate`. The update must fall back to the legacy key
    // instead of rewriting creation time to the event timestamp.
    val state: RawDb = Map(
      ed.name -> Map(
        Ref("d-1") -> Map(
          "id" -> Json.fromString("d-1"),
          EntityRecord.CreatedAtField -> Json.fromLong(42L),
          EntityRecord.UpdatedAtField -> Json.fromLong(42L),
          "title" -> Json.fromString("hello")
        )
      )
    )
    val event = Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("e-1"), Instant.ofEpochMilli(1000L), TxnId("t-1")),
      entity = ed.name,
      ref = Ref("d-1"),
      data = Map("title" -> Json.fromString("renamed")),
      version = Version(1)
    )
    val row = Projection.applyEvent(state, event, defs)(ed.name)(Ref("d-1"))
    assertEquals(row("createdAt"), Json.fromLong(42L), "createdAt must come from the legacy key")
    assertEquals(row(EntityRecord.CreatedAtField), Json.fromLong(42L))
    assertEquals(row("updatedAt"), Json.fromLong(1000L))

  test("deleteEntity resolves entity name and converts RefTo[A] to Ref"):
    val draft = EventDraft.deleteEntity(RefTo[Project]("p-1"))
    draft match
      case EventDraft.EntityDeleted(en, r) =>
        assertEquals(en, EntityName("project"))
        assertEquals(r, Ref("p-1"))
      case other => fail(s"expected EntityDeleted, got: $other")

  test("createEntity with RefTo.temp() emits a Pending refOverride"):
    val tempRef = RefTo.temp[User]()
    val draft = EventDraft
      .createEntity[User](NewUser(email = "alice@x.com"), refOverride = Some(tempRef))
      .draft
    draft match
      case EventDraft.EntityCreated(_, _, Some(_: RefTarget.Pending[?])) =>
        // Identity-by-object: the same TempRef instance round-trips through.
        // (We can only assert that it's a Pending — the inner TempRef is private.)
        assert(true)
      case other => fail(s"expected EntityCreated with Pending refOverride, got: $other")

  test("createEntity accepts RefTarget input field where entity has RefTo (resolved case)"):
    val draft = EventDraft
      .createEntity[Project](
        NewProjectViaTemp(name = "Marcel", ownerId = RefTarget.Resolved(RefTo[User]("u-1")))
      )
      .draft
    draft match
      case EventDraft.EntityCreated(_, d, _) =>
        // RefTarget.Resolved encodes as a plain string, indistinguishable from RefTo's encoding.
        assertEquals(d("ownerId"), "u-1".asJson)
      case other => fail(s"expected EntityCreated, got: $other")

  test("createEntity with RefTarget.Pending input encodes as the sentinel object"):
    val temp = RefTo.temp[User]()
    val draft = EventDraft
      .createEntity[Project](NewProjectViaTemp(name = "Marcel", ownerId = temp))
      .draft
    draft match
      case EventDraft.EntityCreated(_, d, _) =>
        // Pending serializes as `{"$marcelTempRef": "<sentinelId>"}` — TempidSubstitution
        // detects this object shape and rewrites it to a plain string before persistence.
        val ownerJson = d("ownerId")
        val obj = ownerJson.asObject.getOrElse(fail(s"expected sentinel object, got $ownerJson"))
        assert(
          obj.contains(RefTarget.SentinelKey),
          s"expected sentinel key '${RefTarget.SentinelKey}', got keys: ${obj.keys.toList}"
        )
      case other => fail(s"expected EntityCreated, got: $other")

  test("RefTo.temp() returns a fresh tempid each call (no collision)"):
    val a = RefTo.temp[User]()
    val b = RefTo.temp[User]()
    (a, b) match
      case (RefTarget.Pending(ta), RefTarget.Pending(tb)) =>
        assert(ta ne tb, "two RefTo.temp[User]() calls must produce distinct tempids")
      case other => fail(s"expected two Pending, got: $other")

  // Compile-time rejection of framework fields on the input shape
  // The agent occasionally writes `NewUser(id, createdAt, email)` after copy-pasting an
  // entity shape. The previous error "fields not declared on User (or that are framework-
  // managed)" reads as "you typo'd a field name", nudging toward rename. The split makes
  // the right fix obvious: delete the field, the runtime owns it.

  test("rejects NewItem declaring framework field `id`"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class NewItem(id: RefTo[Item], name: String) derives Codec.AsObject

      val _ = EventDraft.createEntity[Item](NewItem(RefTo("x"), "y"))
    """)
    assert(errors.nonEmpty, "expected the macro to reject NewItem with `id` field")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("cannot declare framework-managed fields"),
      s"error should split out the framework-field case, got: $msg"
    )
    assert(msg.contains("id"), s"error should name the offending field, got: $msg")
    assert(
      msg.contains("Remove them from NewItem"),
      s"error should suggest removal (not rename), got: $msg"
    )

  test("rejects NewItem declaring all three framework fields"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class NewItem(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives Codec.AsObject

      val _ = EventDraft.createEntity[Item](NewItem(RefTo("x"), Instant.EPOCH, Instant.EPOCH, "y"))
    """)
    assert(errors.nonEmpty, "expected the macro to reject NewItem with all framework fields")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("id") && msg.contains("createdAt") && msg.contains("updatedAt"),
      s"error should list every framework field present, got: $msg"
    )

  test("rejects NewItem with genuine extra field via the dataExtras path"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class NewItem(name: String, nope: String) derives Codec.AsObject

      val _ = EventDraft.createEntity[Item](NewItem("y", "z"))
    """)
    assert(errors.nonEmpty, "expected the macro to reject NewItem with extra field")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("not declared on Item") && msg.contains("nope"),
      s"error should name the extra field via the data-extras path, got: $msg"
    )
    // Make sure we did NOT route this through the framework-fields branch.
    assert(
      !msg.contains("framework-managed"),
      s"genuine extra field should not surface as framework-managed, got: $msg"
    )

  test("createEntity drops null fields from the encoded payload"):
    case class WithOpt(
        id: RefTo[WithOpt],
        createdAt: Instant,
        updatedAt: Instant,
        name: String,
        note: Option[String]
    ) extends Entity[WithOpt] derives MarcelCodec, MarcelEntity
    case class NewWithOpt(name: String, note: Option[String]) derives MarcelCodec

    val draft = EventDraft
      .createEntity[WithOpt](NewWithOpt(name = "x", note = None))
      .draft
    draft match
      case EventDraft.EntityCreated(_, d, _) =>
        // `encodeAsMap` strips nulls so absent options don't show up as "field: null" in the log.
        assert(!d.contains("note"))
        assertEquals(d("name"), "x".asJson)
      case other => fail(s"expected EntityCreated, got: $other")

  // RefTarget.toPreviewRefTo / RefTarget.previewIdAndDraftOverride
  //
  // The two helpers `EventDraftMacro` wires into every `createEntity` expansion: they decide the
  // `id` a caller reads off `Created(entity, draft)` and the `refOverride` the draft carries, and
  // the whole same-batch forward-reference trick depends on those two being the SAME identity.

  test("toPreviewRefTo returns a resolved target's ref unchanged"):
    val target: RefTarget[User] = RefTarget.Resolved(RefTo[User]("u-1"))
    assertEquals(RefTarget.toPreviewRefTo(target), RefTo[User]("u-1"))

  test("toPreviewRefTo exposes a pending target's sentinel id as the preview ref"):
    val pending = RefTo.temp[User]()
    pending match
      case RefTarget.Pending(temp) =>
        assertEquals(RefTarget.toPreviewRefTo(pending).value, temp.sentinelId)
      case other => fail(s"expected RefTo.temp() to mint a Pending, got $other")

  test("toPreviewRefTo keeps distinct tempids distinct"):
    val first = RefTo.temp[User]()
    val second = RefTo.temp[User]()
    assertNotEquals(RefTarget.toPreviewRefTo(first), RefTarget.toPreviewRefTo(second))

  test("previewIdAndDraftOverride passes a caller-supplied resolved ref through untouched"):
    val supplied: RefTarget[User] = RefTarget.Resolved(RefTo[User]("u-1"))
    assertEquals(
      RefTarget.previewIdAndDraftOverride(Some(supplied)),
      (RefTo[User]("u-1"), Some(supplied))
    )

  test("previewIdAndDraftOverride passes a caller-supplied tempid through untouched"):
    val supplied = RefTo.temp[User]()
    val (previewId, refOverride) = RefTarget.previewIdAndDraftOverride(Some(supplied))
    assertEquals(refOverride, Some(supplied))
    assertEquals(previewId, RefTarget.toPreviewRefTo(supplied))

  test("previewIdAndDraftOverride mints a tempid when the caller supplies none"):
    val (previewId, refOverride) = RefTarget.previewIdAndDraftOverride[User](None)
    refOverride match
      case Some(RefTarget.Pending(temp)) => assertEquals(previewId.value, temp.sentinelId)
      case other => fail(s"expected a freshly minted Pending override, got $other")

  test("previewIdAndDraftOverride's preview id and override are the same identity"):
    val (previewId, refOverride) = RefTarget.previewIdAndDraftOverride[User](None)
    assertEquals(refOverride.map(RefTarget.toPreviewRefTo), Some(previewId))

  test("previewIdAndDraftOverride mints a fresh id on every call with None"):
    val first = RefTarget.previewIdAndDraftOverride[User](None)._1
    val second = RefTarget.previewIdAndDraftOverride[User](None)._1
    assertNotEquals(first, second)
