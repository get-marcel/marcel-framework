package marcel.test

import java.time.Instant

import io.circe.{Codec, Json}
import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.read.*
import marcel.sync.*
import marcel.values.*
import marcel.write.*
import munit.FunSuite

/** Covers the entity-as-value API:
  *   - `X.create(NewX(...))` via `MarcelEntityCompanion[X]` → returns `Created[X]`.
  *   - `EventDraft.createEntity[X](NewX(...))` returns `Created[X]` (preview + draft).
  *   - `entity.update(_.copy(...))` → returns `Updated[X]` with a runtime-diffed FieldUpdated.
  *   - `entity.delete` → returns the EntityDeleted draft.
  */
class EntityValueApiSpec extends FunSuite:

  case class User(
      id: RefTo[User],
      createdAt: Instant,
      updatedAt: Instant,
      email: String,
      name: String,
      active: Boolean
  ) extends Entity[User] derives MarcelCodec, MarcelEntity

  object User extends MarcelEntityCompanion[User]

  case class NewUser(email: String, name: String, active: Boolean) derives Codec.AsObject

  case class Room(
      id: RefTo[Room],
      createdAt: Instant,
      updatedAt: Instant,
      name: NonEmptyString,
      capacity: PositiveInt,
      guests: NonNegativeInt
  ) extends Entity[Room] derives MarcelCodec, MarcelEntity

  object Room extends MarcelEntityCompanion[Room]:
    private val MustNotExceedCapacity =
      ValidationCode.custom("MUST_NOT_EXCEED_CAPACITY", app.Copy.atMostGuests)

    given MarcelValidator[Room] =
      MarcelValidator[Room] { value =>
        if value.guests.value <= value.capacity.value then Nil
        else
          List(
            ValidationError.Field(
              "guests",
              MustNotExceedCapacity,
              MustNotExceedCapacity.args("max" -> value.capacity.value)
            )
          )
      }

  case class NewRoom(name: NonEmptyString, capacity: PositiveInt, guests: NonNegativeInt)
      derives Codec.AsObject

  case class Item(
      id: RefTo[Item],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      ownerId: RefTo[User]
  ) extends Entity[Item] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  object Item extends MarcelEntityCompanion[Item]

  case class NewItem(name: String, ownerId: RefTo[User]) derives Codec.AsObject

  // Entity with an optional field — exercises the Some↔None diff path.
  case class Note(
      id: RefTo[Note],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      body: Option[String]
  ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  // Entity with a sealed enum field — exercises the diff on a typed-string column.
  enum Status derives EnumCodec:
    case Open, InProgress, Closed

  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      status: Status,
      ownerId: RefTo[User]
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  // Input shape that widens `ownerId` from `RefTo[User]` to `RefTarget[User]` so a parent +
  // child create can flow through `Item.create(NewItemViaTemp(..., ownerId = tempUser))`.
  // Exercises the preview's `RefTarget[E] → RefTo[E]` conversion path in the macro.
  case class NewItemViaTemp(name: String, ownerId: RefTarget[User]) derives Codec.AsObject

  // Input shape with `Option[RefTarget[User]]` — exercises the Option variant of the
  // same conversion path.
  case class NewItemMaybeRefTarget(name: String, optionalOwnerId: Option[RefTarget[User]])
      derives Codec.AsObject

  // Entity with an optional ref so the option-wrapped input shape above type-checks.
  case class OptionalItem(
      id: RefTo[OptionalItem],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      optionalOwnerId: Option[RefTo[User]]
  ) extends Entity[OptionalItem] derives MarcelCodec, MarcelEntity:
    def optionalOwner(using db: TypedDb[Any]): Option[User] = optionalOwnerId.resolve

  // X.create(NewX) — companion shortcut via MarcelEntityCompanion[X]

  test("X.create(NewX) returns Created(preview, draft) with typed entity"):
    val Created(preview, draft) =
      User.create(NewUser(email = "a@b.c", name = "Alice", active = true))

    // The preview is a fully-typed User: forward accessors work, fields are populated.
    assertEquals(preview.email, "a@b.c")
    assertEquals(preview.name, "Alice")
    assertEquals(preview.active, true)
    // Framework fields: the id is a tempid string (non-empty); timestamps are the deterministic
    // `Created.PlaceholderTimestamp` sentinel — the runtime stamps real ones from the envelope.
    assert(preview.id.value.nonEmpty, "preview.id should carry a tempid sentinel")
    assertEquals(preview.createdAt, Created.PlaceholderTimestamp)
    assertEquals(preview.updatedAt, Created.PlaceholderTimestamp)

    // The draft is an EntityCreated with the expected payload.
    draft match
      case EventDraft.EntityCreated(en, data, _) =>
        assertEquals(en, EntityName("user"))
        assertEquals(data("email"), "a@b.c".asJson)
        assertEquals(data("name"), "Alice".asJson)
        assertEquals(data("active"), true.asJson)
      case other => fail(s"expected EntityCreated, got: $other")

  test("X.create preview timestamps are deterministic — no wall-clock read in the expansion"):
    // Regression: the macro used to splice a raw `System.currentTimeMillis()` for the preview's
    // createdAt/updatedAt, bypassing the ports.clock port the framework introduced for replay/test
    // determinism. The preview must carry the epoch sentinel so two creates at different wall
    // times produce identical timestamps, and any code that mistakenly persists a preview
    // timestamp fails loudly (1970) instead of passing with a plausible wall-clock value.
    val Created(first, _) = User.create(NewUser(email = "a@b.c", name = "Alice", active = true))
    Thread.sleep(2) // ensure wall clock moved between the two expansions running
    val Created(second, _) = User.create(NewUser(email = "d@e.f", name = "Bob", active = false))
    assertEquals(first.createdAt, Created.PlaceholderTimestamp)
    assertEquals(first.updatedAt, Created.PlaceholderTimestamp)
    assertEquals(second.createdAt, first.createdAt)
    assertEquals(second.updatedAt, first.updatedAt)

  test("X.create auto-injects a tempid; preview.id matches draft.refOverride sentinel"):
    val Created(preview, draft) =
      User.create(NewUser(email = "a@b.c", name = "Alice", active = true))
    draft match
      case EventDraft.EntityCreated(_, _, Some(RefTarget.Pending(temp))) =>
        // The preview's id IS the same sentinel the draft's refOverride carries — substitution
        // will rewrite both to the same final UUIDv7 ref at append.
        assertEquals(preview.id.value, temp.sentinelId)
      case other =>
        fail(s"expected EntityCreated with auto-injected Pending refOverride, got: $other")

  test("X.create with explicit refOverride threads the caller-supplied ref"):
    val tempRef = RefTo.temp[User]()
    val Created(preview, draft) = User.create(
      NewUser(email = "a@b.c", name = "Alice", active = true),
      refOverride = Some(tempRef)
    )
    // Both the preview and the draft must carry the SAME tempid — the macro extracts the
    // sentinel from `tempRef` once and uses it in both slots.
    draft match
      case EventDraft.EntityCreated(_, _, Some(RefTarget.Pending(temp))) =>
        assertEquals(preview.id.value, temp.sentinelId)
      case other => fail(s"expected EntityCreated with the caller's tempid, got: $other")

  test("X.create with refOverride = Resolved threads the concrete ref"):
    val resolved = RefTo[User]("u-alice")
    val Created(preview, _) = User.create(
      NewUser(email = "a@b.c", name = "Alice", active = true),
      refOverride = Some(RefTarget.Resolved(resolved))
    )
    assertEquals(preview.id.value, "u-alice")

  test("X.createValidated returns Created when the entity object validator passes"):
    val result = Room.createValidated(
      NewRoom(
        name = NonEmptyString.unsafe("Dinner"),
        capacity = PositiveInt.unsafe(4),
        guests = NonNegativeInt.unsafe(2)
      )
    )

    result match
      case Right(Created(preview, EventDraft.EntityCreated(entity, data, _))) =>
        assertEquals(entity, EntityName("room"))
        assertEquals(preview.capacity.value, 4)
        assertEquals(data("guests"), Json.fromInt(2))
      case other => fail(s"expected valid Created, got: $other")

  test("X.createValidated returns object validation errors before emitting a draft"):
    val result = Room.createValidated(
      NewRoom(
        name = NonEmptyString.unsafe("Dinner"),
        capacity = PositiveInt.unsafe(2),
        guests = NonNegativeInt.unsafe(3)
      )
    )

    result match
      case Left(errors) =>
        assertEquals(errors.map(_.code.value), List("MUST_NOT_EXCEED_CAPACITY"))
        errors.head match
          case ValidationError.Field(_, _, message) =>
            assertEquals(marcel.i18n.Messages.source(message), "At most 2 guests")
          case other => fail(s"expected field validation error, got: $other")
      case other => fail(s"expected validation errors, got: $other")

  test("EventDraft.createEntity.validated exposes the same object validation hook"):
    val result = EventDraft
      .createEntity[Room]
      .validated(
        NewRoom(
          name = NonEmptyString.unsafe("Dinner"),
          capacity = PositiveInt.unsafe(2),
          guests = NonNegativeInt.unsafe(3)
        )
      )

    assertEquals(result.left.map(_.map(_.code.value)), Left(List("MUST_NOT_EXCEED_CAPACITY")))

  // entity.update(_.copy(...)) — in-place update via runtime diff

  private val sampleUser: User = User(
    id = RefTo[User]("u-1"),
    createdAt = Instant.ofEpochMilli(1_700_000_000_000L),
    updatedAt = Instant.ofEpochMilli(1_700_000_000_000L),
    email = "a@b.c",
    name = "Alice",
    active = true
  )

  test("entity.update(_.copy(field = newValue)) emits only the changed field"):
    val Updated(after, draft) = sampleUser.update(_.copy(name = "Renamed"))
    assertEquals(after.name, "Renamed")
    // The other fields are unchanged on the preview.
    assertEquals(after.email, "a@b.c")
    assertEquals(after.active, true)
    draft match
      case EventDraft.FieldUpdated(en, ref, data, _) =>
        assertEquals(en, EntityName("user"))
        assertEquals(ref, Ref("u-1"))
        assertEquals(data, Map("name" -> "Renamed".asJson))
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update(identity) produces an empty patch"):
    val Updated(after, draft) = sampleUser.update(identity)
    assertEquals(after, sampleUser)
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data, Map.empty[String, Json])
      case other => fail(s"expected FieldUpdated with empty data, got: $other")

  test("entity.update over multiple fields emits a multi-key patch"):
    val Updated(after, draft) =
      sampleUser.update(_.copy(name = "A2", email = "b@b.c", active = false))
    assertEquals(after.name, "A2")
    assertEquals(after.email, "b@b.c")
    assertEquals(after.active, false)
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data.keySet, Set("name", "email", "active"))
        assertEquals(data("name"), "A2".asJson)
        assertEquals(data("email"), "b@b.c".asJson)
        assertEquals(data("active"), false.asJson)
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update strips framework fields even if the transform mutates them"):
    // A malformed transform that touches framework fields shouldn't sneak past — the runtime
    // owns id/createdAt/updatedAt and the patch must be free of them.
    val Updated(_, draft) =
      sampleUser.update(_.copy(updatedAt = Instant.EPOCH, createdAt = Instant.EPOCH))
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assert(!data.contains("updatedAt"), s"updatedAt leaked into patch: $data")
        assert(!data.contains("createdAt"), s"createdAt leaked into patch: $data")
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update accepts conditional transforms (not just .copy)"):
    val Updated(after, draft) = sampleUser.update { u =>
      if u.active then u.copy(name = u.name + " (active)")
      else u.copy(name = u.name + " (inactive)")
    }
    assertEquals(after.name, "Alice (active)")
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data, Map("name" -> "Alice (active)".asJson))
      case other => fail(s"expected FieldUpdated, got: $other")

  // entity.update — Option[T] field transitions (Some↔None must round-trip)

  private val noteWithBody: Note = Note(
    id = RefTo[Note]("n-1"),
    createdAt = Instant.EPOCH,
    updatedAt = Instant.EPOCH,
    title = "hello",
    body = Some("world")
  )

  private val noteWithoutBody: Note = noteWithBody.copy(body = None)

  test("entity.update(_.copy(field = None)) emits Json.Null for an Option[T] field clearing"):
    val Updated(after, draft) = noteWithBody.update(_.copy(body = None))
    assertEquals(after.body, None)
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        // The key MUST be present (otherwise projection would keep the old `Some(...)` value)
        // AND it MUST carry an explicit null (so the projection writes the clear into the
        // instance map and the decoder reads it back as None).
        assert(data.contains("body"), s"expected `body` in patch with Json.Null, got: $data")
        assertEquals(data("body"), Json.Null)
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update(_.copy(field = Some(newValue))) on a previously-None field adds the field"):
    val Updated(after, draft) = noteWithoutBody.update(_.copy(body = Some("hello")))
    assertEquals(after.body, Some("hello"))
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data, Map("body" -> "hello".asJson))
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update Some(a) → Some(b) on an Option field emits the new value"):
    val Updated(after, draft) = noteWithBody.update(_.copy(body = Some("renamed")))
    assertEquals(after.body, Some("renamed"))
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data, Map("body" -> "renamed".asJson))
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update Some(a) → Some(a) on an Option field produces no patch entry"):
    val Updated(_, draft) = noteWithBody.update(_.copy(body = Some("world")))
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data, Map.empty[String, Json])
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update None → None on an Option field produces no patch entry"):
    val Updated(_, draft) = noteWithoutBody.update(_.copy(body = None))
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data, Map.empty[String, Json])
      case other => fail(s"expected FieldUpdated, got: $other")

  test("clearing patch round-trips through validateBatch (writer accepts Json.Null for optional)"):
    // The writer rejects Json.Null on required fields (TypeMismatch) but accepts it on optional
    // fields as the "clear" signal. This test wires up the actual writer to prove the contract.
    val ed = MarcelEntity.of[Note]
    val defs: Map[EntityName, EntityDef[?]] = Map(ed.name -> ed)
    val state: RawDb = Map(
      ed.name -> Map(
        Ref("n-1") -> Map(
          "id" -> Json.fromString("n-1"),
          "createdAt" -> Json.fromLong(0L),
          "updatedAt" -> Json.fromLong(0L),
          "title" -> Json.fromString("hello"),
          "body" -> Json.fromString("world")
        )
      )
    )
    val event = Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("e-1"), Instant.ofEpochMilli(1L), TxnId("t-1")),
      entity = ed.name,
      ref = Ref("n-1"),
      data = Map("body" -> Json.Null),
      version = Version(1)
    )
    val result =
      Writer.validateBatch(defs, TypedDb.detached(state), List(event), allowSystemEntities = false)
    assert(result.isRight, s"writer should accept Json.Null for optional field, got: $result")
    // Projection applies the patch and the decoder reads back `None`.
    val projected = Projection.applyEvent(state, event, defs)
    val instance = projected(ed.name)(Ref("n-1"))
    val note = ed.decoder.decodeJson(Json.fromFields(instance)).toOption.get
    assertEquals(note.body, None)

  // entity.delete — sugar for EventDraft.deleteEntity[A](entity.id)

  test("entity.delete returns an EntityDeleted draft targeting entity.id"):
    val draft = sampleUser.delete
    draft match
      case EventDraft.EntityDeleted(en, ref) =>
        assertEquals(en, EntityName("user"))
        assertEquals(ref, Ref("u-1"))
      case other => fail(s"expected EntityDeleted, got: $other")

  // Cross-entity composition: parent.create + child uses parent.id as a forward ref

  test("preview.id flows as a forward reference into a sibling create in the same batch"):
    val Created(user, userDraft) =
      User.create(NewUser(email = "a@b.c", name = "Alice", active = true))
    val Created(_, itemDraft) =
      Item.create(NewItem(name = "first", ownerId = user.id))

    // The item draft's `ownerId` payload should serialize as a plain string — `RefTo[User]`'s
    // encoder doesn't know it's a tempid, it just emits the underlying String. But because the
    // string IS the tempid sentinel, `TempidSubstitution.collect` would walk this batch and
    // resolve both `userDraft.refOverride` AND `itemDraft.data("ownerId")` to the same Ref.
    // This test asserts the prerequisite: same sentinel in both places, so substitution can
    // do its job at append.
    val userSentinel = userDraft match
      case EventDraft.EntityCreated(_, _, Some(RefTarget.Pending(t))) => t.sentinelId
      case other => fail(s"expected Pending refOverride on user draft, got: $other")
    val itemOwnerJson = itemDraft match
      case EventDraft.EntityCreated(_, data, _) => data("ownerId")
      case other => fail(s"expected EntityCreated on item draft, got: $other")
    // The `ownerId` field in NewItem is `RefTo[User]`, which encodes as a plain string — and the
    // string IS the user's tempid sentinel, since we passed `user.id` through.
    assertEquals(itemOwnerJson, Json.fromString(userSentinel))

  test("TempidSubstitution actually resolves Created.entity.id forward references end-to-end"):
    // The previous test only asserted that the sentinel matches in both slots. This one runs
    // TempidSubstitution.collect/rewrite for real and asserts both events end up with the SAME
    // resolved Ref — proving the parent/child link survives the substitution pass.
    val Created(user, userDraft) =
      User.create(NewUser(email = "a@b.c", name = "Alice", active = true))
    val Created(_, itemDraft) =
      Item.create(NewItem(name = "first", ownerId = user.id))

    val sentinels = TempidSubstitution.collect(List(userDraft, itemDraft))
    assert(sentinels.nonEmpty, "expected at least one tempid sentinel in the batch")
    // Mint a deterministic ref for each sentinel and rewrite the batch.
    val mints = sentinels.zipWithIndex.map { case (s, i) => s -> Ref(s"resolved-$i") }.toMap
    val rewritten = TempidSubstitution.rewrite(List(userDraft, itemDraft), mints)

    val (userResolvedRef, itemOwnerRef) = rewritten match
      case List(
            EventDraft.EntityCreated(_, _, Some(RefTarget.Resolved(uRef))),
            EventDraft.EntityCreated(_, data, _)
          ) =>
        val ownerJson = data("ownerId")
        val ownerStr = ownerJson.asString.getOrElse(
          fail(s"expected ownerId to be a string post-substitution, got: $ownerJson")
        )
        (uRef.toRef, Ref(ownerStr))
      case other => fail(s"unexpected rewritten batch: $other")
    assertEquals(
      userResolvedRef,
      itemOwnerRef,
      "after substitution, the user's resolved ref must equal the item's ownerId ref"
    )

  // entity.update — coverage for ref + enum fields

  private val sampleTask: Task = Task(
    id = RefTo[Task]("t-1"),
    createdAt = Instant.EPOCH,
    updatedAt = Instant.EPOCH,
    title = "fix bug",
    status = Status.Open,
    ownerId = RefTo[User]("u-1")
  )

  test("entity.update on a RefTo field emits the new ref string"):
    val newOwner = RefTo[User]("u-2")
    val Updated(after, draft) = sampleTask.update(_.copy(ownerId = newOwner))
    assertEquals(after.ownerId, newOwner)
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        // RefTo[E] encodes as a plain string — the patch carries the underlying ref value.
        assertEquals(data, Map("ownerId" -> "u-2".asJson))
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update on a sealed enum field emits the new case name as a string"):
    val Updated(after, draft) = sampleTask.update(_.copy(status = Status.Closed))
    assertEquals(after.status, Status.Closed)
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        // EnumCodec encodes sealed enum cases as plain strings (the case name).
        assertEquals(data, Map("status" -> "Closed".asJson))
      case other => fail(s"expected FieldUpdated, got: $other")

  test("entity.update preserves entity.id and entity.createdAt on the returned preview"):
    // The preview is `transform(entity)` — unless the user explicitly copies these, the
    // original id/createdAt flow through. `updatedAt` reflects whatever the transform did
    // (the patch stripped it anyway; the runtime stamps the real value at append).
    val originalId = sampleTask.id
    val originalCreatedAt = sampleTask.createdAt
    val Updated(after, _) = sampleTask.update(_.copy(title = "fixed"))
    assertEquals(after.id, originalId, "Updated.entity.id should match the input entity")
    assertEquals(
      after.createdAt,
      originalCreatedAt,
      "Updated.entity.createdAt should match the input entity"
    )

  // Created preview — RefTarget[E] → RefTo[E] conversion for input shape divergence

  test("Created preview converts NewX.ownerId: RefTarget[User] (Resolved) to RefTo[User]"):
    val resolvedOwner = RefTo[User]("u-real")
    val Created(item, _) =
      EventDraft.createEntity[Item](
        NewItemViaTemp(name = "x", ownerId = RefTarget.Resolved(resolvedOwner))
      )
    // The preview's `ownerId` is the entity's declared `RefTo[User]`, derived from
    // RefTarget.Resolved → the underlying ref string.
    assertEquals(item.ownerId, resolvedOwner)

  test("Created preview converts NewX.ownerId: RefTarget[User] (Pending) to RefTo[User]"):
    val tempOwner = RefTo.temp[User]()
    val pendingSentinel = tempOwner match
      case RefTarget.Pending(t) => t.sentinelId
      case other => fail(s"expected Pending, got: $other")
    val Created(item, _) =
      EventDraft.createEntity[Item](NewItemViaTemp(name = "x", ownerId = tempOwner))
    // The preview's `ownerId` is the tempid sentinel wrapped as RefTo[User] — same identity
    // that TempidSubstitution will see in the encoded draft data.
    assertEquals(item.ownerId.value, pendingSentinel)

  test("Created preview converts Option[RefTarget[User]] to Option[RefTo[User]]"):
    val tempOwner = RefTo.temp[User]()
    val pendingSentinel = tempOwner match
      case RefTarget.Pending(t) => t.sentinelId
      case other => fail(s"expected Pending, got: $other")
    val Created(item, _) =
      EventDraft.createEntity[OptionalItem](
        NewItemMaybeRefTarget(name = "x", optionalOwnerId = Some(tempOwner))
      )
    // The preview's `optionalOwnerId` lifts the converted RefTo back into Some(...).
    assertEquals(item.optionalOwnerId.map(_.value), Some(pendingSentinel))

  test("Created preview keeps None when Option[RefTarget[User]] input is None"):
    val Created(item, _) =
      EventDraft.createEntity[OptionalItem](
        NewItemMaybeRefTarget(name = "x", optionalOwnerId = None)
      )
    assertEquals(item.optionalOwnerId, None)

  // Writer: Json.Null is the "clear" signal on optional fields; required fields still reject

  test("writer rejects Json.Null on a REQUIRED field (regression guard for the .update fix)"):
    // The Some↔None handling in `.update` opened a path for Json.Null to land in FieldUpdated
    // payloads. Required fields must continue to reject — otherwise an `entity.update(_.copy(...))`
    // that somehow zeroed a required column would silently corrupt the row on read.
    val ed = MarcelEntity.of[User]
    val defs: Map[EntityName, EntityDef[?]] = Map(ed.name -> ed)
    val state: RawDb = Map(
      ed.name -> Map(
        Ref("u-1") -> Map(
          "id" -> Json.fromString("u-1"),
          "createdAt" -> Json.fromLong(0L),
          "updatedAt" -> Json.fromLong(0L),
          "email" -> Json.fromString("a@b.c"),
          "name" -> Json.fromString("Alice"),
          "active" -> Json.fromBoolean(true)
        )
      )
    )
    val event = Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("e-1"), Instant.ofEpochMilli(1L), TxnId("t-1")),
      entity = ed.name,
      ref = Ref("u-1"),
      data = Map("name" -> Json.Null), // `name` is required (String)
      version = Version(1)
    )
    val result =
      Writer.validateBatch(defs, TypedDb.detached(state), List(event), allowSystemEntities = false)
    assert(
      result.isLeft,
      s"writer must reject Json.Null on a required String field, got: $result"
    )
    result.left.foreach { err =>
      assert(
        err.isInstanceOf[WriterError.TypeMismatch],
        s"expected TypeMismatch, got: ${err.getClass.getSimpleName}"
      )
    }

  test("entity.update clearing an Option[RefTo[E]] field emits Json.Null and round-trips"):
    // Combines the two paths the fix touched: Some(refTo) → None on an Option-typed REF field
    // (distinct from the Option[String] case because FieldDef.Ref has its own checkType branch).
    val itemWithOwner = OptionalItem(
      id = RefTo[OptionalItem]("oi-1"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      name = "x",
      optionalOwnerId = Some(RefTo[User]("u-1"))
    )
    val Updated(after, draft) = itemWithOwner.update(_.copy(optionalOwnerId = None))
    assertEquals(after.optionalOwnerId, None)
    draft match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data, Map("optionalOwnerId" -> Json.Null))
      case other => fail(s"expected FieldUpdated, got: $other")

    // End-to-end: writer accepts + projection writes null + decoder reads None.
    val ed = MarcelEntity.of[OptionalItem]
    val defs: Map[EntityName, EntityDef[?]] = Map(ed.name -> ed)
    val state: RawDb = Map(
      ed.name -> Map(
        Ref("oi-1") -> Map(
          "id" -> Json.fromString("oi-1"),
          "createdAt" -> Json.fromLong(0L),
          "updatedAt" -> Json.fromLong(0L),
          "name" -> Json.fromString("x"),
          "optionalOwnerId" -> Json.fromString("u-1")
        )
      )
    )
    val event = Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("e-1"), Instant.ofEpochMilli(1L), TxnId("t-1")),
      entity = ed.name,
      ref = Ref("oi-1"),
      data = Map("optionalOwnerId" -> Json.Null),
      version = Version(1)
    )
    val result =
      Writer.validateBatch(defs, TypedDb.detached(state), List(event), allowSystemEntities = false)
    assert(result.isRight, s"writer should accept null on optional Ref field, got: $result")
    val projected = Projection.applyEvent(state, event, defs)
    val item = ed.decoder.decodeJson(Json.fromFields(projected(ed.name)(Ref("oi-1")))).toOption.get
    assertEquals(item.optionalOwnerId, None)

  // TempidSubstitution: more contexts (FieldUpdated, multiple children, optimistic)

  test("FieldUpdated.data containing a sentinel plain-string is rewritten too"):
    // Migrations / handlers can emit `.update(_.copy(otherEntityId = sibling.id))` where the
    // RHS is a `Created.entity.id` from another draft in the same batch. The patch's data carries
    // the sentinel as a plain string — the same rewrite path that handles EntityCreated.data
    // must also fire on FieldUpdated.data.
    val Created(user, userDraft) =
      User.create(NewUser(email = "a@b.c", name = "Alice", active = true))
    // A FieldUpdated whose data names the sentinel via a plain string (RefTo[User]'s encoding).
    val itemUpdate = EventDraft.FieldUpdated(
      entity = EntityName("item"),
      ref = Ref("i-1"),
      data = Map("ownerId" -> Json.fromString(user.id.value))
    )
    val sentinels = TempidSubstitution.collect(List(userDraft, itemUpdate))
    assert(sentinels.contains(user.id.value), "user sentinel must be collected from refOverride")
    val mints = Map(user.id.value -> Ref("user-resolved"))
    val rewritten = TempidSubstitution.rewrite(List(userDraft, itemUpdate), mints)
    val rewrittenItemUpdate = rewritten(1)
    rewrittenItemUpdate match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(
          data("ownerId"),
          Json.fromString("user-resolved"),
          "FieldUpdated.data must be rewritten the same as EntityCreated.data"
        )
      case other => fail(s"expected FieldUpdated post-rewrite, got: $other")

  test("one parent + multiple children: every child's ownerId resolves to the same parent ref"):
    val Created(user, userDraft) =
      User.create(NewUser(email = "a@b.c", name = "Alice", active = true))
    val Created(_, item1Draft) = Item.create(NewItem(name = "one", ownerId = user.id))
    val Created(_, item2Draft) = Item.create(NewItem(name = "two", ownerId = user.id))
    val Created(_, item3Draft) = Item.create(NewItem(name = "three", ownerId = user.id))

    val batch = List(userDraft, item1Draft, item2Draft, item3Draft)
    val sentinels = TempidSubstitution.collect(batch)
    // collect picks up sentinels via refOverride (user + each item's auto-injected tempid) — 4
    // distinct sentinels in this batch.
    assertEquals(sentinels.distinct.size, 4, s"expected 4 distinct sentinels, got: $sentinels")
    val mints = sentinels.map(s => s -> Ref(s"resolved-$s".take(40))).toMap
    val rewritten = TempidSubstitution.rewrite(batch, mints)

    // The user's resolved ref AFTER rewrite.
    val userResolved = rewritten.head match
      case EventDraft.EntityCreated(_, _, Some(RefTarget.Resolved(r))) => r.toRef
      case other => fail(s"expected resolved user refOverride, got: $other")

    // Each item's ownerId should now equal user's resolved ref — proof that the same sentinel
    // mapped consistently across all three children.
    rewritten.tail.foreach { itemDraft =>
      itemDraft match
        case EventDraft.EntityCreated(_, data, _) =>
          assertEquals(
            data("ownerId").asString,
            Some(userResolved.value),
            s"every child's ownerId must equal user's resolved ref, got: ${data("ownerId")}"
          )
        case other => fail(s"expected EntityCreated, got: $other")
    }

  test("Optimistic.draftsToEvents links Created.entity.id forward refs via local: refs"):
    // The optimistic preview uses the same TempidSubstitution as the runtime — same plain-
    // string sentinel fix applies. `draftsToEvents` is the public entry point that runs the
    // substitution + enrich for the local preview, minting `local:<reqId>:tempN` refs in place
    // of the per-batch sentinels. This test asserts the parent/child link survives.
    val Created(user, userDraft) =
      User.create(NewUser(email = "a@b.c", name = "Alice", active = true))
    val Created(_, itemDraft) =
      Item.create(NewItem(name = "first", ownerId = user.id))

    val userEd = MarcelEntity.of[User]
    val itemEd = MarcelEntity.of[Item]
    val defs: Map[EntityName, EntityDef[?]] = Map(userEd.name -> userEd, itemEd.name -> itemEd)
    val events =
      Optimistic.draftsToEvents(List(userDraft, itemDraft), ClientReqId("req-1"), defs)

    // Find the resolved user ref AFTER substitution (the optimistic mint).
    val userResolvedRef = events
      .collectFirst {
        case Event.EntityCreated(_, en, ref, _, _) if en == userEd.name => ref
      }
      .getOrElse(fail("optimistic events missing user EntityCreated"))

    // The item event's `ownerId` in `data` must equal the user's resolved local ref.
    val itemOwner = events
      .collectFirst {
        case Event.EntityCreated(_, en, _, data, _) if en == itemEd.name =>
          data("ownerId").asString
      }
      .flatten
      .getOrElse(fail("optimistic item missing ownerId"))
    assertEquals(
      itemOwner,
      userResolvedRef.value,
      "item.ownerId in the optimistic events must equal user's substituted local ref"
    )
    // And the local ref should follow the `local:<reqId>:temp<n>` shape, not the raw sentinel.
    assert(
      userResolvedRef.value.startsWith("local:req-1:temp"),
      s"expected a local: ref, got: ${userResolvedRef.value}"
    )
