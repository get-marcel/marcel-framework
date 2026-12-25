package marcel.test

import java.time.Instant

import io.circe.{Codec, Json}
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.effects.{Clock, FrozenClock, SystemClock}
import marcel.testkit.{DbConsistency, row}
import munit.FunSuite
import marcel.i18n.TestMessages

class OptimisticSpec extends FunSuite:

  private val userDef = EntityDef[Json](
    name = EntityName("user"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )
  private val postDef = EntityDef[Json](
    name = EntityName("post"),
    fields = Map(
      "title" -> FieldDef.Str(required = true),
      "author" -> FieldDef.Ref(required = true, entity = EntityName("user"))
    )
  )
  private val emptyState = Optimistic.State(TypedDb.detached(Map.empty), Nil)

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(EntityName("user") -> userDef, EntityName("post") -> postDef)

  final case class CreateUser(name: String) derives Codec.AsObject
  final case class CreatePost(title: String, authorRef: String) derives Codec.AsObject

  private val createUserView: EntityDef[CreateUser] =
    EntityDef[CreateUser](EntityName("user"), Map.empty)

  private object CreateUserSpec extends CommandSpec[Any, Unit, CreateUser, Unit]:
    override val name = CommandName("create_user")
    def access: AccessRule[Any, Unit, CreateUser, Unit] = AccessRule.public[Any, CreateUser]
    def validate(args: CreateUser, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateUser, db: TypedDb[Any]) =
      List(EventDraft.EntityCreated(EntityName("user"), Map("name" -> Json.fromString(args.name))))

  /** Looks up the author in db; if missing returns rejection — this is what makes it sensitive to
    * whether `dispatch` runs against displayDb or just confirmed.
    */
  private object CreatePostSpec extends CommandSpec[Any, Unit, CreatePost, Unit]:
    override val name = CommandName("create_post")
    def access: AccessRule[Any, Unit, CreatePost, Unit] = AccessRule.public[Any, CreatePost]
    def validate(args: CreatePost, db: TypedDb[Any], clock: Clock) =
      if db.rawDb.get(EntityName("user")).flatMap(_.get(Ref(args.authorRef))).isDefined then Nil
      else
        List(
          OperationError.Reference(
            EntityName("user"),
            Ref(args.authorRef),
            "UNKNOWN_AUTHOR",
            TestMessages.text(s"unknown author ${args.authorRef}")
          )
        )
    def optimisticHint(args: CreatePost, db: TypedDb[Any]) =
      List(
        EventDraft.EntityCreated(
          EntityName("post"),
          Map(
            "title" -> Json.fromString(args.title),
            "author" -> Json.fromString(args.authorRef)
          )
        )
      )

  private object AlwaysRejectSpec extends CommandSpec[Any, Unit, CreateUser, Unit]:
    override val name = CommandName("always_reject")
    def access: AccessRule[Any, Unit, CreateUser, Unit] = AccessRule.public[Any, CreateUser]
    def validate(args: CreateUser, db: TypedDb[Any], clock: Clock) =
      List(OperationError.Form("ALWAYS", TestMessages.text("nope")))
    def optimisticHint(args: CreateUser, db: TypedDb[Any]) = Nil

  // dispatch happy path / rejection

  test("dispatch: spec accepts -> state.pending grows; displayDb shows entity") {
    val s0 = emptyState
    Optimistic.dispatch(
      s0,
      defs,
      CreateUserSpec,
      CreateUser("Alice"),
      None,
      ClientReqId("rid-1"),
      SystemClock
    ) match
      case Left(errs) => fail(s"unexpected errors: $errs")
      case Right((s1, p)) =>
        assertEquals(s1.pending.size, 1)
        assertEquals(p.clientReqId, ClientReqId("rid-1"))
        assertEquals(p.handlerName, CommandName("create_user"))
        // Confirmed db is empty; displayDb projects pending events on top.
        assertEquals(s1.confirmed.rawDb, Map.empty: RawDb)
        val users = s1.displayDb(defs).rawDb.getOrElse(EntityName("user"), Map.empty)
        assertEquals(users.size, 1)
        val firstUser = users.values.head
        assertEquals(firstUser.get("name").flatMap(_.asString), Some("Alice"))
  }

  test("dispatch: spec rejects -> state unchanged, Left(errors)") {
    val s0 = emptyState
    val before = s0
    val result =
      Optimistic.dispatch(
        s0,
        defs,
        AlwaysRejectSpec,
        CreateUser("X"),
        None,
        ClientReqId("rid-X"),
        SystemClock
      )
    result match
      case Left(errs) =>
        assertEquals(errs.map(OperationError.code), List("ALWAYS"))
        assertEquals(s0, before)
      case Right(_) => fail("expected Left")
  }

  // Framework guard: args carrying `local:<reqId>:<idx>` refs are refused
  //
  // The optimistic refs minted in `draftsToEvents` are short-lived — only valid while the
  // originating Pending is in `state.pending`. Once that command commits the entity moves to
  // confirmed at its real ref; the `local:` string is then stale garbage. The framework refuses
  // any dispatch whose args carry a `local:...` so the wire never sees a ref the server can't
  // resolve, and the user gets a friendly "still saving" banner instead of REF_NOT_FOUND.
  //
  // The guard matches the FULL minted shape (`local:` + UUID-shaped ClientReqId + index/tempid
  // suffix), so reqIds in these tests are UUID-shaped like `ClientReqId.fresh()` always produces.

  private val uuidReqA = "0198a7e0-1111-7000-8000-aaaaaaaaaaaa"
  private val uuidReqB = "0198a7e0-2222-7000-8000-bbbbbbbbbbbb"

  test("dispatch: rejects args carrying a local: ref pointing at a still-pending entity") {
    val s0 = emptyState
    val (s1, _) = Optimistic
      .dispatch(
        s0,
        defs,
        CreateUserSpec,
        CreateUser("Alice"),
        None,
        ClientReqId(uuidReqA),
        SystemClock
      )
      .toOption
      .get

    val userRef = s1.displayDb(defs).rawDb.getOrElse(EntityName("user"), Map.empty).keys.head

    val r2 = Optimistic.dispatch(
      s1,
      defs,
      CreatePostSpec,
      CreatePost("hello", userRef.value),
      None,
      ClientReqId("rid-2"),
      SystemClock
    )
    r2 match
      case Right(_) =>
        fail("second dispatch should have been refused — args carries a `local:` ref")
      case Left(errs) =>
        assertEquals(errs.size, 1)
        errs.head match
          case OperationError.Reference(entity, _, code, _, _) =>
            assertEquals(code, "REFERENCED_ENTITY_PENDING")
            assertEquals(entity, EntityName("user"))
          case other => fail(s"expected a reference error, got $other")
        // state.pending is unchanged — the second command never landed in pending.
        assertEquals(s1.pending.size, 1)
  }

  test("dispatch: rejects args carrying a local: ref even when no matching Pending exists") {
    val s0 = emptyState
    val r = Optimistic.dispatch(
      s0,
      defs,
      CreatePostSpec,
      CreatePost("hello", s"local:$uuidReqB:0"),
      None,
      ClientReqId("rid-2"),
      SystemClock
    )
    r match
      case Right(_) => fail("dispatch should have been refused")
      case Left(errs) =>
        assertEquals(errs.map(OperationError.code), List("REFERENCED_ENTITY_PENDING"))
  }

  test("dispatch: multiple local: refs in args -> one error per distinct ref") {
    // If args carry references to several still-pending entities, surface a `REFERENCED_ENTITY_PENDING`
    // for each so the user sees what to wait on. De-duplicated when the same ref appears twice.
    val s0 = emptyState
    val (s1, _) = Optimistic
      .dispatch(
        s0,
        defs,
        CreateUserSpec,
        CreateUser("Alice"),
        None,
        ClientReqId(uuidReqA),
        SystemClock
      )
      .toOption
      .get
    // CreatePostSpec only has one ref slot, so simulate "two local refs in args" by passing the
    // same field twice in raw JSON. Use a spec whose decoder is lenient — define ad-hoc here.
    case class TwoRefArgs(refA: String, refB: String) derives Codec.AsObject
    object TwoRefSpec extends CommandSpec[Any, Unit, TwoRefArgs, Unit]:
      override val name = CommandName("two_ref")
      def access: AccessRule[Any, Unit, TwoRefArgs, Unit] = AccessRule.public[Any, TwoRefArgs]
      def validate(args: TwoRefArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: TwoRefArgs, db: TypedDb[Any]) = Nil
    val r = Optimistic.dispatch(
      s1,
      defs,
      TwoRefSpec,
      TwoRefArgs(refA = s"local:$uuidReqA:0", refB = s"local:$uuidReqB:7"),
      None,
      ClientReqId("rid-C"),
      SystemClock
    )
    r match
      case Right(_) => fail("dispatch should have been refused")
      case Left(errs) =>
        val refs = errs.collect { case OperationError.Reference(_, ref, _, _, _) =>
          ref.value
        }.toSet
        assertEquals(refs, Set(s"local:$uuidReqA:0", s"local:$uuidReqB:7"))
        assert(
          errs.forall(e => OperationError.code(e) == "REFERENCED_ENTITY_PENDING"),
          "every error must carry the REFERENCED_ENTITY_PENDING code"
        )
  }

  test("dispatch: local: ref nested deep inside args is still caught") {
    case class NestedArgs(payload: Map[String, List[String]]) derives Codec.AsObject
    object NestedSpec extends CommandSpec[Any, Unit, NestedArgs, Unit]:
      override val name = CommandName("nested")
      def access: AccessRule[Any, Unit, NestedArgs, Unit] = AccessRule.public[Any, NestedArgs]
      def validate(args: NestedArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: NestedArgs, db: TypedDb[Any]) = Nil
    val r = Optimistic.dispatch(
      emptyState,
      defs,
      NestedSpec,
      NestedArgs(Map("items" -> List("ok", s"local:$uuidReqB:0", "ok2"))),
      None,
      ClientReqId("rid-X"),
      SystemClock
    )
    r match
      case Right(_) => fail("dispatch should detect local: ref nested inside an array inside a map")
      case Left(errs) =>
        assertEquals(errs.size, 1)
        assertEquals(OperationError.code(errs.head), "REFERENCED_ENTITY_PENDING")
  }

  test("dispatch: user string 'local:8080' is ordinary data, not a pending ref") {
    // Regression: the guard used to match on the bare `local:` prefix, so any user-typed string
    // like "local:8080" in a URL field blocked dispatch with REFERENCED_ENTITY_PENDING. The guard
    // now requires the full minted shape (`local:` + UUID reqId + suffix).
    val r = Optimistic.dispatch(
      emptyState,
      defs,
      CreateUserSpec,
      CreateUser("local:8080"),
      None,
      ClientReqId(uuidReqA),
      SystemClock
    )
    r match
      case Left(errs) => fail(s"'local:8080' must not be treated as a pending ref: $errs")
      case Right((s1, _)) => assertEquals(s1.pending.size, 1)
  }

  test("scanLocalRefs: only the full minted shape counts as a local ref") {
    def scan(s: String): List[String] = Optimistic.scanLocalRefs(Json.fromString(s))
    // User data that merely resembles the prefix — must pass through.
    assertEquals(scan("local:8080"), Nil)
    assertEquals(scan("local:"), Nil)
    assertEquals(scan("local:host:8080"), Nil)
    assertEquals(scan("local:rid-1:0"), Nil, "non-UUID reqId is never minted by the client")
    assertEquals(scan(s"prefixed local:$uuidReqA:0"), Nil, "must match the whole string")
    // Every shape draftsToEvents actually mints — must be caught.
    assertEquals(scan(s"local:$uuidReqA"), List(s"local:$uuidReqA"))
    assertEquals(scan(s"local:$uuidReqA:0"), List(s"local:$uuidReqA:0"))
    assertEquals(scan(s"local:$uuidReqA:12"), List(s"local:$uuidReqA:12"))
    assertEquals(scan(s"local:$uuidReqA:temp0"), List(s"local:$uuidReqA:temp0"))
    assertEquals(scan(s"local:$uuidReqA:3:job"), List(s"local:$uuidReqA:3:job"))
  }

  test("scanLocalRefs catches exactly what draftsToEvents mints (mint/scan coupling)") {
    // If the minted format ever drifts from LocalRefShape, genuine pending refs would silently
    // stop being caught. Mint through the real path and assert the scanner sees them.
    val temp = RefTo.temp[Any]()
    val drafts = List(
      EventDraft.EntityCreated(EntityName("user"), Map("name" -> Json.fromString("Alice"))),
      EventDraft.EntityCreated(EntityName("user"), Map.empty, refOverride = Some(temp))
    )
    val events = Optimistic.draftsToEvents(drafts, ClientReqId.fresh(), defs)
    val mintedRefs = events.collect { case ec: Event.EntityCreated => ec.ref.value }
    assertEquals(mintedRefs.size, 2)
    mintedRefs.foreach { ref =>
      assertEquals(
        Optimistic.scanLocalRefs(Json.fromString(ref)),
        List(ref),
        s"scanner must catch minted ref '$ref'"
      )
    }
  }

  test("dispatch: spec runs against displayDb when args don't carry local: refs") {
    // The pre-α invariant: when args reference only real refs, dispatch evaluates `spec.validate`
    // against `displayDb` (confirmed + pending overlay), not against `confirmed` alone. Pinned
    // here without going through a chained dispatch (which α now refuses for local: refs).
    val realRef = "019e-real-user"
    val confirmed: RawDb = Map(
      EntityName("user") -> Map(
        Ref(realRef) -> Map("name" -> Json.fromString("Alice"))
      )
    )
    val s0 = Optimistic.State(confirmed = TypedDb.detached(confirmed), pending = Nil)
    val r = Optimistic.dispatch(
      s0,
      defs,
      CreatePostSpec,
      CreatePost("hello", realRef),
      None,
      ClientReqId("rid-post"),
      SystemClock
    )
    r match
      case Right((s1, _)) =>
        assertEquals(s1.pending.size, 1)
        assertEquals(s1.displayDb(defs).rawDb.getOrElse(EntityName("post"), Map.empty).size, 1)
      case Left(errs) => fail(s"dispatch should succeed against confirmed user: $errs")
  }

  // displayDb ordering & local: ref prefix

  test("displayDb: pending events apply in order — later pending sees earlier") {
    // Pre-α this could be set up by chaining two dispatch calls (the second referencing the
    // first's local: ref). α now refuses that path — args carrying a local: ref get rejected.
    // The displayDb projection invariant is independent of dispatch though: it just folds
    // pending events on top of confirmed. Build the State directly so we can pin that invariant
    // without going through the dispatch guard.
    val userLocal = Ref("local:rid-1:0")
    val postLocal = Ref("local:rid-2:0")
    val userPending = Optimistic.Pending(
      ClientReqId("rid-1"),
      CommandName("create_user"),
      Json.obj("name" -> Json.fromString("Alice")),
      List(
        Event.EntityCreated(
          EventEnvelope(
            EventId("local:rid-1:0"),
            Instant.ofEpochMilli(1L),
            TxnId("local:rid-1"),
            None
          ),
          EntityName("user"),
          userLocal,
          Map("name" -> Json.fromString("Alice")),
          Version(1)
        )
      )
    )
    val postPending = Optimistic.Pending(
      ClientReqId("rid-2"),
      CommandName("create_post"),
      Json.obj(
        "title" -> Json.fromString("title"),
        "authorRef" -> Json.fromString(userLocal.value)
      ),
      List(
        Event.EntityCreated(
          EventEnvelope(
            EventId("local:rid-2:0"),
            Instant.ofEpochMilli(2L),
            TxnId("local:rid-2"),
            None
          ),
          EntityName("post"),
          postLocal,
          Map(
            "title" -> Json.fromString("title"),
            "author" -> Json.fromString(userLocal.value)
          ),
          Version(1)
        )
      )
    )
    val state = Optimistic.State(
      confirmed = TypedDb.detached(Map.empty),
      pending = List(userPending, postPending)
    )

    val display = state.displayDb(defs).rawDb
    val posts = display.getOrElse(EntityName("post"), Map.empty)
    assertEquals(posts.size, 1)
    val post = posts.values.head
    assertEquals(post.get("title").flatMap(_.asString), Some("title"))
    assertEquals(post.get("author").flatMap(_.asString), Some(userLocal.value))
    val users = display.getOrElse(EntityName("user"), Map.empty)
    assertEquals(users.size, 1)
  }

  // Optimistic->confirmed list-order stability (regression: list flicker on add)

  test("db.where order is stable across optimistic->confirmed swap of a newly-added entity") {
    // Existing confirmed users with realistic envelope timestamps (older than any optimistic add).
    val t0 = 1_700_000_000_000L
    val confirmed: RawDb = Map(
      EntityName("user") -> Map(
        Ref("uuid-A") -> Map(
          "name" -> Json.fromString("Alice"),
          EntityRecord.CreatedAtField -> Json.fromLong(t0),
          EntityRecord.UpdatedAtField -> Json.fromLong(t0)
        ),
        Ref("uuid-B") -> Map(
          "name" -> Json.fromString("Bob"),
          EntityRecord.CreatedAtField -> Json.fromLong(t0 + 1),
          EntityRecord.UpdatedAtField -> Json.fromLong(t0 + 1)
        )
      )
    )
    val s0 = Optimistic.State(confirmed = TypedDb.detached(confirmed), pending = Nil)

    // User adds "Carol" -> optimistic overlay applies. Provisional envelope.t uses the real client
    // clock, so Carol's _createdAt will be larger than Alice's and Bob's -> she sorts to the bottom.
    val (s1, p) = Optimistic
      .dispatch(
        s0,
        defs,
        CreateUserSpec,
        CreateUser("Carol"),
        None,
        ClientReqId("rid-carol"),
        SystemClock
      )
      .toOption
      .get

    val displayBefore = s1.displayDb(defs)
    val orderBefore = displayBefore.rawDb.all(createUserView).map(_.value.name)
    assertEquals(
      orderBefore,
      List("Alice", "Bob", "Carol"),
      "optimistic Carol must already be at the bottom of the list — _createdAt-driven sort"
    )

    // Server confirms with a real UUIDv7 ref in an authorized patch. The browser never receives
    // the raw CommandInvoked/EntityCreated events.
    val confirmPatch = DbPatch(
      baseCursor = EventId("base-Carol"),
      cursor = EventId("uuid-Carol"),
      upserts = Map(
        EntityName("user") -> Map(
          Ref("uuid-Carol") -> Map(
            "name" -> Json.fromString("Carol"),
            "_createdAt" -> Json.fromLong(p.events.head.envelope.t.toEpochMilli + 50),
            "_updatedAt" -> Json.fromLong(p.events.head.envelope.t.toEpochMilli + 50)
          )
        )
      ),
      deletes = Map.empty,
      clientReqIds = List(ClientReqId("rid-carol"))
    )
    val s2 = Optimistic.State(TypedDb.detached(DbPatch.applyTo(confirmed, confirmPatch)), Nil)

    val orderAfter = s2.displayDb(defs).rawDb.all(createUserView).map(_.value.name)
    assertEquals(
      orderAfter,
      List("Alice", "Bob", "Carol"),
      "after server commit Carol stays at the bottom — no flicker"
    )
  }

  test("draftsToEvents: synthetic envelope carries 'local:' prefix to avoid UUIDv7 collisions") {
    val drafts = List(
      EventDraft.EntityCreated(EntityName("user"), Map("name" -> Json.fromString("Alice")))
    )
    val before = System.currentTimeMillis()
    val events = Optimistic.draftsToEvents(drafts, ClientReqId("rid-X"), defs)
    val after = System.currentTimeMillis()
    val eventEnvelope = events.head.envelope
    assert(
      eventEnvelope.id.value.startsWith("local:rid-X:"),
      s"id should start with 'local:rid-X:', got ${eventEnvelope.id.value}"
    )
    assert(
      eventEnvelope.txn.value.startsWith("local:rid-X"),
      s"txn should start with 'local:rid-X', got ${eventEnvelope.txn.value}"
    )
    // Provisional envelope uses real client wall clock (was 0L before the createdAt-driven sort
    // landed). Setting t=0 would project _createdAt=0 -> optimistic row would jump from top of the
    // list (oldest) to bottom (newest) on server confirmation — the original flicker bug.
    assert(
      eventEnvelope.t.toEpochMilli >= before && eventEnvelope.t.toEpochMilli <= after,
      s"eventEnvelope.t should be a real wall-clock timestamp in [$before, $after], got ${eventEnvelope.t}"
    )
  }

  test("draftsToEvents: tempid in refOverride resolves to local:<reqId>:temp0") {
    val temp = RefTo.temp[Any]()
    val drafts = List(
      EventDraft.EntityCreated(EntityName("user"), Map.empty, refOverride = Some(temp))
    )
    val events = Optimistic.draftsToEvents(drafts, ClientReqId("rid-X"), defs)
    val ref = events.head match
      case ec: Event.EntityCreated => ec.ref
      case other => fail(s"expected EntityCreated, got $other")
    assertEquals(ref, Ref("local:rid-X:temp0"))
  }

  test("draftsToEvents: same TempRef instance across drafts → same local: ref") {
    val temp = RefTo.temp[Any]()
    val drafts = List(
      EventDraft.EntityCreated(EntityName("user"), Map.empty, refOverride = Some(temp)),
      EventDraft.EntityCreated(EntityName("user"), Map.empty, refOverride = Some(temp))
    )
    val events = Optimistic.draftsToEvents(drafts, ClientReqId("rid-X"), defs)
    val refs = events.collect { case ec: Event.EntityCreated => ec.ref }
    assertEquals(
      refs,
      List(Ref("local:rid-X:temp0"), Ref("local:rid-X:temp0")),
      "identity-keyed: both Pending(temp) entries must resolve to the same Ref"
    )
  }

  test("draftsToEvents: distinct TempRef instances → distinct local: refs") {
    val a = RefTo.temp[Any]()
    val b = RefTo.temp[Any]()
    val drafts = List(
      EventDraft.EntityCreated(EntityName("user"), Map.empty, refOverride = Some(a)),
      EventDraft.EntityCreated(EntityName("user"), Map.empty, refOverride = Some(b))
    )
    val events = Optimistic.draftsToEvents(drafts, ClientReqId("rid-X"), defs)
    val refs = events.collect { case ec: Event.EntityCreated => ec.ref }
    assertEquals(refs, List(Ref("local:rid-X:temp0"), Ref("local:rid-X:temp1")))
  }

  test("draftsToEvents: each draft kind enriched into the matching Event kind") {
    val drafts = List(
      EventDraft.EntityCreated(EntityName("user"), Map.empty),
      EventDraft.FieldUpdated(EntityName("user"), Ref("u1"), Map.empty),
      EventDraft.EntityDeleted(EntityName("user"), Ref("u1"))
    )
    val events = Optimistic.draftsToEvents(drafts, ClientReqId("rid-X"), defs)
    val kinds = events.map {
      case _: Event.UserScopesGranted => "UserScopesGranted"
      case _: Event.UserScopesRevoked => "UserScopesRevoked"
      case _: Event.EntityCreated => "EntityCreated"
      case _: Event.FieldUpdated => "FieldUpdated"
      case _: Event.EntityDeleted => "EntityDeleted"
      case _: Event.CommandInvoked => "CommandInvoked"
      case _: Event.CommandRejected => "CommandRejected"
      case _: Event.EffectRequested => "EffectRequested"
      case _: Event.EffectMaterialized => "EffectMaterialized"
      case _: Event.EffectSkipped => "EffectSkipped"
      case _: Event.AppEventProduced => "AppEventProduced"
      case _: Event.EffectAttempted => "EffectAttempted"
      case _: Event.EffectAttemptSucceeded => "EffectAttemptSucceeded"
      case _: Event.EffectLocalCompletionRejected => "EffectLocalCompletionRejected"
      case _: Event.EffectAttemptFailed => "EffectAttemptFailed"
      case _: Event.JobMaterialized => "JobMaterialized"
      case _: Event.JobSkipped => "JobSkipped"
      case _: Event.EffectDispatchFailed => "EffectDispatchFailed"
      case _: Event.EffectNeedsManualReconciliation => "EffectNeedsManualReconciliation"
      case _: Event.EffectReconciliationResolved => "EffectReconciliationResolved"
      case _: Event.EffectAutoReconciliationStarted => "EffectAutoReconciliationStarted"
      case _: Event.EffectReconciled => "EffectReconciled"
      case _: Event.JobRequested => "JobRequested"
      case _: Event.JobAttempted => "JobAttempted"
      case _: Event.JobLeaseRenewed => "JobLeaseRenewed"
      case _: Event.JobSucceeded => "JobSucceeded"
      case _: Event.JobFailed => "JobFailed"
      case _: Event.JobCancelled => "JobCancelled"
    }
    assertEquals(
      kinds,
      List(
        "EntityCreated",
        "FieldUpdated",
        "EntityDeleted"
      )
    )
  }

  test("draftsToEvents: local-completion rejection has no optimistic preview") {
    val draft = EventDraft.EffectLocalCompletionRejected(
      RefTo[TrackedEffect]("te-local-rejection"),
      attemptNumber = 1,
      reason = "invalid local completion",
      rejectedAt = Instant.ofEpochMilli(100L)
    )
    assertEquals(
      Optimistic.draftsToEvents(List(draft), ClientReqId("rid-X"), defs),
      Nil
    )
  }

  private val shiftEndsAt = java.time.Instant.parse("2026-01-01T16:00:00Z")

  private object CloseShiftSpec extends CommandSpec[Any, Unit, CreateUser, Unit]:
    override val name = CommandName("close_shift")
    def access: AccessRule[Any, Unit, CreateUser, Unit] = AccessRule.public[Any, CreateUser]
    def validate(args: CreateUser, db: TypedDb[Any], clock: Clock) =
      if clock.now_!().isBefore(shiftEndsAt) then
        List(OperationError.Form("SHIFT_NOT_OVER", TestMessages.text("not yet")))
      else Nil
    def optimisticHint(args: CreateUser, db: TypedDb[Any]) =
      List(EventDraft.EntityCreated(EntityName("user"), Map("name" -> Json.fromString(args.name))))

  test("dispatch: a time-window validate refuses before the boundary and accepts after it") {
    def dispatchAt(instant: String) =
      Optimistic.dispatch(
        emptyState,
        defs,
        CloseShiftSpec,
        CreateUser("Ana"),
        None,
        ClientReqId("rid-shift"),
        FrozenClock(java.time.Instant.parse(instant))
      )
    assertEquals(
      dispatchAt("2026-01-01T15:30:00Z").left.map(_.map(OperationError.code)),
      Left(List("SHIFT_NOT_OVER"))
    )
    assert(dispatchAt("2026-01-01T16:01:00Z").isRight)
  }

  case class SavedCity(
      id: RefTo[SavedCity],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[SavedCity] derives MarcelCodec, MarcelEntity

  case class WeatherActivity(
      id: RefTo[WeatherActivity],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      cityId: Option[RefTo[SavedCity]]
  ) extends Entity[WeatherActivity] derives MarcelCodec, MarcelEntity:
    def city(using db: TypedDb[Any]): Option[SavedCity] = cityId.flatMap(_.resolve)

  private val cityDef = summon[EntityDef[SavedCity]]
  private val activityDef = summon[EntityDef[WeatherActivity]]
  private val weatherDefs: Map[EntityName, EntityDef[?]] =
    Map(cityDef.name -> cityDef, activityDef.name -> activityDef)

  case class CityForecast(
      id: RefTo[CityForecast],
      createdAt: Instant,
      updatedAt: Instant,
      cityId: RefTo[SavedCity]
  ) extends Entity[CityForecast] derives MarcelCodec, MarcelEntity:
    def city(using db: TypedDb[Any]): Option[SavedCity] = cityId.resolve

  private val forecastDef = summon[EntityDef[CityForecast]]
  private val forecastDefs: Map[EntityName, EntityDef[?]] =
    weatherDefs + (forecastDef.name -> forecastDef)

  private val activityNeedsItsCity: InvariantSet = Invariants.unsafe(
    Invariant
      .row[WeatherActivity](app.Copy.activityUnavailable)((activity, db) =>
        activity.cityId.forall(id => db.view[SavedCity].find(id).isDefined)
      )
      .dependsOnOptional(_.cityId)
  )

  private val projectDef = EntityDef[Json](
    name = EntityName("project"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )
  private val taskDef = EntityDef[Json](
    name = EntityName("task"),
    fields = Map("project" -> FieldDef.Ref(required = true, projectDef.name, OnDeleteRule.Cascade))
  )
  private val noteDef = EntityDef[Json](
    name = EntityName("note"),
    fields = Map("task" -> FieldDef.Ref(required = true, taskDef.name, OnDeleteRule.Cascade))
  )
  private val projectDefs: Map[EntityName, EntityDef[?]] =
    List(projectDef, taskDef, noteDef).map(d => d.name -> d).toMap

  final case class DeleteRow(ref: String) derives Codec.AsObject

  private final class DeleteRowSpec(entity: EntityName)
      extends CommandSpec[Any, Unit, DeleteRow, Unit]:
    override val name = CommandName(s"delete_${entity.value}")
    def access: AccessRule[Any, Unit, DeleteRow, Unit] = AccessRule.public[Any, DeleteRow]
    def validate(args: DeleteRow, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: DeleteRow, db: TypedDb[Any]) =
      List(EventDraft.EntityDeleted(entity, Ref(args.ref)))

  private def withEpochTimestamps(events: List[Event]): List[Event] =
    events.map {
      case event: Event.EntityCreated =>
        event.copy(eventEnvelope = event.eventEnvelope.copy(t = Instant.EPOCH))
      case event: Event.FieldUpdated =>
        event.copy(eventEnvelope = event.eventEnvelope.copy(t = Instant.EPOCH))
      case event: Event.EntityDeleted =>
        event.copy(eventEnvelope = event.eventEnvelope.copy(t = Instant.EPOCH))
      case other => fail(s"unexpected event: $other")
    }

  private def localEnvelope(clientReqId: String, index: Int): EventEnvelope =
    EventEnvelope(
      EventId(s"local:$clientReqId:$index"),
      Instant.EPOCH,
      TxnId(s"local:$clientReqId")
    )

  test("dispatch: deleting a target nulls an optional referrer before invariants run") {
    val state = Optimistic.State(
      confirmed = TypedDb.detached(
        DbConsistency.buildOrThrow(
          List(
            row(SavedCity(RefTo("c1"), Instant.EPOCH, Instant.EPOCH, "Recife")),
            row(
              WeatherActivity(RefTo("a1"), Instant.EPOCH, Instant.EPOCH, "Beach", Some(RefTo("c1")))
            )
          ),
          weatherDefs.values.toList
        )
      ),
      pending = Nil
    )
    Optimistic.dispatch(
      state,
      weatherDefs,
      DeleteRowSpec(cityDef.name),
      DeleteRow("c1"),
      None,
      ClientReqId("rid-city"),
      SystemClock,
      activityNeedsItsCity
    ) match
      case Left(errs) => fail(s"the writer accepts this delete, dispatch refused it: $errs")
      case Right((next, pending)) =>
        assertEquals(
          withEpochTimestamps(pending.events),
          List(
            Event.EntityDeleted(localEnvelope("rid-city", 0), cityDef.name, Ref("c1"), Version(1)),
            Event.FieldUpdated(
              localEnvelope("rid-city", 1),
              activityDef.name,
              Ref("a1"),
              Map("cityId" -> Json.Null),
              Version(1),
              transition = None
            )
          )
        )
        assertEquals(next.pending, List(pending))
        val display = next.displayDb(weatherDefs)
        assertEquals(display.view[SavedCity].all, Nil)
        assertEquals(
          display.view[WeatherActivity].all.map(a => (a.id, a.title, a.cityId)),
          List((RefTo[WeatherActivity]("a1"), "Beach", None))
        )
  }

  test("dispatch: a cascade removes referrers and their own cascading referrers") {
    val confirmed: RawDb = Map(
      projectDef.name -> Map(
        Ref("p1") -> Map("name" -> Json.fromString("Launch")),
        Ref("p2") -> Map("name" -> Json.fromString("Ops"))
      ),
      taskDef.name -> Map(
        Ref("t1") -> Map("project" -> Json.fromString("p1")),
        Ref("t2") -> Map("project" -> Json.fromString("p2"))
      ),
      noteDef.name -> Map(Ref("n1") -> Map("task" -> Json.fromString("t1")))
    )
    Optimistic.dispatch(
      Optimistic.State(TypedDb.detached(confirmed), Nil),
      projectDefs,
      DeleteRowSpec(projectDef.name),
      DeleteRow("p1"),
      None,
      ClientReqId("rid-project"),
      SystemClock
    ) match
      case Left(errs) => fail(s"unexpected errors: $errs")
      case Right((next, pending)) =>
        assertEquals(
          withEpochTimestamps(pending.events),
          List(
            Event.EntityDeleted(
              localEnvelope("rid-project", 0),
              projectDef.name,
              Ref("p1"),
              Version(1)
            ),
            Event
              .EntityDeleted(localEnvelope("rid-project", 1), taskDef.name, Ref("t1"), Version(1)),
            Event.EntityDeleted(
              localEnvelope("rid-project", 2),
              noteDef.name,
              Ref("n1"),
              Version(1)
            )
          )
        )
        assertEquals(
          next.displayDb(projectDefs).rawDb.view.mapValues(_.keySet).toMap,
          Map(
            projectDef.name -> Set(Ref("p2")),
            taskDef.name -> Set(Ref("t2")),
            noteDef.name -> Set.empty[Ref]
          )
        )
  }

  test("dispatch: a restricted referrer the hint leaves in place goes to the server as hinted") {
    val confirmed: RawDb = Map(
      userDef.name -> Map(Ref("u1") -> Map("name" -> Json.fromString("Alice"))),
      postDef.name -> Map(
        Ref("p1") -> Map("title" -> Json.fromString("first"), "author" -> Json.fromString("u1"))
      )
    )
    Optimistic.dispatch(
      Optimistic.State(TypedDb.detached(confirmed), Nil),
      defs,
      DeleteRowSpec(userDef.name),
      DeleteRow("u1"),
      None,
      ClientReqId("rid-alice"),
      SystemClock
    ) match
      case Left(errs) => fail(s"the server decides this delete, dispatch refused it: $errs")
      case Right((next, pending)) =>
        assertEquals(
          withEpochTimestamps(pending.events),
          List(
            Event.EntityDeleted(localEnvelope("rid-alice", 0), userDef.name, Ref("u1"), Version(1))
          )
        )
        assertEquals(next.pending, List(pending))
  }

  test("dispatch: a restricted referrer skips invariants the server may satisfy") {
    val state = Optimistic.State(
      confirmed = TypedDb.detached(
        DbConsistency.buildOrThrow(
          List(
            row(SavedCity(RefTo("c1"), Instant.EPOCH, Instant.EPOCH, "Recife")),
            row(
              WeatherActivity(RefTo("a1"), Instant.EPOCH, Instant.EPOCH, "Beach", Some(RefTo("c1")))
            ),
            row(CityForecast(RefTo("f1"), Instant.EPOCH, Instant.EPOCH, RefTo("c1")))
          ),
          forecastDefs.values.toList
        )
      ),
      pending = Nil
    )
    Optimistic.dispatch(
      state,
      forecastDefs,
      DeleteRowSpec(cityDef.name),
      DeleteRow("c1"),
      None,
      ClientReqId("rid-city"),
      SystemClock,
      activityNeedsItsCity
    ) match
      case Left(errs) => fail(s"the server decides this delete, dispatch refused it: $errs")
      case Right((next, pending)) =>
        assertEquals(
          withEpochTimestamps(pending.events),
          List(
            Event.EntityDeleted(localEnvelope("rid-city", 0), cityDef.name, Ref("c1"), Version(1))
          )
        )
        assertEquals(next.pending, List(pending))
  }

  test("dispatch: a hint without deletes keeps exactly its own events") {
    val confirmed: RawDb = Map(
      userDef.name -> Map(Ref("u1") -> Map("name" -> Json.fromString("Alice"))),
      postDef.name -> Map(
        Ref("p1") -> Map("title" -> Json.fromString("first"), "author" -> Json.fromString("u1"))
      )
    )
    Optimistic.dispatch(
      Optimistic.State(TypedDb.detached(confirmed), Nil),
      defs,
      CreatePostSpec,
      CreatePost("second", "u1"),
      None,
      ClientReqId("rid-second"),
      SystemClock
    ) match
      case Left(errs) => fail(s"unexpected errors: $errs")
      case Right((_, pending)) =>
        assertEquals(
          withEpochTimestamps(pending.events),
          List(
            Event.EntityCreated(
              localEnvelope("rid-second", 0),
              postDef.name,
              Ref("local:rid-second:0"),
              Map("title" -> Json.fromString("second"), "author" -> Json.fromString("u1")),
              Version(1)
            )
          )
        )
  }
