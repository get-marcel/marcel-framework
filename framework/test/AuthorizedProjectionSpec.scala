package marcel.test

import java.time.Instant
import java.util.concurrent.atomic.AtomicReference

import io.circe.{Decoder, Encoder, Json}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.schema.*
import marcel.sync.*
import marcel.values.*
import marcel.write.*
import marcel.appaccess.{AppMembership, MembershipStatus, RemovedFrom}
import munit.FunSuite

class AuthorizedProjectionSpec extends FunSuite:
  final case class Context(canManage: Boolean, publicMessage: String)
  private given Encoder.AsObject[Context] = Encoder.AsObject.derived
  private given Decoder[Context] = Decoder.derived

  private val note =
    EntityDef[Json](EntityName("note"), Map("title" -> FieldDef.Str(required = true)))
  private val activity = EntityDef[Json](
    EntityName("activity"),
    Map("title" -> FieldDef.Str(required = true)),
    unbounded = true
  )
  private val live = EntityDef[Json](
    EntityName("live"),
    Map("title" -> FieldDef.Str(required = true)),
    ephemeral = true
  )
  private val facts =
    EntityDef[Json](EntityName("facts"), Map("canManage" -> FieldDef.Bool(required = true)))
  private val defs = Runtime.entityDefsByName(List(note, activity, live, facts))
  private val user = User(
    RefTo[User]("user-1"),
    Instant.EPOCH,
    Instant.EPOCH,
    Email.unsafe("ada@example.com"),
    true,
    PermissionScopes.empty
  )
  private val membership = AppMembership(
    RefTo[AppMembership]("member-1"),
    Instant.EPOCH,
    Instant.EPOCH,
    None,
    MembershipStatus.Active,
    Some(user.id)
  )
  private val noteRef = Ref("note-1")
  private val activityRef = Ref("activity-1")
  private val liveRef = Ref("live-1")
  private val factRef = Ref("fact-1")
  private val requestId = ClientReqId("request-1")

  private val policy: ReadPolicy.Aux[Any, Context] = new ReadPolicy[Any]:
    type AuthContext = Context
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Context =
      val permitted = db.rawDb
        .get(facts.name)
        .flatMap(_.get(factRef))
        .flatMap(_.get("canManage"))
        .contains(Json.True)
      Context(actor.isDefined && permitted, actor.fold("visitor")(_ => "member"))
    def rules: ReadRules[Any, Context] = ReadRules.unsafePartial(
      ReadRuleEntry(
        note,
        ReadRule.fromPredicate(
          ReadPredicate.auth[Any, Context, Json]((_, context) => context.canManage)
        )
      ),
      ReadRuleEntry(activity, ReadRule.public[Any, Context, Json]),
      ReadRuleEntry(live, ReadRule.public[Any, Context, Json]),
      ReadRuleEntry(facts, ReadRule.hidden[Any, Context, Json])
    )
  private val projection =
    new AuthorizedProjection(policy, defs, NoLiveQueries.evaluator, MigrationRegistry.empty)

  private def row[A: Encoder](value: A): EntityInstance = value.asJson.asObject.get.toMap
  private def position(revision: Int, incarnation: String = "runtime-a"): PublishedPosition =
    decode[PublishedPosition](
      s"""{"incarnation":"$incarnation","revision":"$revision"}"""
    ).toOption.get
  private def state(
      revision: Int,
      canManage: Boolean = true,
      status: MembershipStatus = MembershipStatus.Active
  ): PublishedState =
    val rows: RawDb = Map(
      MarcelEntity.of[User].name -> Map(user.id.toRef -> row(user)),
      MarcelEntity.of[AppMembership].name -> Map(
        membership.id.toRef -> row(membership.copy(status = status))
      ),
      facts.name -> Map(factRef -> Map("canManage" -> Json.fromBoolean(canManage))),
      note.name -> Map(
        noteRef -> Map(
          "id" -> Json.fromString(noteRef.value),
          "title" -> Json.fromString("protected")
        )
      ),
      activity.name -> Map(
        activityRef -> Map(
          "id" -> Json.fromString(activityRef.value),
          "title" -> Json.fromString("activity")
        )
      ),
      live.name -> Map(
        liveRef -> Map(
          "id" -> Json.fromString(liveRef.value),
          "title" -> Json.fromString("connected")
        )
      )
    )
    PublishedState(CommittedState(rows, EventId(s"cursor-$revision"), None), position(revision))
  extension (published: PublishedState)
    private def withRows(rows: RawDb): PublishedState =
      published.copy(state = published.state.copy(rows = rows))

  private def commit(before: PublishedState, after: PublishedState, events: List[Event]): Commit =
    Commit
      .between(events, before.state, after.state)
      .copy(publication = Some(PublicationSpan(before.position, after.position)))
  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.ofEpochMilli(1L), TxnId("transaction-1"))
  private def invoked: Event = Event.CommandInvoked(
    envelope("command-1"),
    CommandName("change"),
    Map.empty,
    Some(user.id),
    requestId,
    Some(keptNewer)
  )
  private val keptNewer =
    ComparedArguments(EventId("seen"), List("note"), Map("note" -> Json.fromString("newer")))
  private def baseline(
      state: PublishedState,
      covers: Set[CoveringKey] = Set.empty
  ): AuthorizedBaseline[Context] =
    projection.baseline(state, Some(user.id), covers)

  test("session bootstrap and rebase share the authorized online presence snapshot"):
    val current = state(1)
    val online = Some(Set(noteRef.value, activityRef.value, "hidden"))
    val AuthorizedSessionStep(opened, frames, _) =
      projection.openSession(
        current,
        Some(user.id),
        SyncBootstrapRequest(Set.empty, None, Set.empty),
        online
      )
    assertEquals(
      frames,
      List(
        SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(projection.snapshot(opened))),
        SyncServerFrame.PresenceSnapshot(Set(noteRef.value, activityRef.value))
      )
    )
    val AuthorizedSessionStep(_, rebased, _) = projection.sessionStep(
      opened,
      Some(user.id),
      AuthorizedSessionInput.Rebase(1, state(2, canManage = false), Set.empty, Set.empty),
      online
    )
    assertEquals(rebased.last, SyncServerFrame.PresenceSnapshot(Set(activityRef.value)))
    val AuthorizedSessionStep(_, absent, _) =
      projection.openSession(
        current,
        Some(user.id),
        SyncBootstrapRequest(Set.empty, None, Set.empty),
        None
      )
    assertEquals(
      absent,
      List(SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(projection.snapshot(opened))))
    )

  test("viewer resolution returns current admitted User, app context, and page viewer together"):
    val resolved = AuthorizedViewer.resolve(Some(user.id), state(1).db, Context(true, "member"))
    assertEquals(resolved, AuthorizedViewer.Admitted(user, Context(true, "member")))
    assertEquals(resolved.actor, Some(user))
    assertEquals(resolved.authContext, Context(true, "member"))
    assertEquals(resolved.pageViewer, Viewer.LoggedIn(user))
    assertEquals(AuthorizedViewer.of(Some(user), Context(true, "member")), resolved)
    val removed = AuthorizedViewer.resolve(
      Some(user.id),
      state(2, status = MembershipStatus.Removed(RemovedFrom.Active)).db,
      Context(false, "visitor")
    )
    assertEquals(removed, AuthorizedViewer.Anonymous(Context(false, "visitor")))
    assertEquals(removed.actor, None)
    assertEquals(removed.authContext, Context(false, "visitor"))
    assertEquals(removed.pageViewer, Viewer.Anonymous)

  test("Unit context still carries scopes and cannot hide removal or restoration"):
    val scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))
    val active = state(1).rows
      .updated(MarcelEntity.of[User].name, Map(user.id.toRef -> row(user.copy(scopes = scopes))))
    val admitted = AuthorizedViewer.resolve(Some(user.id), TypedDb.detached(active), ())
    assertEquals(admitted, AuthorizedViewer.Admitted(user.copy(scopes = scopes), ()))
    val removed = active.updated(
      MarcelEntity.of[AppMembership].name,
      Map(
        membership.id.toRef -> row(
          membership.copy(status = MembershipStatus.Removed(RemovedFrom.Active))
        )
      )
    )
    assertEquals(
      AuthorizedViewer.resolve(Some(user.id), TypedDb.detached(removed), ()),
      AuthorizedViewer.Anonymous(())
    )
    assertEquals(
      AuthorizedViewer.resolve(Some(user.id), TypedDb.detached(active), ()),
      admitted
    )

  test("snapshot contains bounded authorized rows and only requested unbounded rows"):
    val current = state(1)
    val emptyCover = projection.snapshot(baseline(current))
    assertEquals(emptyCover.position, position(1))
    assertEquals(emptyCover.viewer, AuthorizedViewer.Admitted(user, Context(true, "member")))
    assertEquals(emptyCover.rows.keySet, Set(note.name, live.name))
    val key: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val covered = projection.snapshot(baseline(current, Set(key)))
    assertEquals(covered.rows(activity.name), current.rows(activity.name))
    assertEquals(covered.covers, CoverState(Set(key)))
    assertEquals(
      projection.snapshot(baseline(state(2, canManage = false))).rows.keySet,
      Set(live.name)
    )

  test("hidden authorization changes produce a complete viewer even with no visible row patch"):
    val before =
      state(1, canManage = false).withRows(state(1, canManage = false).rows - note.name)
    val after = state(2).withRows(state(2).rows - note.name)
    val changed = commit(
      before,
      after,
      List(
        Event.FieldUpdated(
          envelope("facts-2"),
          facts.name,
          factRef,
          Map("canManage" -> Json.True),
          Version(1)
        )
      )
    )
    val AuthorizedAdvance(next, delta, _, _) = projection.advance(
      baseline(before),
      Some(user.id),
      PublishedCommit(before.position, after.position, changed)
    )
    assertEquals(delta.patch.upserts, Map.empty)
    assertEquals(delta.patch.deletes, Map.empty)
    assertEquals(delta.viewer, AuthorizedViewer.Admitted(user, Context(true, "member")))
    assertEquals(delta.position, position(2))
    assertEquals(next.published.rows, after.rows)

  final case class ScopeLink(
      id: RefTo[ScopeLink],
      createdAt: Instant,
      updatedAt: Instant,
      ownerId: RefTo[User]
  ) extends Entity[ScopeLink] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  test("native scope events invalidate derived dependencies on another User"):
    val linkedDef = MarcelEntity.of[ScopeLink]
    val linkedDefs = defs.updated(linkedDef.name, linkedDef)
    val target = user.copy(
      id = RefTo[User]("other-user"),
      scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))
    )
    val link = ScopeLink(RefTo[ScopeLink]("link"), Instant.EPOCH, Instant.EPOCH, target.id)
    val linkedPolicy: ReadPolicy.Aux[Any, Unit] = new ReadPolicy[Any]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
      def rules: ReadRules[Any, Unit] = ReadRules.unsafePartial(
        ReadRuleEntry(
          linkedDef,
          ReadRule.fromPredicate(
            ReadPredicate.viaRef[Any, Unit, ScopeLink, User](_.ownerId)(
              ReadPredicate.auth((user, _) => user.scopes.has(PermissionScope.MarcelAdmin))
            )
          )
        )
      )
    val before = state(1).rows
      .updated(
        MarcelEntity.of[User].name,
        Map(user.id.toRef -> row(user), target.id.toRef -> row(target))
      )
      .updated(linkedDef.name, Map(link.id.toRef -> row(link)))
    val revoke =
      Event.UserScopesRevoked(envelope("other-revoke"), target.id, Set(PermissionScope.MarcelAdmin))
    val after = Projection.applyEvent(before, revoke, linkedDefs)
    val visible = linkedPolicy.visibleDb(Some(user.id), TypedDb.detached(before), linkedDefs)
    assertEquals(visible, Map(linkedDef.name -> Map(link.id.toRef -> row(link))))
    val removed = linkedPolicy.patchForCommit(
      Some(user.id),
      Commit(List(revoke), before, after, EventId("c1"), EventId("c2")),
      linkedDefs
    )
    assertEquals(removed.deletes, Map(linkedDef.name -> Set(link.id.toRef)))
    val grant =
      Event.UserScopesGranted(envelope("other-grant"), target.id, Set(PermissionScope.MarcelAdmin))
    val restored = Projection.applyEvent(after, grant, linkedDefs)
    val added = linkedPolicy.patchForCommit(
      Some(user.id),
      Commit(List(grant), after, restored, EventId("c2"), EventId("c3")),
      linkedDefs
    )
    assertEquals(added.upserts, Map(linkedDef.name -> Map(link.id.toRef -> row(link))))

  private val scopedPolicy: ReadPolicy.Aux[Any, Unit] = new ReadPolicy[Any]:
    type AuthContext = Unit
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
    def rules: ReadRules[Any, Unit] = ReadRules.unsafePartial(
      ReadRuleEntry(
        note,
        ReadRule.fromAccess(AccessRule.requireScope[Any, Json](PermissionScope.MarcelAdmin))
      ),
      ReadRuleEntry(
        activity,
        ReadRule.fromAccess(AccessRule.requireScope[Any, Json](PermissionScope.MarcelAdmin))
      ),
      ReadRuleEntry(live, ReadRule.public[Any, Unit, Json])
    )

  private def scopedState(revision: Int, hasScope: Boolean): PublishedState =
    val current = state(revision)
    val scopes =
      if hasScope then PermissionScopes(Set(PermissionScope.MarcelAdmin))
      else PermissionScopes.empty
    current.withRows(
      current.rows
        .updated(MarcelEntity.of[User].name, Map(user.id.toRef -> row(user.copy(scopes = scopes))))
    )

  test("ReadPolicy native scope revocation and grant reevaluate rows with Unit context"):
    val before = scopedState(1, hasScope = true)
    val after = scopedState(2, hasScope = false)
    val revoke = commit(
      before,
      after,
      List(Event.UserScopesRevoked(envelope("revoke"), user.id, Set(PermissionScope.MarcelAdmin)))
    )
    val removed = scopedPolicy.patchForCommit(Some(user.id), revoke, defs)
    assertEquals(removed.upserts, Map.empty)
    assertEquals(removed.deletes, Map(note.name -> Set(noteRef), activity.name -> Set(activityRef)))
    val restored = scopedState(3, hasScope = true)
    val grant = commit(
      after,
      restored,
      List(Event.UserScopesGranted(envelope("grant"), user.id, Set(PermissionScope.MarcelAdmin)))
    )
    val added = scopedPolicy.patchForCommit(Some(user.id), grant, defs)
    assertEquals(
      added.upserts,
      Map(note.name -> restored.rows(note.name), activity.name -> restored.rows(activity.name))
    )
    assertEquals(added.deletes, Map.empty)

  test("scope revocation removes covered rows and denies later unrequested hydration until grant"):
    val scoped =
      new AuthorizedProjection(scopedPolicy, defs, NoLiveQueries.evaluator, MigrationRegistry.empty)
    val otherRef = Ref("activity-unrequested")
    val initial = scopedState(1, hasScope = true)
    val before = initial.withRows(
      initial.rows.updated(
        activity.name,
        initial
          .rows(activity.name)
          .updated(
            otherRef,
            Map("id" -> otherRef.value.asJson, "title" -> "never requested".asJson)
          )
      )
    )
    val revoked = scopedState(2, hasScope = false)
      .withRows(before.rows.updated(MarcelEntity.of[User].name, Map(user.id.toRef -> row(user))))
    val revoke = commit(
      before,
      revoked,
      List(
        invoked,
        Event.UserScopesRevoked(envelope("revoke"), user.id, Set(PermissionScope.MarcelAdmin))
      )
    )
    val cover: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val initialBaseline = scoped.baseline(before, Some(user.id), Set(cover))
    val AuthorizedAdvance(next, delta, _, _) = scoped.advance(
      initialBaseline,
      Some(user.id),
      PublishedCommit(before.position, revoked.position, revoke)
    )
    assertEquals(delta.viewer, AuthorizedViewer.Admitted(user, ()))
    assertEquals(
      delta.patch.deletes,
      Map(note.name -> Set(noteRef), activity.name -> Set(activityRef))
    )
    assertEquals(scoped.snapshot(next).rows, Map(live.name -> before.rows(live.name)))
    val (_, denied) = scoped.hydrate(next, 7, CoveringKey.Row(activity.name, otherRef))
    assertEquals(
      denied,
      Some(
        PositionedHydration(
          revoked.position,
          7,
          Hydrated.Rows(CoveringKey.Row(activity.name, otherRef), false, Map.empty)
        )
      )
    )
    val response = scoped.command(revoked, Some(user.id), revoke, requestId, Nil, Set(cover))
    val AuthorizedUpdate.Delta(ownDelta) = response.update: @unchecked
    assertEquals(ownDelta.viewer, delta.viewer)
    assertEquals(ownDelta.patch.deletes, delta.patch.deletes)
    assertEquals(response.receipt.patch.upserts, Map.empty)
    assertEquals(
      response.receipt.patch.deletes,
      Map(note.name -> Set(noteRef), activity.name -> Set(activityRef, otherRef))
    )
    val restored =
      PublishedState(CommittedState(before.rows, EventId("cursor-3"), None), position(3))
    val grant = commit(
      revoked,
      restored,
      List(Event.UserScopesGranted(envelope("grant"), user.id, Set(PermissionScope.MarcelAdmin)))
    )
    val AuthorizedAdvance(granted, gained, _, _) = scoped.advance(
      next,
      Some(user.id),
      PublishedCommit(revoked.position, restored.position, grant)
    )
    assertEquals(
      gained.patch.upserts,
      Map(
        note.name -> before.rows(note.name),
        activity.name -> Map(activityRef -> before.rows(activity.name)(activityRef))
      )
    )
    val (_, hydrated) = scoped.hydrate(granted, 8, CoveringKey.Row(activity.name, otherRef))
    assertEquals(
      hydrated,
      Some(
        PositionedHydration(
          restored.position,
          8,
          Hydrated.Rows(
            CoveringKey.Row(activity.name, otherRef),
            false,
            Map(activity.name -> Map(otherRef -> before.rows(activity.name)(otherRef)))
          )
        )
      )
    )

  test("cache offers exclude ephemeral covers while bootstrap restores complete live coverage"):
    val liveDefs = defs.updated(
      live.name,
      EntityDef[Json](live.name, live.fields, ephemeral = true, unbounded = true)
    )
    val liveProjection =
      new AuthorizedProjection(policy, liveDefs, NoLiveQueries.evaluator, MigrationRegistry.empty)
    val durable: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val ephemeral: CoveringKey.Row = CoveringKey.Row(live.name, liveRef)
    val current = state(1)
    val baseline = liveProjection.baseline(current, Some(user.id), Set(durable, ephemeral))
    val complete = liveProjection.snapshot(baseline)
    assertEquals(complete.covers, CoverState(Set(durable, ephemeral)))
    assertEquals(complete.rows(live.name), current.rows(live.name))
    val offer = CacheOffer(
      current.position,
      SyncIdentity.of(Some(user.id.value)),
      SyncSchema.hash(liveDefs),
      CachedPrincipal.Admitted(user.id),
      CoverState(Set(durable))
    )
    val reused = liveProjection.bootstrap(
      baseline,
      Some(user.id),
      SyncBootstrapRequest(Set(durable, ephemeral), Some(offer), Set.empty)
    )
    assertEquals(
      reused,
      SyncBootstrap.ReuseCache(
        current.position,
        current.cursor,
        complete.viewer,
        complete.covers,
        Map(live.name -> current.rows(live.name)),
        LiveQueryResults.empty,
        Nil
      )
    )

  test("scope-only publication sends the complete target User with Unit app context"):
    val before = state(1)
    val scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))
    val after = state(2).withRows(
      state(2).rows
        .updated(MarcelEntity.of[User].name, Map(user.id.toRef -> row(user.copy(scopes = scopes))))
    )
    val changed = commit(
      before,
      after,
      List(Event.UserScopesGranted(envelope("scope-2"), user.id, scopes.values))
    )
    val unitProjection =
      new AuthorizedProjection(
        ReadPolicy.unsafeUnfiltered,
        defs,
        NoLiveQueries.evaluator,
        MigrationRegistry.empty
      )
    val AuthorizedAdvance(next, delta, _, _) = unitProjection.advance(
      unitProjection.baseline(before, Some(user.id), Set.empty),
      Some(user.id),
      PublishedCommit(before.position, after.position, changed)
    )
    assertEquals(delta.patch.upserts, Map.empty)
    assertEquals(delta.viewer, AuthorizedViewer.Admitted(user.copy(scopes = scopes), ()))
    assertEquals(next.viewer, delta.viewer)

  test("ordinary command returns its actual delta and explicit own-row coverage"):
    val before = state(1).withRows(state(1).rows - activity.name)
    val after = state(2)
    val changed = commit(
      before,
      after,
      List(
        invoked,
        Event.EntityCreated(
          envelope("activity-created"),
          activity.name,
          activityRef,
          after.rows(activity.name)(activityRef),
          Version(1)
        )
      )
    )
    val response = projection.command(
      after,
      Some(user.id),
      changed,
      requestId,
      Nil,
      Set.empty
    )
    response.update match
      case AuthorizedUpdate.Delta(delta) =>
        assertEquals(delta.basePosition, position(1))
        assertEquals(delta.position, position(2))
        assertEquals(delta.patch.upserts, Map(activity.name -> after.rows(activity.name)))
        assertEquals(
          delta.supplements,
          CoverState(Set(CoveringKey.Row(activity.name, activityRef)))
        )
      case other => fail(s"expected efficient command delta, got $other")
    assertEquals(response.receipt.patch.upserts, Map(activity.name -> after.rows(activity.name)))
    assertEquals(response.receipt.transaction, TxnId("transaction-1"))

  test(
    "intervening revocation replaces command state with a current snapshot and filters the receipt"
  ):
    val before = state(1)
    val commandState = state(2).withRows(
      state(2).rows.updated(
        note.name,
        Map(
          noteRef -> state(2).rows(note.name)(noteRef).updated("title", Json.fromString("changed"))
        )
      )
    )
    val command = commit(
      before,
      commandState,
      List(
        invoked,
        Event.FieldUpdated(
          envelope("note-updated"),
          note.name,
          noteRef,
          Map("title" -> Json.fromString("changed")),
          Version(1)
        )
      )
    )
    val revoked = state(3, canManage = false)
    val response = projection.command(
      revoked,
      Some(user.id),
      command,
      requestId,
      Nil,
      Set.empty
    )
    response.update match
      case AuthorizedUpdate.Snapshot(snapshot) =>
        assertEquals(snapshot.position, position(3))
        assertEquals(snapshot.rows.keySet, Set(live.name))
        assertEquals(snapshot.viewer, AuthorizedViewer.Admitted(user, Context(false, "member")))
      case other => fail(s"expected current fallback snapshot, got $other")
    assertEquals(response.receipt.patch.upserts, Map.empty)

  test("receipt reauthorizes historical bytes while retaining current output coverage"):
    val rowPolicy: ReadPolicy.Aux[Any, Context] = new ReadPolicy[Any]:
      type AuthContext = Context
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Context =
        policy.buildAuthContext(actor)
      def rules: ReadRules[Any, Context] = ReadRules.unsafePartial(
        ReadRuleEntry(
          activity,
          ReadRule.fromPredicate(
            ReadPredicate.auth[Any, Context, Json]((row, context) =>
              context.canManage || row.hcursor.get[String]("title").contains("public")
            )
          )
        )
      )
    val producer =
      new AuthorizedProjection(rowPolicy, defs, NoLiveQueries.evaluator, MigrationRegistry.empty)
    val before = state(1).withRows(state(1).rows - activity.name)
    val privateState = state(2)
    val causal = commit(
      before,
      privateState,
      List(
        invoked,
        Event.EntityCreated(
          envelope("private-created"),
          activity.name,
          activityRef,
          privateState.rows(activity.name)(activityRef),
          Version(1)
        )
      )
    )
    val publicRows = Map(
      activityRef -> privateState
        .rows(activity.name)(activityRef)
        .updated("title", "public".asJson)
    )
    val current = state(3, canManage = false)
      .withRows(state(3, canManage = false).rows.updated(activity.name, publicRows))
    val payload = Map(activity.name -> privateState.rows(activity.name))
    assertEquals(
      rowPolicy.filterReadableRows(Some(user.id), privateState.db, payload, defs),
      payload
    )
    assertEquals(
      rowPolicy.filterReadableRows(Some(user.id), current.db, payload, defs),
      Map.empty
    )
    assertEquals(
      rowPolicy
        .filterReadableRows(Some(user.id), current.db, Map(activity.name -> publicRows), defs),
      Map(activity.name -> publicRows)
    )
    val allowed = producer.command(
      current.withRows(
        current.rows.updated(facts.name, Map(factRef -> Map("canManage" -> Json.True)))
      ),
      Some(user.id),
      causal,
      requestId,
      Nil,
      Set.empty
    )
    assertEquals(
      allowed.receipt.patch.upserts,
      Map(activity.name -> privateState.rows(activity.name))
    )
    val refused = producer.command(current, Some(user.id), causal, requestId, Nil, Set.empty)
    assertEquals(refused.receipt.patch.upserts, Map.empty)
    val AuthorizedUpdate.Snapshot(snapshot) = refused.update: @unchecked
    assertEquals(snapshot.rows, Map(activity.name -> publicRows))
    assertEquals(snapshot.covers, CoverState(Set(CoveringKey.Row(activity.name, activityRef))))
    assertEquals(refused.receipt.clientReqId, requestId)
    assertEquals(refused.receipt.transaction, TxnId("transaction-1"))

  test("awaited and deduplicated command responses use the current canonical snapshot"):
    val before = state(1)
    val after = state(2)
    val command = commit(before, after, List(invoked))
    val effects = List(
      AwaitedEffectReceipt(
        RefTo[TrackedEffect]("effect-1"),
        "Email",
        AwaitedEffectStatus.Sent,
        None
      )
    )
    for causal <- List(command, command.copy(publication = None)) do
      val response = projection.command(
        after,
        Some(user.id),
        causal,
        requestId,
        effects,
        Set.empty
      )
      assertEquals(
        response.update,
        AuthorizedUpdate.Snapshot(projection.snapshot(baseline(after)).held)
      )
      assertEquals(response.receipt.effects, effects)
      assertEquals(
        response.receipt.compared,
        Some(ComparedArguments(after.cursor, List("note"), keptNewer.newer))
      )

  test("a receipt names the arguments the command stored as they came"):
    val sent = Map(
      "title" -> Json.fromString("New"),
      "note" -> Json.fromString("unused"),
      "mode" -> Json.fromString("loud")
    )
    val command = Event.CommandInvoked(
      envelope("command-1"),
      CommandName("change"),
      sent,
      Some(user.id),
      requestId
    )
    val stored = Event.FieldUpdated(
      envelope("stored"),
      activity.name,
      activityRef,
      Map("title" -> Json.fromString("New"), "mode" -> Json.fromString("quiet")),
      Version(1)
    )
    def comparedBy(events: List[Event]): Option[ComparedArguments] =
      val (before, after) = (state(1), state(2))
      projection
        .command(
          after,
          Some(user.id),
          commit(before, after, events),
          requestId,
          Nil,
          Set.empty
        )
        .receipt
        .compared
    assertEquals(
      comparedBy(List(command, stored)),
      Some(ComparedArguments(EventId("cursor-2"), List("title"), Map.empty))
    )
    assertEquals(comparedBy(List(command)), None)

  test("exact cache bootstrap omits durable rows and replaces live rows in one response"):
    val current = state(2)
    val key: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val covered = baseline(current, Set(key))
    val offer = CacheOffer(
      current.position,
      SyncIdentity.of(Some(user.id.value)),
      SyncSchema.hash(defs),
      CachedPrincipal.Admitted(user.id),
      covered.covers
    )
    val request = SyncBootstrapRequest(Set(key), Some(offer), Set.empty)
    val reused = projection.bootstrap(covered, Some(user.id), request)
    assertEquals(
      reused,
      SyncBootstrap.ReuseCache(
        current.position,
        current.cursor,
        covered.viewer,
        covered.covers,
        Map(live.name -> current.rows(live.name)),
        LiveQueryResults.empty,
        Nil
      )
    )
    for invalid <- List(
        offer.copy(position = position(1)),
        offer.copy(position = position(2, "old-runtime")),
        offer.copy(schemaHash = SyncSchemaHash("old-schema")),
        offer.copy(identity = SyncIdentity("another-user")),
        offer.copy(principal = CachedPrincipal.Anonymous),
        offer.copy(covers = CoverState.empty)
      )
    do
      assertEquals(
        projection.bootstrap(covered, Some(user.id), request.copy(cache = Some(invalid))),
        SyncBootstrap.FullSnapshot(projection.snapshot(covered))
      )

  test("anonymous bootstrap supplies anonymous context and validates the cached principal"):
    val current = state(1)
    val anonymous = projection.baseline(current, None, Set.empty)
    val offer = CacheOffer(
      current.position,
      SyncIdentity.of(None),
      SyncSchema.hash(defs),
      CachedPrincipal.Anonymous,
      CoverState.empty
    )
    assertEquals(
      projection
        .bootstrap(anonymous, None, SyncBootstrapRequest(Set.empty, Some(offer), Set.empty)),
      SyncBootstrap.ReuseCache(
        current.position,
        current.cursor,
        AuthorizedViewer.Anonymous(Context(false, "visitor")),
        CoverState.empty,
        Map(live.name -> current.rows(live.name)),
        LiveQueryResults.empty,
        Nil
      )
    )

  test("withOldestCutoff keeps the oldest cutoff an entity's windows reported"):
    val older = Instant.ofEpochMilli(1_000L)
    val newer = Instant.ofEpochMilli(2_000L)
    val first = AuthorizedProjection.withOldestCutoff(Map.empty, activity.name, newer)
    assertEquals(first, Map(activity.name -> newer))
    val widened = AuthorizedProjection.withOldestCutoff(first, activity.name, older)
    assertEquals(widened, Map(activity.name -> older))
    assertEquals(AuthorizedProjection.withOldestCutoff(widened, activity.name, newer), widened)

  test("accumulated Latest cache cannot reuse a freshly narrowed baseline"):
    def activityRow(ref: Ref, createdAt: Long): EntityInstance = Map(
      "id" -> ref.value.asJson,
      EntityRecord.CreatedAtField -> createdAt.asJson,
      "title" -> ref.value.asJson
    )
    val older = Ref("older")
    val newest = Ref("newest")
    val initial = state(1).withRows(
      state(1).rows.updated(
        activity.name,
        Map(
          activityRef -> activityRow(activityRef, 20L),
          older -> activityRow(older, 10L)
        )
      )
    )
    val current = state(2).withRows(
      initial.rows
        .updated(
          activity.name,
          initial.rows(activity.name).updated(newest, activityRow(newest, 30L))
        )
    )
    val key: CoveringKey.Latest = CoveringKey.Latest(activity.name, 1)
    val changed = commit(
      initial,
      current,
      List(
        Event.EntityCreated(
          envelope("newest"),
          activity.name,
          newest,
          current.rows(activity.name)(newest),
          Version(1)
        )
      )
    )
    val AuthorizedAdvance(accumulated, delta, _, _) = projection.advance(
      baseline(initial, Set(key)),
      Some(user.id),
      PublishedCommit(initial.position, current.position, changed)
    )
    assertEquals(accumulated.cutoffs, Map(activity.name -> Instant.ofEpochMilli(20L)))
    assertEquals(delta.patch.upserts(activity.name).keySet, Set(newest))
    val fresh = baseline(current, Set(key))
    assertEquals(fresh.cutoffs, Map(activity.name -> Instant.ofEpochMilli(30L)))
    val offer = CacheOffer(
      current.position,
      SyncIdentity.of(Some(user.id.value)),
      SyncSchema.hash(defs),
      CachedPrincipal.Admitted(user.id),
      accumulated.covers
    )
    assertEquals(
      projection
        .bootstrap(fresh, Some(user.id), SyncBootstrapRequest(Set(key), Some(offer), Set.empty)),
      SyncBootstrap.FullSnapshot(projection.snapshot(fresh))
    )

  test("Latest HTTP command replaces a historical window instead of dropping its old delete"):
    val initial = state(1).withRows(
      state(1).rows.updated(
        activity.name,
        Map(
          activityRef -> Map(
            "id" -> activityRef.value.asJson,
            EntityRecord.CreatedAtField -> 20L.asJson
          ),
          Ref("older") -> Map("id" -> "older".asJson, EntityRecord.CreatedAtField -> 10L.asJson)
        )
      )
    )
    val newest = Ref("newest")
    val before = state(2).withRows(
      initial.rows.updated(
        activity.name,
        initial
          .rows(activity.name)
          .updated(
            newest,
            Map("id" -> newest.value.asJson, EntityRecord.CreatedAtField -> 30L.asJson)
          )
      )
    )
    val after =
      state(3).withRows(
        before.rows.updated(activity.name, before.rows(activity.name) - activityRef)
      )
    val deleted = commit(
      before,
      after,
      List(
        invoked,
        Event.EntityDeleted(envelope("deleted"), activity.name, activityRef, Version(2))
      )
    )
    val response = projection.command(
      after,
      Some(user.id),
      deleted,
      requestId,
      Nil,
      Set(CoveringKey.Latest(activity.name, 1))
    )
    response.update match
      case AuthorizedUpdate.Snapshot(snapshot) =>
        assertEquals(snapshot.rows(activity.name).keySet, Set(newest))
        assertEquals(snapshot.position, after.position)
      case other => fail(s"expected replacement of historical Latest window, got $other")

  test("context codec round trips every server envelope without a Json context"):
    val snapshot = projection.snapshot(baseline(state(1)))
    val delta = AuthorizedDelta(
      position(0),
      position(1),
      DbPatch.empty(snapshot.cursor),
      snapshot.viewer,
      CoverState.empty,
      LiveQueryResults.empty,
      Nil
    )
    val frames: List[SyncServerFrame[Context]] = List(
      SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(snapshot)),
      SyncServerFrame.Bootstrap(
        SyncBootstrap.ReuseCache(
          snapshot.position,
          snapshot.cursor,
          snapshot.viewer,
          snapshot.covers,
          Map.empty,
          LiveQueryResults.empty,
          Nil
        )
      ),
      SyncServerFrame.Rebase(4, snapshot),
      SyncServerFrame.Update(delta),
      SyncServerFrame.Hydration(
        PositionedHydration(
          position(1),
          2,
          Hydrated.Rows(CoveringKey.Row(activity.name, activityRef), false, Map.empty)
        )
      ),
      SyncServerFrame.Pong,
      SyncServerFrame.PresenceSnapshot(Set("visible")),
      SyncServerFrame.PresenceDelta("visible", true),
      SyncServerFrame.PresenceRejected
    )
    frames.foreach(frame =>
      assertEquals(decode[SyncServerFrame[Context]](frame.asJson.noSpaces), Right(frame))
    )
    val response = SyncCommandResponse(
      AuthorizedUpdate.Delta(delta),
      CommandReceipt(requestId, TxnId("txn"), delta.patch, Nil)
    )
    assertEquals(decode[SyncCommandResponse[Context]](response.asJson.noSpaces), Right(response))
    val cache =
      SyncCacheRecordV2(
        2,
        SyncIdentity("identity"),
        SyncSchemaHash("schema"),
        snapshot.held,
        CachedPrincipal.Admitted(user.id)
      )
    assertEquals(decode[SyncCacheRecordV2[Context]](cache.asJson.noSpaces), Right(cache))
    assert(
      decode[SyncServerFrame[Context]](
        """{"patch":{"baseCursor":"a","cursor":"b","upserts":{},"deletes":{}}}"""
      ).isLeft
    )

  test("exhausted Latest cache retains exact reuse with a provably complete collection"):
    val current = state(1)
    val key: CoveringKey.Latest = CoveringKey.Latest(activity.name, 5)
    val complete = baseline(current, Set(key))
    val offer = CacheOffer(
      current.position,
      SyncIdentity.of(Some(user.id.value)),
      SyncSchema.hash(defs),
      CachedPrincipal.Admitted(user.id),
      complete.covers
    )
    assertEquals(
      projection
        .bootstrap(complete, Some(user.id), SyncBootstrapRequest(Set(key), Some(offer), Set.empty)),
      SyncBootstrap.ReuseCache(
        current.position,
        current.cursor,
        complete.viewer,
        complete.covers,
        Map(live.name -> current.rows(live.name)),
        LiveQueryResults.empty,
        Nil
      )
    )

  test("unadmitted subjects share an anonymous principal but cannot reuse each other's cache"):
    val current = state(1, status = MembershipStatus.Removed(RemovedFrom.Active))
    val other = RefTo[User]("unadmitted-other")
    val viewer = AuthorizedViewer.Anonymous(Context(false, "visitor"))
    val covered = baseline(current)
    assertEquals(covered.viewer, viewer)
    val offer = CacheOffer(
      current.position,
      SyncIdentity.of(Some(user.id.value)),
      SyncSchema.hash(defs),
      CachedPrincipal.Anonymous,
      CoverState.empty
    )
    assertEquals(
      projection
        .bootstrap(covered, Some(user.id), SyncBootstrapRequest(Set.empty, Some(offer), Set.empty)),
      SyncBootstrap.ReuseCache(
        current.position,
        current.cursor,
        viewer,
        CoverState.empty,
        Map(live.name -> current.rows(live.name)),
        LiveQueryResults.empty,
        Nil
      )
    )
    for subject <- List(None, Some(other)) do
      val otherBaseline = projection.baseline(current, subject, Set.empty)
      assertEquals(otherBaseline.viewer, viewer)
      assertEquals(
        projection.bootstrap(
          otherBaseline,
          subject,
          SyncBootstrapRequest(Set.empty, Some(offer), Set.empty)
        ),
        SyncBootstrap.FullSnapshot(projection.snapshot(otherBaseline))
      )

  test("every awaited status retains its literal wire name and round trips"):
    val cases = List(
      AwaitedEffectStatus.Sent -> "sent",
      AwaitedEffectStatus.Skipped -> "skipped",
      AwaitedEffectStatus.Failed -> "failed",
      AwaitedEffectStatus.NeedsManualReconciliation -> "needsManualReconciliation",
      AwaitedEffectStatus.LocalCompletionFailed -> "localCompletionFailed",
      AwaitedEffectStatus.Pending -> "pending"
    )
    assertEquals(cases.map(_._1).toSet, AwaitedEffectStatus.values.toSet)
    cases.foreach { (value, name) =>
      assertEquals(value.asJson, name.asJson)
      assertEquals(decode[AwaitedEffectStatus](name.asJson.noSpaces), Right(value))
    }
    assert(decode[AwaitedEffectStatus]("\"unknown\"").isLeft)

  test("session rebase skips stale publications before ordered hydration and future updates"):
    val before = state(1)
    val current = state(2, canManage = false)
    val changed = commit(
      before,
      current,
      List(
        Event.FieldUpdated(
          envelope("revoke"),
          facts.name,
          factRef,
          Map("canManage" -> Json.False),
          Version(2)
        )
      )
    )
    val publication = PublishedCommit(before.position, current.position, changed)
    val key: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val AuthorizedSessionStep(rebased, frames, _) = projection.sessionStep(
      baseline(before),
      Some(user.id),
      AuthorizedSessionInput.Rebase(7, current, Set(key), Set.empty),
      Some(Set(noteRef.value, activityRef.value, "hidden"))
    )
    assertEquals(
      frames,
      List(
        SyncServerFrame.Rebase(7, projection.snapshot(baseline(current, Set(key)))),
        SyncServerFrame.PresenceSnapshot(Set(activityRef.value))
      )
    )
    for stale <- List(publication, publication.copy(position = before.position)) do
      assertEquals(
        projection
          .sessionStep(rebased, Some(user.id), AuthorizedSessionInput.Publication(stale), None),
        AuthorizedSessionStep(rebased, Nil, Nil)
      )
    val AuthorizedSessionStep(hydrated, hydration, _) =
      projection.sessionStep(rebased, Some(user.id), AuthorizedSessionInput.Subscribe(8, key), None)
    assertEquals(
      hydration,
      List(
        SyncServerFrame.Hydration(
          PositionedHydration(
            current.position,
            8,
            Hydrated.Rows(key, false, Map(activity.name -> current.rows(activity.name)))
          )
        )
      )
    )
    val restored = state(3)
    val restoration = PublishedCommit(
      current.position,
      restored.position,
      commit(
        current,
        restored,
        List(
          Event.FieldUpdated(
            envelope("restore"),
            facts.name,
            factRef,
            Map("canManage" -> Json.True),
            Version(3)
          )
        )
      )
    )
    val AuthorizedSessionStep(next, updates, _) = projection.sessionStep(
      hydrated,
      Some(user.id),
      AuthorizedSessionInput.Publication(restoration),
      Some(Set(noteRef.value))
    )
    updates match
      case List(SyncServerFrame.Update(delta), SyncServerFrame.PresenceDelta(id, true)) =>
        assertEquals(id, noteRef.value)
        assertEquals(delta.basePosition, current.position)
        assertEquals(delta.position, restored.position)
        assertEquals(delta.viewer.authContext, Context(true, "member"))
        assertEquals(delta.patch.upserts(note.name), restored.rows(note.name))
      case other => fail(s"expected ordered update and gained presence, got $other")
    assertEquals(next.published, restored)

  test("session publication emits lost presence and hides subjects outside its current view"):
    val before = state(1)
    val after = state(2, canManage = false)
    val publication = PublishedCommit(
      before.position,
      after.position,
      commit(
        before,
        after,
        List(
          Event.FieldUpdated(
            envelope("revoke"),
            facts.name,
            factRef,
            Map("canManage" -> Json.False),
            Version(2)
          )
        )
      )
    )
    val AuthorizedSessionStep(next, frames, _) = projection.sessionStep(
      baseline(before),
      Some(user.id),
      AuthorizedSessionInput.Publication(publication),
      Some(Set.empty)
    )
    frames match
      case List(SyncServerFrame.Update(delta), SyncServerFrame.PresenceDelta(id, false)) =>
        assertEquals(id, noteRef.value)
        assertEquals(delta.patch.deletes, Map(note.name -> Set(noteRef)))
      case other => fail(s"expected update before lost presence, got $other")
    assertEquals(
      projection.sessionStep(
        next,
        Some(user.id),
        AuthorizedSessionInput.Presence(noteRef.value, true),
        Some(Set(noteRef.value))
      ),
      AuthorizedSessionStep(next, Nil, Nil)
    )
    assertEquals(
      projection.sessionStep(
        next,
        Some(user.id),
        AuthorizedSessionInput.Presence(activityRef.value, true),
        Some(Set(activityRef.value))
      ),
      AuthorizedSessionStep(
        next,
        List(SyncServerFrame.PresenceDelta(activityRef.value, true)),
        Nil
      )
    )
    assertEquals(
      projection.sessionStep(
        next,
        Some(user.id),
        AuthorizedSessionInput.Presence(activityRef.value, true),
        None
      ),
      AuthorizedSessionStep(next, Nil, Nil)
    )

  test("ByRef reference moves remove old members and retain rows in another installed cover"):
    val keyA: CoveringKey.ByRef = CoveringKey.ByRef(activity.name, "topicId", Ref("topic-a"))
    val keyB: CoveringKey.ByRef = CoveringKey.ByRef(activity.name, "topicId", Ref("topic-b"))
    val rowKey: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val initial = state(1).withRows(
      state(1).rows.updated(
        activity.name,
        Map(
          activityRef -> state(1)
            .rows(activity.name)(activityRef)
            .updated("topicId", "topic-a".asJson)
        )
      )
    )
    val movedRow = initial.rows(activity.name)(activityRef).updated("topicId", "topic-b".asJson)
    val moved =
      state(2).withRows(initial.rows.updated(activity.name, Map(activityRef -> movedRow)))
    val move = commit(
      initial,
      moved,
      List(
        Event.FieldUpdated(
          envelope("move-topic"),
          activity.name,
          activityRef,
          Map("topicId" -> "topic-b".asJson),
          Version(2)
        )
      )
    )
    for other <- List(
        Set.empty[CoveringKey],
        Set[CoveringKey](keyB),
        Set[CoveringKey](rowKey),
        Set[CoveringKey](CoveringKey.Latest(activity.name, 1))
      )
    do
      val (hydrated, hydration) = projection.hydrate(baseline(initial, other), 1, keyA)
      assertEquals(
        hydration.collect { case PositionedHydration(_, _, Hydrated.Rows(_, _, rows)) => rows },
        Some(Map(activity.name -> initial.rows(activity.name)))
      )
      val AuthorizedAdvance(_, delta, _, _) = projection.advance(
        hydrated,
        Some(user.id),
        PublishedCommit(initial.position, moved.position, move)
      )
      assertEquals(delta.position, moved.position)
      if other.isEmpty then
        assertEquals(delta.patch.upserts, Map.empty)
        assertEquals(delta.patch.deletes, Map(activity.name -> Set(activityRef)))
      else
        assertEquals(delta.patch.upserts, Map(activity.name -> Map(activityRef -> movedRow)))
        assertEquals(delta.patch.deletes, Map.empty)

  test("ByRef caches fall back after reference moves and revocation unless collection is complete"):
    val gated: ReadPolicy.Aux[Any, Context] = new ReadPolicy[Any]:
      type AuthContext = Context
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Context =
        policy.buildAuthContext(actor)
      def rules: ReadRules[Any, Context] = ReadRules.unsafePartial(
        ReadRuleEntry(
          activity,
          ReadRule.fromPredicate(
            ReadPredicate.auth[Any, Context, Json]((_, context) => context.canManage)
          )
        )
      )
    val producer =
      new AuthorizedProjection(gated, defs, NoLiveQueries.evaluator, MigrationRegistry.empty)
    val key: CoveringKey.ByRef = CoveringKey.ByRef(activity.name, "topicId", Ref("topic-a"))
    val initial = state(1).withRows(
      state(1).rows.updated(
        activity.name,
        Map(
          activityRef -> state(1)
            .rows(activity.name)(activityRef)
            .updated("topicId", "topic-a".asJson)
        )
      )
    )
    val movedRow = initial.rows(activity.name)(activityRef).updated("topicId", "topic-b".asJson)
    val moved =
      state(2).withRows(initial.rows.updated(activity.name, Map(activityRef -> movedRow)))
    val revoked = state(3, canManage = false)
      .withRows(moved.rows.updated(facts.name, Map(factRef -> Map("canManage" -> Json.False))))
    val (hydrated, hydration) =
      producer.hydrate(producer.baseline(initial, Some(user.id), Set.empty), 1, key)
    assertEquals(
      hydration.collect { case PositionedHydration(_, _, Hydrated.Rows(_, _, rows)) => rows },
      Some(Map(activity.name -> initial.rows(activity.name)))
    )
    val move = commit(
      initial,
      moved,
      List(
        Event.FieldUpdated(
          envelope("move"),
          activity.name,
          activityRef,
          Map("topicId" -> "topic-b".asJson),
          Version(2)
        )
      )
    )
    val AuthorizedAdvance(advanced, delta, _, _) = producer.advance(
      hydrated,
      Some(user.id),
      PublishedCommit(initial.position, moved.position, move)
    )
    assertEquals(delta.patch.deletes, Map(activity.name -> Set(activityRef)))
    val AuthorizedAdvance(denied, revocation, _, _) = producer.advance(
      advanced,
      Some(user.id),
      PublishedCommit(moved.position, revoked.position, commit(moved, revoked, Nil))
    )
    assertEquals(revocation.viewer, AuthorizedViewer.Admitted(user, Context(false, "member")))
    assertEquals(producer.snapshot(denied).rows, Map.empty)
    for current <- List(moved, revoked) do
      val fresh = producer.baseline(current, Some(user.id), Set(key))
      val offer = CacheOffer(
        current.position,
        SyncIdentity.of(Some(user.id.value)),
        SyncSchema.hash(defs),
        CachedPrincipal.Admitted(user.id),
        fresh.covers
      )
      assertEquals(
        producer
          .bootstrap(fresh, Some(user.id), SyncBootstrapRequest(Set(key), Some(offer), Set.empty)),
        SyncBootstrap.FullSnapshot(producer.snapshot(fresh))
      )
    val completeKeys = Set(key, CoveringKey.Latest(activity.name, 1))
    val complete = producer.baseline(moved, Some(user.id), completeKeys)
    val offer = CacheOffer(
      moved.position,
      SyncIdentity.of(Some(user.id.value)),
      SyncSchema.hash(defs),
      CachedPrincipal.Admitted(user.id),
      complete.covers
    )
    assertEquals(
      producer.bootstrap(
        complete,
        Some(user.id),
        SyncBootstrapRequest(completeKeys, Some(offer), Set.empty)
      ),
      SyncBootstrap.ReuseCache(
        moved.position,
        moved.cursor,
        complete.viewer,
        complete.covers,
        Map.empty,
        LiveQueryResults.empty,
        Nil
      )
    )

  test("cache keys use explicit identity and normalized app schema inputs"):
    assertEquals(SyncIdentity.of(None).value, "anon")
    assertEquals(SyncIdentity.of(Some("user-1")).value, "f42e5124:97431e2f")
    assertEquals(SyncSchema.hash(Map(note.name -> note)).value, SchemaHash.of(List(note)))
    assertNotEquals(
      SyncSchema.hash(Map(note.name -> note)),
      SyncSchema.hash(Map(note.name -> EntityDef[Json](note.name, note.fields, ephemeral = true)))
    )
    assertEquals(
      SyncSchema
        .hash(Map(note.name -> EntityDef[Json](note.name, note.fields, unbounded = true)))
        .value,
      SchemaHash.of(List(EntityDef[Json](note.name, note.fields, unbounded = true)))
    )

  test("cache identity and schema values keep their string wire representation"):
    val identity = SyncIdentity("principal-key")
    val schema = SyncSchemaHash("schema-key")
    assertEquals(identity.value, "principal-key")
    assertEquals(schema.value, "schema-key")
    assertEquals(identity.asJson, Json.fromString("principal-key"))
    assertEquals(schema.asJson, Json.fromString("schema-key"))
    assertEquals(decode[SyncIdentity]("\"principal-key\""), Right(identity))
    assertEquals(decode[SyncSchemaHash]("\"schema-key\""), Right(schema))
    val offer =
      CacheOffer(position(1), identity, schema, CachedPrincipal.Anonymous, CoverState.empty)
    assertEquals(offer.asJson.hcursor.get[String]("identity"), Right("principal-key"))
    assertEquals(offer.asJson.hcursor.get[String]("schemaHash"), Right("schema-key"))
    assertEquals(decode[CacheOffer](offer.asJson.noSpaces), Right(offer))

  test("positioned hydration and bootstrap share window clamping and minimum cutoffs"):
    val rows = List(30L, 20L, 10L).map { createdAt =>
      val ref = Ref(s"activity-$createdAt")
      ref -> Map(
        "id" -> ref.value.asJson,
        EntityRecord.CreatedAtField -> createdAt.asJson,
        "title" -> s"activity $createdAt".asJson
      )
    }.toMap
    val current = state(1).withRows(state(1).rows.updated(activity.name, rows))
    val initial = baseline(current)
    val one: CoveringKey.Latest = CoveringKey.Latest(activity.name, 1)
    val two: CoveringKey.Latest = CoveringKey.Latest(activity.name, 2)
    val (first, firstHydration) = projection.hydrate(initial, 4, one)
    assertEquals(first.cutoffs, Map(activity.name -> Instant.ofEpochMilli(30L)))
    assertEquals(
      firstHydration,
      Some(
        PositionedHydration(
          position(1),
          4,
          Hydrated.Rows(
            one,
            false,
            Map(activity.name -> Map(Ref("activity-30") -> rows(Ref("activity-30"))))
          )
        )
      )
    )
    val (second, _) = projection.hydrate(first, 5, two)
    val (repeated, _) = projection.hydrate(second, 6, one)
    assertEquals(second.cutoffs, Map(activity.name -> Instant.ofEpochMilli(20L)))
    assertEquals(repeated.cutoffs, Map(activity.name -> Instant.ofEpochMilli(20L)))
    assertEquals(second, baseline(current, Set(one, two)))
    val oversized: CoveringKey.Latest =
      CoveringKey.Latest(activity.name, CoveringKey.MaxLatestWindow + 1)
    val clamped: CoveringKey.Latest = CoveringKey.Latest(activity.name, CoveringKey.MaxLatestWindow)
    val (complete, hydration) = projection.hydrate(repeated, 7, oversized)
    assertEquals(
      hydration,
      Some(
        PositionedHydration(
          position(1),
          7,
          Hydrated.Rows(clamped, true, Map(activity.name -> rows))
        )
      )
    )
    assertEquals(complete.cutoffs, Map(activity.name -> Instant.EPOCH))
    assertEquals(complete.covers.latestExhausted, Set(activity.name))

  test("positioned hydration rejects invalid covers and uses the current authorized rows"):
    val initial = baseline(state(1))
    for invalid <- List(
        CoveringKey.Row(note.name, noteRef),
        CoveringKey.Row(EntityName("unknown"), activityRef),
        CoveringKey.Latest(activity.name, 0),
        CoveringKey.Latest(activity.name, -1)
      )
    do assertEquals(projection.hydrate(initial, 2, invalid), (initial, None))
    val denied = new AuthorizedProjection(
      ReadPolicy.denyAll,
      defs,
      NoLiveQueries.evaluator,
      MigrationRegistry.empty
    )
    val current = denied.baseline(state(2), Some(user.id), Set.empty)
    val key: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    val (next, hydration) = denied.hydrate(current, 3, key)
    assertEquals(
      hydration,
      Some(PositionedHydration(position(2), 3, Hydrated.Rows(key, false, Map.empty)))
    )
    assertEquals(next.covers, CoverState(Set(key)))
    assertEquals(denied.snapshot(next).rows, Map.empty)

  test("coverage projection selects exact rows and filters unrequested partial changes"):
    val current = state(1)
    val readable = policy.viewerRows(Some(user.id), current.db, defs)
    val key: CoveringKey.Row = CoveringKey.Row(activity.name, activityRef)
    assertEquals(
      AuthorizedProjection.hydrationRows(readable, key),
      (Map(activity.name -> current.rows(activity.name)), false, None)
    )
    assertEquals(
      AuthorizedProjection.hydrationRows(readable, CoveringKey.Latest(activity.name, 1)),
      (Map(activity.name -> current.rows(activity.name)), true, Some(Instant.EPOCH))
    )
    val patch = DbPatch(
      EventId("before"),
      current.cursor,
      Map(activity.name -> current.rows(activity.name)),
      Map.empty
    )
    val publication = commit(state(0), current, Nil)
    assertEquals(
      AuthorizedProjection
        .filterPartialPatch(patch, publication, CoverState.empty, Map.empty, defs)
        .upserts,
      Map.empty
    )
    assertEquals(
      AuthorizedProjection
        .filterPartialPatch(patch, publication, CoverState(Set(key)), Map.empty, defs)
        .upserts,
      Map(activity.name -> current.rows(activity.name))
    )

  private val titlesKey = LiveQueryKey.of(QueryName("titles"), Json.obj())
  private val managedKey = LiveQueryKey.of(QueryName("managed"), Json.obj())
  private val constantKey = LiveQueryKey.of(QueryName("constant"), Json.obj())
  private val unknownKey = LiveQueryKey.of(QueryName("unknown"), Json.obj())
  private val everythingKey = LiveQueryKey.of(QueryName("everything"), Json.obj())
  private val historyKey = LiveQueryKey.of(QueryName("history"), Json.obj())
  private val explosion = new IllegalStateException("explode")

  private def ready[R: Encoder](value: R): LiveQueryOutcome = LiveQueryOutcome.Ready(value.asJson)
  private val denied = LiveQueryOutcome.Failure(LiveQueryFailure.Denied)
  private val failed = LiveQueryOutcome.Failure(LiveQueryFailure.Failed)

  private final class RecordedRuns:
    private val names = new AtomicReference(Vector.empty[QueryName])
    def of(key: LiveQueryKey): Int = names.get.count(_ == key.name)
    val evaluator: LiveQueryEvaluator = (key, _, db) =>
      val _ = names.updateAndGet(_ :+ key.name)
      key.name.value match
        case "titles" =>
          val titles = db.rawDb
            .getOrElse(note.name, Map.empty)
            .values
            .flatMap(_.get("title"))
            .flatMap(_.asString)
            .toList
          if titles.contains("explode") then Left(LiveQueryFault.HandlerError(explosion))
          else Right(titles.asJson)
        case "managed" =>
          val canManage =
            db.rawDb.get(facts.name).flatMap(_.get(factRef)).flatMap(_.get("canManage"))
          if canManage.contains(Json.True) then Right(Json.True)
          else Left(LiveQueryFault.AccessDenied)
        case "constant" => Right(Json.fromInt(1))
        case "everything" => Right(db.rawDb.keySet.size.asJson)
        case "history" =>
          try Right(db.view(using note).readHistory(RefTo[Json](noteRef.value)).size.asJson)
          catch case error: HistoryReadException => Left(LiveQueryFault.HandlerError(error))
        case _ => Left(LiveQueryFault.UnknownQuery)

  private def watching(
      runs: RecordedRuns,
      keys: LiveQueryKey*
  ): (AuthorizedProjection[Context], AuthorizedBaseline[Context]) =
    val watchful = new AuthorizedProjection(policy, defs, runs.evaluator, MigrationRegistry.empty)
    (watchful, watchful.open(state(1), Some(user.id), watchRequest(keys*)).baseline)

  private def watchRequest(keys: LiveQueryKey*): SyncBootstrapRequest =
    SyncBootstrapRequest(Set.empty, None, keys.toSet)

  // Preserve untouched row-map identity for the read-set staleness checks.
  private def replacing(
      before: PublishedState,
      revision: Int,
      entity: EntityName,
      ref: Ref,
      fields: Map[String, Json]
  ): AuthorizedSessionInput =
    val rows = before.rows(entity)
    val after = PublishedState(
      before.state.copy(
        rows = before.rows.updated(entity, rows.updated(ref, rows(ref) ++ fields)),
        cursor = EventId(s"cursor-$revision")
      ),
      position(revision)
    )
    val event =
      Event.FieldUpdated(envelope(s"event-$revision"), entity, ref, fields, Version(revision))
    AuthorizedSessionInput.Publication(
      PublishedCommit(before.position, after.position, commit(before, after, List(event)))
    )

  private def titled(title: String): Map[String, Json] = Map("title" -> Json.fromString(title))

  private def published(
      watchful: AuthorizedProjection[Context],
      state: AuthorizedBaseline[Context],
      revision: Int,
      entity: EntityName,
      ref: Ref,
      fields: Map[String, Json]
  ): (AuthorizedBaseline[Context], AuthorizedDelta[Context], List[SessionIncident]) =
    val AuthorizedSessionStep(next, frames, incidents) = watchful.sessionStep(
      state,
      Some(user.id),
      replacing(state.published, revision, entity, ref, fields),
      None
    )
    frames match
      case List(SyncServerFrame.Update(delta)) => (next, delta, incidents)
      case other => fail(s"expected one update, got $other")

  test("watching runs every key once and a snapshot carries each outcome"):
    val runs = new RecordedRuns
    val (watchful, watched) = watching(runs, titlesKey, managedKey, unknownKey)
    assertEquals(
      watchful.snapshot(watched).liveResults,
      LiveQueryResults(
        Map(titlesKey -> ready(List("protected")), managedKey -> ready(true), unknownKey -> failed)
      )
    )
    assertEquals(List(titlesKey, managedKey, unknownKey).map(runs.of), List(1, 1, 1))
    val narrowed = watchful.open(state(1), Some(user.id), watchRequest(managedKey))
    assertEquals(narrowed.incidents, Nil)
    assertEquals(
      watchful.snapshot(narrowed.baseline).liveResults,
      LiveQueryResults(Map(managedKey -> ready(true)))
    )
    assertEquals(projection.snapshot(baseline(state(1))).liveResults, LiveQueryResults.empty)
    val unregistered = projection.open(state(1), Some(user.id), watchRequest(titlesKey))
    assertEquals(
      projection.snapshot(unregistered.baseline).liveResults,
      LiveQueryResults(Map(titlesKey -> failed))
    )

  test("a watch answers once at the current position and an unwatch forgets the key"):
    val runs = new RecordedRuns
    val (watchful, opened) = watching(runs)
    val AuthorizedSessionStep(watched, frames, incidents) =
      watchful.sessionStep(opened, Some(user.id), AuthorizedSessionInput.Watch(titlesKey), None)
    assertEquals(
      frames,
      List(
        SyncServerFrame.Update(
          AuthorizedDelta(
            position(1),
            position(1),
            DbPatch.empty(EventId("cursor-1")),
            opened.viewer,
            CoverState.empty,
            LiveQueryResults(Map(titlesKey -> ready(List("protected")))),
            Nil
          )
        )
      )
    )
    assertEquals(incidents, Nil)
    assertEquals(
      watchful.sessionStep(watched, Some(user.id), AuthorizedSessionInput.Watch(titlesKey), None),
      AuthorizedSessionStep(watched, Nil, Nil)
    )
    assertEquals(runs.of(titlesKey), 1)
    assertEquals(
      watchful.sessionStep(watched, Some(user.id), AuthorizedSessionInput.Unwatch(titlesKey), None),
      AuthorizedSessionStep(opened, Nil, Nil)
    )
    val (_, delta, _) = published(watchful, opened, 2, note.name, noteRef, titled("renamed"))
    assertEquals(delta.liveResults, LiveQueryResults.empty)
    assertEquals(runs.of(titlesKey), 1)

  test("a publication re-runs a key whose reads changed and sends only a changed outcome"):
    val runs = new RecordedRuns
    val (watchful, opened) = watching(runs, titlesKey)
    val (unrelated, first, _) =
      published(watchful, opened, 2, activity.name, activityRef, titled("renamed"))
    assertEquals(first.liveResults, LiveQueryResults.empty)
    assertEquals(runs.of(titlesKey), 1)
    val (rewritten, second, _) =
      published(watchful, unrelated, 3, note.name, noteRef, titled("protected"))
    assertEquals(second.liveResults, LiveQueryResults.empty)
    assertEquals(runs.of(titlesKey), 2)
    val (renamed, third, _) =
      published(watchful, rewritten, 4, note.name, noteRef, titled("renamed"))
    assertEquals(third.liveResults, LiveQueryResults(Map(titlesKey -> ready(List("renamed")))))
    assertEquals((third.basePosition, third.position), (position(3), position(4)))
    assertEquals(third.patch.upserts(note.name), renamed.published.rows(note.name))
    assertEquals(runs.of(titlesKey), 3)
    assertEquals(
      watchful.snapshot(renamed).liveResults,
      LiveQueryResults(Map(titlesKey -> ready(List("renamed"))))
    )

  test("an unchanged state re-runs nothing, even a whole-database read, and a change re-runs it"):
    val runs = new RecordedRuns
    val (watchful, opened) = watching(runs, everythingKey, titlesKey)
    assertEquals(opened.liveQueries(everythingKey).reads, ObservedEntities.WholeDb)
    val rejection = Event.CommandRejected(
      envelope("rejected-2"),
      CommandName("change"),
      Map.empty,
      Some(user.id),
      Nil,
      requestId
    )
    val unchanged =
      PublishedState(CommittedState(opened.published.rows, EventId("cursor-2"), None), position(2))
    val AuthorizedSessionStep(afterRejection, frames, _) = watchful.sessionStep(
      opened,
      Some(user.id),
      AuthorizedSessionInput.Publication(
        PublishedCommit(
          opened.published.position,
          unchanged.position,
          commit(opened.published, unchanged, List(rejection))
        )
      ),
      None
    ): @unchecked
    val List(SyncServerFrame.Update(delta)) = frames: @unchecked
    assertEquals(delta.liveResults, LiveQueryResults.empty)
    assertEquals(List(everythingKey, titlesKey).map(runs.of), List(1, 1))
    val (_, changed, _) =
      published(watchful, afterRejection, 3, note.name, noteRef, titled("renamed"))
    assertEquals(changed.liveResults, LiveQueryResults(Map(titlesKey -> ready(List("renamed")))))
    assertEquals(List(everythingKey, titlesKey).map(runs.of), List(2, 2))

  test("a run that read history re-runs on a publication that changes no entity it read"):
    val runs = new RecordedRuns
    val watchful = new AuthorizedProjection(policy, defs, runs.evaluator, MigrationRegistry.empty)
    val emptyLog = new CommittedLog:
      def history[E](entityDef: EntityDef[E], ref: RefTo[E], upTo: EventId)(using
          HasHistory[E]
      ): Either[HistoryReadFailure, List[HistoryEntry[E]]] = Right(Nil)
    val logged = PublishedState(state(1).state.copy(log = Some(emptyLog)), position(1))
    val opened = watchful.open(logged, Some(user.id), watchRequest(historyKey, titlesKey)).baseline
    assertEquals(opened.liveQueries(historyKey).reads, ObservedEntities.WholeDb)
    val (updated, _, incidents) =
      published(watchful, opened, 2, activity.name, activityRef, titled("renamed"))
    assertEquals(updated.liveQueries(historyKey).outcome, ready(0))
    assertEquals(incidents, Nil)
    assertEquals(List(historyKey, titlesKey).map(runs.of), List(2, 1))

  test("a subscription keeps only the entity maps its run read"):
    val (_, opened) = watching(new RecordedRuns, titlesKey, constantKey)
    assertEquals(
      opened.liveQueries(titlesKey).reads,
      ObservedEntities.Entities(Map(note.name -> state(1).rows.get(note.name)))
    )
    assertEquals(opened.liveQueries(constantKey).reads, ObservedEntities.Entities(Map.empty))

  test("advance applies one publication and reports the changed outcomes and handler errors"):
    val (watchful, opened) = watching(new RecordedRuns, titlesKey, constantKey)
    val AuthorizedSessionInput.Publication(publication) =
      replacing(opened.published, 2, note.name, noteRef, titled("explode")): @unchecked
    val advanced = watchful.advance(opened, Some(user.id), publication)
    assertEquals(advanced.delta.liveResults, LiveQueryResults(Map(titlesKey -> failed)))
    assertEquals(advanced.incidents, List(LiveQueryError(QueryName("titles"), explosion)))
    assertEquals(advanced.baseline.published.position, position(2))
    assertEquals(advanced.baseline.liveQueries(titlesKey).outcome, failed)
    assertEquals(advanced.baseline.liveQueries(constantKey), opened.liveQueries(constantKey))

  test("a viewer change re-runs every key and a denied key answers again once access returns"):
    val runs = new RecordedRuns
    val (watchful, opened) = watching(runs, managedKey, constantKey)
    val permission = (canManage: Boolean) => Map("canManage" -> Json.fromBoolean(canManage))
    val (revoked, revocation, _) =
      published(watchful, opened, 2, facts.name, factRef, permission(false))
    assertEquals(revocation.viewer, AuthorizedViewer.Admitted(user, Context(false, "member")))
    assertEquals(revocation.liveResults, LiveQueryResults(Map(managedKey -> denied)))
    assertEquals(List(managedKey, constantKey).map(runs.of), List(2, 2))
    val (unrelated, quiet, _) =
      published(watchful, revoked, 3, activity.name, activityRef, titled("renamed"))
    assertEquals(quiet.liveResults, LiveQueryResults.empty)
    assertEquals(List(managedKey, constantKey).map(runs.of), List(2, 2))
    val (_, restoration, _) =
      published(watchful, unrelated, 4, facts.name, factRef, permission(true))
    assertEquals(restoration.liveResults, LiveQueryResults(Map(managedKey -> ready(true))))
    assertEquals(List(managedKey, constantKey).map(runs.of), List(3, 3))

  test("a run that throws reports a failure with its error and the next good run delivers"):
    val runs = new RecordedRuns
    val (watchful, opened) = watching(runs, titlesKey)
    val erroredOnce = List(LiveQueryError(QueryName("titles"), explosion))
    val (broken, failure, firstErrors) =
      published(watchful, opened, 2, note.name, noteRef, titled("explode"))
    assertEquals(failure.liveResults, LiveQueryResults(Map(titlesKey -> failed)))
    assertEquals(firstErrors, erroredOnce)
    val (stillBroken, repeated, secondErrors) =
      published(watchful, broken, 3, note.name, noteRef, titled("explode"))
    assertEquals(repeated.liveResults, LiveQueryResults.empty)
    assertEquals(secondErrors, erroredOnce)
    assertEquals(
      watchful.open(stillBroken.published, Some(user.id), watchRequest(titlesKey)).incidents,
      erroredOnce
    )
    val AuthorizedSessionStep(_, _, watchErrors) = watchful.sessionStep(
      stillBroken.copy(liveQueries = Map.empty),
      Some(user.id),
      AuthorizedSessionInput.Watch(titlesKey),
      None
    )
    assertEquals(watchErrors, erroredOnce)
    val (_, recovery, thirdErrors) =
      published(watchful, stillBroken, 4, note.name, noteRef, titled("calm"))
    assertEquals(recovery.liveResults, LiveQueryResults(Map(titlesKey -> ready(List("calm")))))
    assertEquals(thirdErrors, Nil)

  test("a session opens, reuses a cache and rebases with the results of its watched keys"):
    val runs = new RecordedRuns
    val watchful = new AuthorizedProjection(policy, defs, runs.evaluator, MigrationRegistry.empty)
    val current = state(1)
    val request = SyncBootstrapRequest(Set.empty, None, Set(titlesKey))
    val results = LiveQueryResults(Map(titlesKey -> ready(List("protected"))))
    val AuthorizedSessionStep(opened, frames, incidents) =
      watchful.openSession(current, Some(user.id), request, None)
    assertEquals(incidents, Nil)
    assertEquals(watchful.snapshot(opened).liveResults, results)
    assertEquals(
      frames,
      List(SyncServerFrame.Bootstrap(SyncBootstrap.FullSnapshot(watchful.snapshot(opened))))
    )
    val offer = CacheOffer(
      current.position,
      SyncIdentity.of(Some(user.id.value)),
      SyncSchema.hash(defs),
      CachedPrincipal.Admitted(user.id),
      CoverState.empty
    )
    assertEquals(
      watchful.openSession(current, Some(user.id), request.copy(cache = Some(offer)), None).frames,
      List(
        SyncServerFrame.Bootstrap(
          SyncBootstrap.ReuseCache(
            current.position,
            current.cursor,
            opened.viewer,
            CoverState.empty,
            Map(live.name -> current.rows(live.name)),
            results,
            Nil
          )
        )
      )
    )
    val AuthorizedSessionStep(rebased, rebase, _) = watchful.sessionStep(
      opened,
      Some(user.id),
      AuthorizedSessionInput.Rebase(4, state(2, canManage = false), Set.empty, Set(managedKey)),
      None
    )
    assertEquals(rebase, List(SyncServerFrame.Rebase(4, watchful.snapshot(rebased))))
    assertEquals(
      watchful.snapshot(rebased).liveResults,
      LiveQueryResults(Map(managedKey -> denied))
    )
