package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.sync.*
import marcel.values.*
import marcel.sync.ClientSync.{Event as Input, Effect as SyncEffect, *}
import munit.FunSuite

class ClientSyncSpec extends FunSuite:
  private val note = EntityName("note")
  private val activity = EntityName("activity")
  private val row = Ref("row")
  private val other = Ref("other")
  private val cover: CoveringKey.Row = CoveringKey.Row(activity, row)
  private val user =
    User(
      RefTo[User]("user"),
      Instant.EPOCH,
      Instant.EPOCH,
      Email.unsafe("ada@example.com"),
      true,
      PermissionScopes.empty
    )
  private val admitted: AuthorizedViewer[Boolean] = AuthorizedViewer.Admitted(user, true)
  private val denied: AuthorizedViewer[Boolean] = AuthorizedViewer.Admitted(user, false)
  private val attempt = SocketAttempt(1)
  private def pos(revision: Int, incarnation: String = "runtime"): PublishedPosition =
    decode[PublishedPosition](
      s"""{"incarnation":"$incarnation","revision":"$revision"}"""
    ).toOption.get
  private def rows(title: String, entity: EntityName = note, ref: Ref = row): RawDb =
    Map(entity -> Map(ref -> Map("title" -> Json.fromString(title))))
  private def snapshot(
      revision: Int,
      db: RawDb = Map.empty,
      viewer: AuthorizedViewer[Boolean] = admitted,
      covers: CoverState = CoverState.empty,
      incarnation: String = "runtime"
  ) =
    AuthorizedSnapshot(
      pos(revision, incarnation),
      EventId("same-cursor"),
      db,
      viewer,
      covers,
      LiveQueryResults.empty,
      Nil
    )
  private def delta(
      base: Int,
      revision: Int,
      db: RawDb = Map.empty,
      viewer: AuthorizedViewer[Boolean] = admitted,
      deletes: Map[EntityName, Set[Ref]] = Map.empty,
      covers: CoverState = CoverState.empty,
      ids: List[ClientReqId] = Nil,
      incarnation: String = "runtime"
  ) =
    AuthorizedDelta(
      pos(base, incarnation),
      pos(revision, incarnation),
      DbPatch(EventId("same-cursor"), EventId("same-cursor"), db, deletes, ids),
      viewer,
      covers,
      LiveQueryResults.empty,
      Nil
    )
  private def step[A](state: State[A], event: Input[A]): Result[A] =
    ClientSync.transition(state, state.session, event)
  private def ready(value: AuthorizedSnapshot[Boolean] = snapshot(10)): State[Boolean] =
    val initial = step(State.empty[Boolean](SyncIdentity("identity")), Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = initial.effects.head: @unchecked
    step(initial.state, Input.Snapshot(RecoverySource.Http(generation), value)).state
  private def connected(value: AuthorizedSnapshot[Boolean] = snapshot(10)): State[Boolean] =
    val opened = step(ready(value), Input.SocketOpened(attempt)).state
    step(opened, Input.Snapshot(RecoverySource.Bootstrap(attempt), value)).state
  private def pending(
      state: State[Boolean],
      id: String = "request",
      ref: Ref = row
  ): State[Boolean] =
    val requestId = ClientReqId(id)
    val event = marcel.core.Event.FieldUpdated(
      EventEnvelope(EventId("local"), Instant.EPOCH, TxnId("local")),
      note,
      ref,
      Map("title" -> Json.fromString("preview")),
      Version(1)
    )
    step(
      state,
      Input.Dispatched(
        Optimistic.Pending(requestId, CommandName("edit"), Json.obj(), List(event)),
        PageEpoch(7)
      )
    ).state
  private def response(
      id: String,
      update: AuthorizedUpdate[Boolean]
  ): SyncCommandResponse[Boolean] =
    SyncCommandResponse(
      update,
      CommandReceipt(ClientReqId(id), TxnId(id), DbPatch.empty(EventId("same-cursor")), Nil)
    )

  test("a slice key decodes a row key and refuses a history key"):
    val history: CoveringKey = CoveringKey.History(activity, row)
    assertEquals(
      decode[CoveringKey.Slice]((cover: CoveringKey).asJson.noSpaces).toOption,
      Some(cover)
    )
    assert(decode[CoveringKey.Slice](history.asJson.noSpaces).isLeft)

  test("session, socket and recovery generations advance independently"):
    assertEquals(SessionGeneration(1).next, SessionGeneration(2))
    assertEquals(attempt.next, SocketAttempt(2))
    assertEquals(Generation(1).next, Generation(2))

  test(
    "same-cursor live updates, duplicates and stale deliveries preserve one viewer and position"
  ):
    val first = step(
      connected(snapshot(10, rows("before"))),
      Input.Delta(attempt, delta(10, 11, rows("after"), denied))
    )
    val duplicate =
      step(first.state, Input.Delta(attempt, delta(10, 11, rows("after"), denied)))
    val stale =
      step(duplicate.state, Input.Delta(attempt, delta(9, 10, rows("stale"))))
    assertEquals(stale.state.confirmed, first.state.confirmed)
    assertEquals(stale.state.confirmed.get.viewer.authContext, false)
    assertEquals(stale.state.confirmed.get.rows, rows("after"))
    assertEquals(stale.state.optimistic.get.confirmed.rawDb, rows("after"))
    assertEquals(stale.effects, Nil)

  test("the optimistic db sits at the cursor of the last snapshot or delta"):
    val snapshotCursor = EventId("cursor-10")
    val deltaCursor = EventId("cursor-11")
    val synced =
      connected(
        AuthorizedSnapshot(
          pos(10),
          snapshotCursor,
          Map.empty,
          admitted,
          CoverState.empty,
          LiveQueryResults.empty,
          Nil
        )
      )
    val patched = step(
      pending(synced),
      Input.Delta(
        attempt,
        AuthorizedDelta(
          pos(10),
          pos(11),
          DbPatch(snapshotCursor, deltaCursor, rows("after"), Map.empty, Nil),
          admitted,
          CoverState.empty,
          LiveQueryResults.empty,
          Nil
        )
      )
    ).state
    assertEquals(synced.optimistic.get.confirmed.basis, DbBasis.At(snapshotCursor))
    assertEquals(patched.optimistic.get.confirmed.basis, DbBasis.At(deltaCursor))
    assertEquals(patched.optimistic.get.displayDb(Map.empty).basis, DbBasis.At(deltaCursor))
    assert(patched.optimistic.get.pending.nonEmpty)

  test("a client exposes an optimistic db only once its first snapshot arrives"):
    val unsynced = step(State.empty[Boolean](SyncIdentity("identity")), Input.Recover).state
    assertEquals(unsynced.confirmed, None)
    assertEquals(unsynced.optimistic, None)
    assertEquals(
      ready(snapshot(10)).optimistic.map(_.confirmed.basis),
      Some(DbBasis.At(EventId("same-cursor")))
    )

  test("hidden facts update the viewer even with an empty visible patch"):
    val next =
      step(connected(), Input.Delta(attempt, delta(10, 11, viewer = denied)))
    assertEquals(next.state.confirmed.get.rows, Map.empty)
    assertEquals(next.state.confirmed.get.viewer.authContext, false)
    assertEquals(next.state.confirmed.get.position, pos(11))

  test("viewer changes suppress all previews without discarding independent request outcomes"):
    val initial = pending(pending(connected(snapshot(10, rows("before"))), "first"), "second")
    assertEquals(initial.optimistic.get.pending.size, 2)
    val changed = step(initial, Input.Delta(attempt, delta(10, 11, viewer = denied)))
    assertEquals(changed.state.optimistic.get.pending, Nil)
    assertEquals(changed.state.requests.size, 2)
    val restored = step(changed.state, Input.Delta(attempt, delta(11, 12)))
    assertEquals(restored.state.optimistic.get.pending, Nil)
    val success = step(
      restored.state,
      Input.Succeeded(response("first", AuthorizedUpdate.Delta(delta(10, 11, viewer = denied))))
    )
    assertEquals(success.effects.collect { case value: SyncEffect.Confirm => value }.size, 1)
    val failed = step(success.state, Input.Failed(ClientReqId("second")))
    assertEquals(failed.state.requests, Map.empty)
    assertEquals(
      step(
        failed.state,
        Input.Succeeded(response("first", AuthorizedUpdate.Delta(delta(10, 11))))
      ).effects,
      Nil
    )
    assertEquals(
      pending(restored.state, "new").optimistic.get.pending.map(_.clientReqId),
      List(ClientReqId("new"))
    )

  test("row removal suppresses overlapping previews and preserves unrelated ones"):
    val db = Map(note -> (rows("before")(note) ++ rows("other", ref = other)(note)))
    val initial = pending(pending(connected(snapshot(10, db)), "overlap"), "unrelated", other)
    val removed = step(
      initial,
      Input.Delta(attempt, delta(10, 11, deletes = Map(note -> Set(row))))
    )
    assertEquals(
      removed.state.optimistic.get.pending.map(_.clientReqId),
      List(ClientReqId("unrelated"))
    )
    assertEquals(removed.state.requests.size, 2)

  test("WS retirement only removes the preview; HTTP receipt confirms exactly once"):
    val initial = pending(connected())
    val ws = step(
      initial,
      Input.Delta(
        attempt,
        delta(10, 11, rows("saved"), ids = List(ClientReqId("request")))
      )
    )
    assertEquals(ws.state.optimistic.get.pending, Nil)
    assertEquals(ws.state.optimistic.get.displayDb(Map.empty).rawDb, rows("saved"))
    assert(ws.state.requests.contains(ClientReqId("request")))
    assertEquals(ws.effects, Nil)
    val http = step(
      ws.state,
      Input.Succeeded(response("request", AuthorizedUpdate.Delta(delta(10, 11, rows("saved")))))
    )
    assertEquals(
      http.effects,
      List(
        SyncEffect.Confirm(
          response("request", AuthorizedUpdate.Delta(delta(10, 11))).receipt,
          CommandName("edit"),
          PageEpoch(7)
        )
      )
    )
    assertEquals(http.state.requests, Map.empty)
    assertEquals(http.state.optimistic.get.displayDb(Map.empty).rawDb, rows("saved"))

  for isWebSocketFirst <- List(false, true) do
    test(
      s"HTTP output Row cover waits for rebase and revocation wins (WS first=$isWebSocketFirst)"
    ):
      val initial = pending(connected())
      val atEleven =
        if isWebSocketFirst then step(initial, Input.Delta(attempt, delta(10, 11))).state
        else initial
      val http = step(
        atEleven,
        Input.Succeeded(
          response(
            "request",
            AuthorizedUpdate.Delta(
              delta(10, 11, rows("created", activity), covers = CoverState(Set(cover)))
            )
          )
        )
      )
      val SyncEffect.Rebase(`attempt`, generation, desired, _) = http.effects.head: @unchecked
      assertEquals(desired, Set[CoveringKey](cover))
      assertEquals(http.state.confirmed.get.rows, Map.empty)
      assert(http.state.requests(ClientReqId("request")).success.isDefined)
      val revoked =
        step(http.state, Input.Delta(attempt, delta(11, 12, viewer = denied)))
      assertEquals(revoked.effects, Nil)
      val rebased = step(
        revoked.state,
        Input.Snapshot(
          RecoverySource.Rebase(attempt, generation),
          snapshot(12, viewer = denied, covers = CoverState(Set(cover)))
        )
      )
      assertEquals(rebased.state.confirmed.get.rows, Map.empty)
      assertEquals(rebased.state.confirmed.get.viewer.authContext, false)
      assertEquals(rebased.effects.collect { case value: SyncEffect.Confirm => value }.size, 1)
      assertEquals(rebased.state.phase, Phase.Ready)
      assertEquals(rebased.state.requests, Map.empty)

  test("stale HTTP row cannot resurrect a revoked row after a newer socket publication"):
    val newer = step(
      pending(connected()),
      Input.Delta(attempt, delta(11, 12, viewer = denied))
    )
    val Phase.Recovering(generation, _, _, _) = newer.state.phase: @unchecked
    val recovered = step(
      newer.state,
      Input.Snapshot(RecoverySource.Rebase(attempt, generation), snapshot(12, viewer = denied))
    ).state
    val http = step(
      recovered,
      Input.Succeeded(
        response(
          "request",
          AuthorizedUpdate.Delta(
            delta(10, 11, rows("stale", activity), covers = CoverState(Set(cover)))
          )
        )
      )
    )
    val SyncEffect.Rebase(_, coverGeneration, _, _) = http.effects.head: @unchecked
    val next = step(
      http.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, coverGeneration),
        snapshot(12, viewer = denied, covers = CoverState(Set(cover)))
      )
    )
    assertEquals(next.state.confirmed.get.rows, Map.empty)
    assertEquals(next.effects.collect { case value: SyncEffect.Confirm => value }.size, 1)

  test(
    "HTTP-only output confirms with coverage and the later socket bootstraps that desired cover"
  ):
    val http = step(
      pending(ready()),
      Input.Succeeded(
        response(
          "request",
          AuthorizedUpdate.Delta(
            delta(10, 11, rows("created", activity), covers = CoverState(Set(cover)))
          )
        )
      )
    )
    assertEquals(http.state.confirmed.get.rows, rows("created", activity))
    assertEquals(http.effects.collect { case value: SyncEffect.Confirm => value }.size, 1)
    val opened = step(http.state, Input.SocketOpened(attempt))
    assertEquals(opened.effects, List(SyncEffect.Bootstrap(attempt, Set(cover), Set.empty)))

  test("gap recovery buffers at most 128 frames, then closes the socket and fetches once"):
    val gap = step(connected(), Input.Delta(attempt, delta(11, 12)))
    assertEquals(gap.effects.size, 1)
    val overflowing = (1 to 129).foldLeft(gap) { (state, index) =>
      step(state.state, Input.Delta(attempt, delta(11 + index, 12 + index)))
    }
    val List(SyncEffect.Close(`attempt`), SyncEffect.Fetch(generation, _, _)) =
      overflowing.effects: @unchecked
    val retired = step(overflowing.state, Input.Delta(attempt, delta(140, 141)))
    assertEquals(retired.state, overflowing.state)
    assertEquals(retired.effects, Nil)
    val recovered =
      step(retired.state, Input.Snapshot(RecoverySource.Http(generation), snapshot(141)))
    assertEquals(recovered.effects, Nil)
    assertEquals(recovered.state.confirmed.get.position, pos(141))

  test(
    "hydration requires its position and generation; stale hydration requests one current rebase"
  ):
    val requested = step(connected(), Input.Demand(Set(cover)))
    val SyncEffect.Subscribe(`attempt`, generation, `cover`) = requested.effects.head: @unchecked
    val wrong = step(
      requested.state,
      Input.Hydration(
        attempt,
        PositionedHydration(
          pos(10),
          generation.value - 1,
          Hydrated.Rows(cover, false, rows("wrong", activity))
        )
      )
    )
    assertEquals(wrong.state.confirmed.get.rows, Map.empty)
    val updated = step(wrong.state, Input.Delta(attempt, delta(10, 11)))
    val stale = step(
      updated.state,
      Input.Hydration(
        attempt,
        PositionedHydration(
          pos(10),
          generation.value,
          Hydrated.Rows(cover, false, rows("stale", activity))
        )
      )
    )
    assertEquals(stale.effects.size, 1)
    assertEquals(stale.state.confirmed.get.rows, Map.empty)
    val SyncEffect.Rebase(_, rebase, _, _) = stale.effects.head: @unchecked
    val next = step(
      stale.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, rebase),
        snapshot(11, rows("current", activity), covers = CoverState(Set(cover)))
      )
    )
    assertEquals(next.state.confirmed.get.rows, rows("current", activity))
    assertEquals(next.effects, Nil)

  for revision <- List(1, 70) do
    test(s"current socket bootstrap accepts restart revision=$revision and retires older attempts"):
      val old = connected(snapshot(50))
      val opened = step(old, Input.SocketOpened(attempt.next))
      assertEquals(
        opened.effects,
        List(SyncEffect.Close(attempt), SyncEffect.Bootstrap(attempt.next, Set.empty, Set.empty))
      )
      val next = step(
        opened.state,
        Input.Snapshot(
          RecoverySource.Bootstrap(attempt.next),
          snapshot(revision, rows("new"), incarnation = "new-runtime")
        )
      )
      assertEquals(next.state.confirmed.get.position, pos(revision, "new-runtime"))
      val retired =
        step(next.state, Input.Delta(attempt, delta(50, 51, rows("retired"))))
      assertEquals(retired.state, next.state)

  for isRetiredIncarnation <- List(false, true) do
    test(
      s"cross-incarnation receipt retains outcome and confirms after a covered current recovery (retired=$isRetiredIncarnation)"
    ):
      val current =
        if isRetiredIncarnation then connected(snapshot(20, incarnation = "new-runtime"))
        else connected()
      val replyIncarnation = if isRetiredIncarnation then "runtime" else "new-runtime"
      val received = step(
        pending(current),
        Input.Succeeded(
          response(
            "request",
            AuthorizedUpdate.Delta(
              delta(
                1,
                2,
                rows("created", activity),
                covers = CoverState(Set(cover)),
                incarnation = replyIncarnation
              )
            )
          )
        )
      )
      assertEquals(received.state.confirmed, current.confirmed)
      assert(received.state.requests(ClientReqId("request")).success.isDefined)
      val List(SyncEffect.Close(`attempt`), SyncEffect.Fetch(generation, _, _)) =
        received.effects: @unchecked
      val recovered = step(
        received.state,
        Input.Snapshot(
          RecoverySource.Http(generation),
          snapshot(
            if isRetiredIncarnation then 21 else 3,
            viewer = denied,
            covers = CoverState(Set(cover)),
            incarnation = "new-runtime"
          )
        )
      )
      assertEquals(recovered.effects.collect { case value: SyncEffect.Confirm => value }.size, 1)
      assertEquals(recovered.state.requests, Map.empty)
      assertEquals(recovered.state.confirmed.get.viewer.authContext, false)

  test(
    "session changes discard rows, previews and late HTTP/WS callbacks at the same durable cursor"
  ):
    val old = pending(connected(snapshot(10, rows("old"))))
    val changed = step(old, Input.SessionChanged(SyncIdentity("next identity")))
    assertEquals(changed.state.confirmed, None)
    assertEquals(changed.state.optimistic, None)
    assertEquals(changed.state.session, old.session.next)
    val late = ClientSync.transition(
      changed.state,
      old.session,
      Input.Delta(attempt, delta(10, 11, rows("late")))
    )
    assertEquals(late.state, changed.state)
    assertEquals(late.effects, Nil)

  test("Unit context does not hide scope-only changes, removal or restoration"):
    val initial = State.empty[Unit](SyncIdentity("identity"))
    assertEquals(initial.identity, SyncIdentity("identity"))
    assertEquals(initial.confirmed, None)
    assertEquals(initial.optimistic, None)
    assertEquals(initial.requests.size, 0)
    val requested = ClientSync.transition(initial, initial.session, Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = requested.effects.head: @unchecked
    val baseline = AuthorizedSnapshot(
      pos(10),
      EventId("same-cursor"),
      Map.empty,
      AuthorizedViewer.Admitted(user, ()),
      CoverState.empty,
      LiveQueryResults.empty,
      Nil
    )
    val confirmed = ClientSync
      .transition(
        requested.state,
        initial.session,
        Input.Snapshot(RecoverySource.Http(generation), baseline)
      )
      .state
    val opening =
      ClientSync.transition(confirmed, initial.session, Input.SocketOpened(attempt)).state
    val connected = ClientSync
      .transition(
        opening,
        initial.session,
        Input.Snapshot(RecoverySource.Bootstrap(attempt), baseline)
      )
      .state
    val scoped = user.copy(scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin)))
    def update(base: Int, revision: Int, viewer: AuthorizedViewer[Unit]) =
      AuthorizedDelta(
        pos(base),
        pos(revision),
        DbPatch.empty(EventId("same-cursor")),
        viewer,
        CoverState.empty,
        LiveQueryResults.empty,
        Nil
      )
    val scopes = ClientSync
      .transition(
        connected,
        initial.session,
        Input.Delta(attempt, update(10, 11, AuthorizedViewer.Admitted(scoped, ())))
      )
      .state
    assertEquals(scopes.confirmed.get.viewer.actor.map(_.scopes), Some(scoped.scopes))
    val removed = ClientSync
      .transition(
        scopes,
        initial.session,
        Input.Delta(attempt, update(11, 12, AuthorizedViewer.Anonymous(())))
      )
      .state
    assertEquals(removed.confirmed.get.viewer.pageViewer, Viewer.Anonymous)
    val restored = ClientSync
      .transition(
        removed,
        initial.session,
        Input.Delta(attempt, update(12, 13, AuthorizedViewer.Admitted(scoped, ())))
      )
      .state
    assertEquals(restored.confirmed.get.viewer.pageViewer, Viewer.LoggedIn(scoped))
    assertEquals(restored.confirmed.get.rows, Map.empty)

  test("browser publication ordering preserves revisions beyond numeric precision"):
    val first = decode[PublishedPosition](
      """{"incarnation":"runtime","revision":"9007199254740993"}"""
    ).toOption.get
    val next = first.copy(revision = first.revision.next)
    val initial = connected(snapshot(10).copy(position = first))
    val advanced = step(
      initial,
      Input.Delta(
        attempt,
        delta(10, 11, rows("precise")).copy(basePosition = first, position = next)
      )
    )
    assertEquals(advanced.state.confirmed.get.rows, rows("precise"))
    assertEquals(
      advanced.state.confirmed.get.position.asJson.hcursor.get[String]("revision"),
      Right("9007199254740994")
    )
    assertEquals(PublishedPosition.compare(advanced.state.confirmed.get.position, first), Some(1))

  test(
    "a stored success survives transport failure while another request can reject independently"
  ):
    val initial = pending(pending(connected(), "first"), "second")
    val received = step(
      initial,
      Input.Succeeded(
        response(
          "first",
          AuthorizedUpdate.Delta(
            delta(10, 11, rows("created", activity), covers = CoverState(Set(cover)))
          )
        )
      )
    )
    val afterFailure = step(received.state, Input.Failed(ClientReqId("first")))
    assert(afterFailure.state.requests(ClientReqId("first")).success.isDefined)
    val rejected = step(afterFailure.state, Input.Failed(ClientReqId("second")))
    assertEquals(rejected.state.requests.keySet, Set(ClientReqId("first")))
    val SyncEffect.Rebase(_, generation, _, _) = received.effects.head: @unchecked
    val covered = step(
      rejected.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(12, viewer = denied, covers = CoverState(Set(cover)))
      )
    )
    assertEquals(
      covered.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("first"))
    )
    assertEquals(covered.state.requests, Map.empty)
    assertEquals(covered.state.confirmed.get.viewer, denied)

  test(
    "a stale ordinary HTTP snapshot confirms its receipt without rolling back current rows or viewer"
  ):
    val initial = pending(connected(snapshot(10, rows("before"))))
    val advanced = step(
      initial,
      Input.Delta(attempt, delta(10, 11, rows("intermediate"), denied))
    )
    val current = step(
      advanced.state,
      Input.Delta(attempt, delta(11, 12, rows("current"), denied))
    ).state
    val target = current.confirmed.get.position
    val received = step(
      current,
      Input.Succeeded(
        response("request", AuthorizedUpdate.Snapshot(snapshot(10, rows("stale")).held))
      )
    )
    assertEquals(received.state.confirmed.get.position, target)
    assertEquals(received.state.confirmed.get.rows, rows("current"))
    assertEquals(received.state.confirmed.get.viewer, denied)
    assertEquals(
      received.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("request"))
    )

  test("matching hydration replaces its row and installs exact cover and exhaustion state"):
    val original = rows("old", activity).updated(note, rows("unrelated")(note))
    val requested = step(connected(snapshot(10, original)), Input.Demand(Set(cover)))
    val SyncEffect.Subscribe(_, generation, _) = requested.effects.head: @unchecked
    val received = step(
      requested.state,
      Input.Hydration(
        attempt,
        PositionedHydration(
          pos(10),
          generation.value,
          Hydrated.Rows(cover, false, rows("fresh", activity))
        )
      )
    )
    assertEquals(received.state.confirmed.get.rows(activity), rows("fresh", activity)(activity))
    assertEquals(received.state.confirmed.get.rows(note), rows("unrelated")(note))
    assert(received.state.confirmed.get.covers.covers(cover))
    val latest: CoveringKey.Latest = CoveringKey.Latest(activity, 5)
    val window = step(received.state, Input.Demand(Set(latest)))
    val SyncEffect.Subscribe(_, nextGeneration, _) = window.effects.head: @unchecked
    val exhausted = step(
      window.state,
      Input.Hydration(
        attempt,
        PositionedHydration(
          pos(10),
          nextGeneration.value,
          Hydrated.Rows(latest, true, rows("fresh", activity))
        )
      )
    )
    assert(exhausted.state.confirmed.get.covers.covers(CoveringKey.Latest(activity, 100)))
    assertEquals(exhausted.effects, Nil)

  test("stale hydration recovers amid live traffic and retired hydration cannot restart recovery"):
    val requested = step(connected(), Input.Demand(Set(cover)))
    val SyncEffect.Subscribe(_, generation, _) = requested.effects.head: @unchecked
    val advanced = step(requested.state, Input.Delta(attempt, delta(10, 11)))
    val stale =
      PositionedHydration(
        pos(10),
        generation.value,
        Hydrated.Rows(cover, false, rows("stale", activity))
      )
    val recovering = step(advanced.state, Input.Hydration(attempt, stale))
    val SyncEffect.Rebase(_, rebase, _, _) = recovering.effects.head: @unchecked
    val buffered = step(
      recovering.state,
      Input.Delta(
        attempt,
        delta(12, 13, viewer = denied, deletes = Map(activity -> Set(row)))
      )
    )
    val current = step(
      buffered.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, rebase),
        snapshot(12, rows("current", activity), covers = CoverState(Set(cover)))
      )
    )
    assertEquals(current.state.confirmed.get.position, pos(13))
    assertEquals(current.state.confirmed.get.rows.getOrElse(activity, Map.empty), Map.empty)
    assertEquals(current.state.confirmed.get.viewer, denied)
    val retired = step(current.state, Input.Hydration(attempt, stale))
    assertEquals(retired.state, current.state)
    assertEquals(retired.effects, Nil)

  test("the browser decodes a non-Unit wire viewer before adopting its positioned rows"):
    val expected: SyncServerFrame[Boolean] =
      SyncServerFrame.Update(delta(10, 11, rows("wire"), denied))
    val decoded = decode[SyncServerFrame[Boolean]](expected.asJson.noSpaces).toOption.get
    val SyncServerFrame.Update(value) = decoded: @unchecked
    val received =
      step(connected(snapshot(10, rows("before"))), Input.Delta(attempt, value))
    assertEquals(received.state.confirmed.get.rows, rows("wire"))
    assertEquals(received.state.confirmed.get.viewer.authContext, false)
    assertEquals(received.state.confirmed.get.position, pos(11))

  test(
    "HTTP-only stale success fetches current output coverage and confirms authoritative absence"
  ):
    val initial = pending(ready(snapshot(12, viewer = denied)))
    val reply = response(
      "request",
      AuthorizedUpdate.Delta(
        delta(10, 11, rows("stale", activity), covers = CoverState(Set(cover)))
      )
    )
    val received = step(initial, Input.Succeeded(reply))
    assertEquals(received.state.confirmed.get.rows, Map.empty)
    val List(SyncEffect.Fetch(generation, desired, _)) = received.effects: @unchecked
    assertEquals(desired, Set[CoveringKey](cover))
    val recovered = step(
      received.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(12, viewer = denied, covers = CoverState(Set(cover)))
      )
    )
    assertEquals(recovered.state.confirmed.get.rows, Map.empty)
    assertEquals(recovered.state.confirmed.get.viewer, denied)
    assertEquals(
      recovered.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("request"))
    )
    assertEquals(step(recovered.state, Input.Succeeded(reply)).effects, Nil)

  test("HTTP success during Fetch retains its position obligation after an older snapshot"):
    val initial = step(pending(ready()), Input.Recover)
    val List(SyncEffect.Fetch(generation, _, _)) = initial.effects: @unchecked
    val received = step(
      initial.state,
      Input.Succeeded(response("request", AuthorizedUpdate.Delta(delta(10, 11, rows("saved")))))
    )
    assertEquals(received.effects, Nil)
    val older = step(received.state, Input.Snapshot(RecoverySource.Http(generation), snapshot(10)))
    val List(SyncEffect.Fetch(nextGeneration, desired, _)) = older.effects: @unchecked
    assertEquals(desired, Set.empty)
    val recovered =
      step(
        older.state,
        Input.Snapshot(RecoverySource.Http(nextGeneration), snapshot(11, rows("saved")))
      )
    assertEquals(recovered.state.confirmed.get.rows, rows("saved"))
    assertEquals(
      recovered.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("request"))
    )
    assertEquals(recovered.state.requests, Map.empty)

  test("HTTP demand added during Fetch obtains a second covered snapshot"):
    val anotherCover: CoveringKey.Row = CoveringKey.Row(activity, other)
    val initial = step(ready(), Input.Demand(Set(cover)))
    val List(SyncEffect.Fetch(generation, _, _)) = initial.effects: @unchecked
    val demanded = step(initial.state, Input.Demand(Set(anotherCover)))
    assertEquals(demanded.effects, Nil)
    val first = step(
      demanded.state,
      Input.Snapshot(RecoverySource.Http(generation), snapshot(10, covers = CoverState(Set(cover))))
    )
    val List(SyncEffect.Fetch(nextGeneration, desired, _)) = first.effects: @unchecked
    assertEquals(desired, Set[CoveringKey](cover, anotherCover))
    val next = step(
      first.state,
      Input.Snapshot(
        RecoverySource.Http(nextGeneration),
        snapshot(10, rows("second", activity, other), covers = CoverState(Set(cover, anotherCover)))
      )
    )
    assertEquals(next.state.confirmed.get.rows, rows("second", activity, other))
    assertEquals(next.state.confirmed.get.covers.keys.toSet[CoveringKey], desired)
    assertEquals(next.effects, Nil)

  test("HTTP snapshot that omits a requested cover ends recovery without re-requesting it"):
    val unsupported: CoveringKey.Latest = CoveringKey.Latest(note, 20)
    val anotherCover: CoveringKey.Row = CoveringKey.Row(activity, other)
    val initial = step(ready(), Input.Demand(Set(unsupported, cover)))
    val List(SyncEffect.Fetch(generation, requested, _)) = initial.effects: @unchecked
    assertEquals(requested, Set[CoveringKey](unsupported, cover))
    val demanded = step(initial.state, Input.Demand(Set(anotherCover)))
    val first = step(
      demanded.state,
      Input.Snapshot(RecoverySource.Http(generation), snapshot(10, covers = CoverState(Set(cover))))
    )
    val List(SyncEffect.Fetch(nextGeneration, nextRequested, _)) = first.effects: @unchecked
    assertEquals(nextRequested, Set[CoveringKey](cover, anotherCover))
    val second = step(
      first.state,
      Input.Snapshot(
        RecoverySource.Http(nextGeneration),
        snapshot(10, covers = CoverState(Set(cover, anotherCover)))
      )
    )
    assertEquals(second.effects, Nil)
    assertEquals(second.state.phase, Phase.Ready)
    assertEquals(
      second.state.confirmed.get.covers.keys,
      Set[CoveringKey.Slice](cover, anotherCover)
    )
    assertEquals(second.state.confirmed.get.covers.covers(unsupported), false)
    val stale = step(
      second.state,
      Input.Snapshot(RecoverySource.Http(generation), snapshot(11, covers = CoverState(Set(cover))))
    )
    assertEquals(stale, Result(second.state, Nil))
    assertEquals(step(second.state, Input.RecoveryFailed(generation)), Result(second.state, Nil))
    assertEquals(step(second.state, Input.Demand(Set(unsupported))), Result(second.state, Nil))
    val renewed = second.state.copy(session = second.state.session.next)
    val retired = ClientSync.transition(
      renewed,
      second.state.session,
      Input.Demand(Set(CoveringKey.Row(activity, Ref("late"))))
    )
    assertEquals(retired, Result(renewed, Nil))

  test("socket bootstrap and rebase that omit a requested cover end recovery"):
    val unsupported: CoveringKey.Latest = CoveringKey.Latest(note, 20)
    val fetching = step(ready(), Input.Demand(Set(unsupported)))
    val List(SyncEffect.Fetch(httpGeneration, _, _)) = fetching.effects: @unchecked
    val opened = step(fetching.state, Input.SocketOpened(attempt))
    assertEquals(opened.effects, List(SyncEffect.Bootstrap(attempt, Set(unsupported), Set.empty)))
    val bootstrapped =
      step(opened.state, Input.Snapshot(RecoverySource.Bootstrap(attempt), snapshot(10)))
    assertEquals(bootstrapped.effects, Nil)
    assertEquals(bootstrapped.state.phase, Phase.Ready)
    val lateHttp =
      step(bootstrapped.state, Input.Snapshot(RecoverySource.Http(httpGeneration), snapshot(12)))
    assertEquals(lateHttp, Result(bootstrapped.state, Nil))
    assertEquals(step(bootstrapped.state, Input.Demand(Set(unsupported))).effects, Nil)

    val subscribed = step(connected(), Input.Demand(Set(unsupported)))
    val List(SyncEffect.Subscribe(_, _, `unsupported`)) = subscribed.effects: @unchecked
    val gap = step(subscribed.state, Input.Delta(attempt, delta(11, 12)))
    val List(SyncEffect.Rebase(`attempt`, generation, requested, _)) = gap.effects: @unchecked
    assertEquals(requested, Set[CoveringKey](unsupported))
    val rebased = step(
      gap.state,
      Input.Snapshot(RecoverySource.Rebase(attempt, generation), snapshot(12, rows("rebased")))
    )
    assertEquals(rebased.effects, Nil)
    assertEquals(rebased.state.confirmed.get.rows, rows("rebased"))
    assertEquals(step(rebased.state, Input.Demand(Set(unsupported))).effects, Nil)

  for needsCover <- List(false, true) do
    test(s"stored same-runtime receipt confirms after restart recovery (output cover=$needsCover)"):
      val required = if needsCover then CoverState(Set(cover)) else CoverState.empty
      val reply = response(
        "request",
        AuthorizedUpdate.Delta(delta(11, 12, rows("old", activity), covers = required))
      )
      val received = step(pending(connected()), Input.Succeeded(reply))
      assertEquals(received.effects.collect { case _: SyncEffect.Confirm => "confirmed" }, Nil)
      val closed = step(received.state, Input.SocketClosed(attempt))
      val List(SyncEffect.Fetch(generation, desired, _)) = closed.effects: @unchecked
      assertEquals(desired, required.keys.toSet[CoveringKey])
      val recovered = step(
        closed.state,
        Input.Snapshot(
          RecoverySource.Http(generation),
          snapshot(0, viewer = denied, covers = required, incarnation = "new-runtime")
        )
      )
      assertEquals(recovered.state.confirmed.get.position, pos(0, "new-runtime"))
      assertEquals(recovered.state.confirmed.get.rows, Map.empty)
      assertEquals(
        recovered.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
        List(ClientReqId("request"))
      )
      assertEquals(recovered.state.requests, Map.empty)
      assertEquals(step(recovered.state, Input.Succeeded(reply)).effects, Nil)

  private val unsupported: CoveringKey.Latest = CoveringKey.Latest(note, 20)
  private val newRuntimeSnapshot = snapshot(0, incarnation = "new-runtime")
  private def oldRuntimeReply: SyncCommandResponse[Boolean] = response(
    "request",
    AuthorizedUpdate.Delta(delta(11, 12, covers = CoverState(Set(unsupported))))
  )
  private def storedReceipt(state: State[Boolean]): Option[SuccessfulReceipt] =
    state.requests.get(ClientReqId("request")).flatMap(_.success)
  private def restartOmittingCover(state: State[Boolean], isSocket: Boolean): Result[Boolean] =
    if isSocket then
      val reopened = step(state, Input.SocketOpened(attempt.next))
      assert(
        reopened.effects.contains(SyncEffect.Bootstrap(attempt.next, Set(unsupported), Set.empty))
      )
      step(
        reopened.state,
        Input.Snapshot(RecoverySource.Bootstrap(attempt.next), newRuntimeSnapshot)
      )
    else
      val closed = step(state, Input.SocketClosed(attempt))
      val List(SyncEffect.Fetch(generation, requested, _)) = closed.effects: @unchecked
      assertEquals(requested, Set[CoveringKey](unsupported))
      step(closed.state, Input.Snapshot(RecoverySource.Http(generation), newRuntimeSnapshot))

  for isSocket <- List(false, true) do
    test(
      s"stored receipt needing a cover the new runtime omits stays unconfirmed (socket=$isSocket)"
    ):
      val received = step(pending(connected()), Input.Succeeded(oldRuntimeReply))
      assertEquals(received.effects.collect { case _: SyncEffect.Confirm => "confirmed" }, Nil)
      val omitted = restartOmittingCover(received.state, isSocket)
      assertEquals(omitted.effects, Nil)
      assertEquals(omitted.state.phase, Phase.Ready)
      assertEquals(omitted.state.confirmed.get.position, pos(0, "new-runtime"))
      assertEquals(
        storedReceipt(omitted.state),
        Some(SuccessfulReceipt(oldRuntimeReply.receipt, pos(12), Set(unsupported)))
      )
      assertEquals(step(omitted.state, Input.Demand(Set(unsupported))).effects, Nil)
      val other = ClientReqId("other")
      val completed = step(
        pending(omitted.state, "other", Ref("other")),
        Input.Succeeded(
          response(
            "other",
            AuthorizedUpdate.Delta(delta(0, 1, ids = List(other), incarnation = "new-runtime"))
          )
        )
      )
      assertEquals(
        completed.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
        List(other)
      )
      assertEquals(completed.effects.size, 1)
      val generation = completed.state.generation.next
      val demanded = step(completed.state, Input.Demand(Set(cover)))
      assertEquals(
        demanded.effects,
        List(
          if isSocket then SyncEffect.Subscribe(attempt.next, generation, cover)
          else SyncEffect.Fetch(generation, Set(cover), Set.empty)
        )
      )

    test(
      s"old-runtime receipt arriving after its cover was omitted stays unconfirmed (socket=$isSocket)"
    ):
      val subscribed = step(pending(connected()), Input.Demand(Set(unsupported)))
      val List(SyncEffect.Subscribe(`attempt`, _, `unsupported`)) = subscribed.effects: @unchecked
      val omitted = restartOmittingCover(subscribed.state, isSocket)
      assertEquals(omitted.effects, Nil)
      assertEquals(storedReceipt(omitted.state), None)
      val late = step(omitted.state, Input.Succeeded(oldRuntimeReply))
      assertEquals(late.effects, Nil)
      assertEquals(late.state.phase, Phase.Ready)
      assertEquals(late.state.desired.contains(unsupported), false)
      assertEquals(
        storedReceipt(late.state),
        Some(SuccessfulReceipt(oldRuntimeReply.receipt, pos(12), Set(unsupported)))
      )
      assertEquals(step(late.state, Input.Succeeded(oldRuntimeReply)), Result(late.state, Nil))
      val renewed = omitted.state.copy(session = omitted.state.session.next)
      assertEquals(
        ClientSync.transition(renewed, omitted.state.session, Input.Succeeded(oldRuntimeReply)),
        Result(renewed, Nil)
      )

  test("a replacement socket retires the old rebase before its late reply"):
    val recovering = step(connected(), Input.Recover)
    val List(SyncEffect.Rebase(_, generation, _, _)) = recovering.effects: @unchecked
    val opened = step(recovering.state, Input.SocketOpened(attempt.next))
    val stale = step(
      opened.state,
      Input.Snapshot(RecoverySource.Rebase(attempt, generation), snapshot(11, rows("retired")))
    )
    assertEquals(stale.state, opened.state)
    assertEquals(stale.effects, Nil)
    val current = step(
      stale.state,
      Input.Snapshot(
        RecoverySource.Bootstrap(attempt.next),
        snapshot(0, rows("new"), incarnation = "new-runtime")
      )
    )
    assertEquals(current.state.confirmed.get.rows, rows("new"))
    assertEquals(current.state.confirmed.get.position, pos(0, "new-runtime"))
    assertEquals(current.state.socket.map(_.attempt), Some(attempt.next))
    assertEquals(current.state.phase, Phase.Ready)

  test("multiple old-runtime receipts share recovery and reconcile added coverage afterwards"):
    val anotherCover: CoveringKey.Row = CoveringKey.Row(activity, other)
    val initial =
      pending(pending(ready(snapshot(10, incarnation = "new-runtime")), "first"), "second")
    val first = step(
      initial,
      Input.Succeeded(
        response("first", AuthorizedUpdate.Delta(delta(10, 11, covers = CoverState(Set(cover)))))
      )
    )
    val List(SyncEffect.Fetch(generation, desired, _)) = first.effects: @unchecked
    assertEquals(desired, Set[CoveringKey](cover))
    val second = step(
      first.state,
      Input.Succeeded(
        response(
          "second",
          AuthorizedUpdate.Delta(delta(11, 12, covers = CoverState(Set(anotherCover))))
        )
      )
    )
    assertEquals(second.effects, Nil)
    val covered = step(
      second.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(11, viewer = denied, covers = CoverState(Set(cover)), incarnation = "new-runtime")
      )
    )
    assertEquals(
      covered.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("first"))
    )
    val List(SyncEffect.Fetch(nextGeneration, covers, _)) = covered.effects.collect {
      case effect: SyncEffect.Fetch => effect
    }: @unchecked
    assertEquals(covers, Set[CoveringKey](cover, anotherCover))
    val completed = step(
      covered.state,
      Input.Snapshot(
        RecoverySource.Http(nextGeneration),
        snapshot(
          11,
          viewer = denied,
          covers = CoverState(Set(cover, anotherCover)),
          incarnation = "new-runtime"
        )
      )
    )
    assertEquals(
      completed.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("second"))
    )
    assertEquals(completed.state.requests, Map.empty)
    assertEquals(completed.state.confirmed.get.rows, Map.empty)

  test("old-runtime receipts arriving during one Fetch both confirm from its covered response"):
    val initial =
      pending(pending(ready(snapshot(10, incarnation = "new-runtime")), "first"), "second")
    val first = step(
      initial,
      Input.Succeeded(
        response("first", AuthorizedUpdate.Delta(delta(10, 11, covers = CoverState(Set(cover)))))
      )
    )
    val List(SyncEffect.Fetch(generation, _, _)) = first.effects: @unchecked
    val second = step(
      first.state,
      Input.Succeeded(
        response("second", AuthorizedUpdate.Delta(delta(11, 12, covers = CoverState(Set(cover)))))
      )
    )
    assertEquals(second.effects, Nil)
    val completed = step(
      second.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(11, viewer = denied, covers = CoverState(Set(cover)), incarnation = "new-runtime")
      )
    )
    assertEquals(
      completed.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("first"), ClientReqId("second"))
    )
    assertEquals(completed.effects.collect { case effect: SyncEffect.Fetch => effect }, Nil)
    assertEquals(completed.state.requests, Map.empty)
    assertEquals(completed.state.confirmed.get.rows, Map.empty)

  test("failed recovery emits no immediate retry and permits a later explicit request"):
    val requested = step(ready(), Input.Demand(Set(cover)))
    val List(SyncEffect.Fetch(generation, _, _)) = requested.effects: @unchecked
    val failed = step(requested.state, Input.RecoveryFailed(generation))
    assertEquals(failed.effects, Nil)
    assertEquals(failed.state.phase, Phase.Ready)
    val retried = step(failed.state, Input.Recover)
    assertEquals(retried.effects, List(SyncEffect.Fetch(generation.next, Set(cover), Set.empty)))

  test("request lifecycle derives preview visibility and the stored success independently"):
    val initial = pending(connected())
    val dispatched = initial.requests(ClientReqId("request"))
    assertEquals(dispatched.isPreviewVisible, true)
    assertEquals(dispatched.success, None)
    val hidden = step(initial, Input.Delta(attempt, delta(10, 11, viewer = denied)))
    val suppressed = hidden.state.requests(ClientReqId("request"))
    assertEquals(suppressed.isPreviewVisible, false)
    assertEquals(suppressed.success, None)
    val reply = response("request", AuthorizedUpdate.Delta(delta(12, 13)))
    val received = step(hidden.state, Input.Succeeded(reply))
    val successful = received.state.requests(ClientReqId("request"))
    assertEquals(successful.isPreviewVisible, false)
    assertEquals(successful.success.map(_.receipt), Some(reply.receipt))
    assertEquals(successful.pageEpoch, PageEpoch(7))

  for hasConfirmed <- List(false, true) do
    test(
      s"HTTP adoption never installs a bootstrap from another runtime (confirmed=$hasConfirmed)"
    ):
      val initial =
        if hasConfirmed then
          ready(snapshot(0, rows("current"), denied, incarnation = "new-runtime"))
        else State.empty[Boolean](SyncIdentity("identity"))
      val recovering = step(initial, Input.Recover)
      val List(SyncEffect.Fetch(generation, _, _)) = recovering.effects: @unchecked
      val opened = step(recovering.state, Input.SocketOpened(attempt))
      val adopted = step(
        opened.state,
        Input.Snapshot(
          RecoverySource.Http(generation),
          snapshot(0, rows("current"), denied, incarnation = "new-runtime")
        )
      )
      val obsoleteViewer = AuthorizedViewer.Admitted(
        user.copy(scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))),
        true
      )
      val late = step(
        adopted.state,
        Input.Snapshot(
          RecoverySource.Bootstrap(attempt),
          snapshot(50, rows("obsolete"), obsoleteViewer)
        )
      )
      assertEquals(late.state.confirmed.get.viewer, denied)
      assertEquals(late.state.confirmed.get.position, pos(0, "new-runtime"))
      assertEquals(late.state.confirmed.get.rows, rows("current"))
      assertEquals(adopted.effects, Nil)
      val List(SyncEffect.Close(`attempt`), SyncEffect.Fetch(_, _, _)) = late.effects: @unchecked
      assertEquals(late.state.socket, None)

  test("late HTTP recovery leaves a bootstrapped same-runtime socket usable"):
    val recovering = step(ready(snapshot(10, rows("before"))), Input.Recover)
    val List(SyncEffect.Fetch(generation, _, _)) = recovering.effects: @unchecked
    val opened = step(recovering.state, Input.SocketOpened(attempt))
    val connected = step(
      opened.state,
      Input.Snapshot(RecoverySource.Bootstrap(attempt), snapshot(10, rows("before")))
    )
    val adopted = step(
      connected.state,
      Input.Snapshot(RecoverySource.Http(generation), snapshot(11, rows("current"), denied))
    )
    assertEquals(
      adopted.state.socket,
      Some(ActiveSocket.Connected(attempt, CoverState.empty, Set.empty, Set.empty))
    )
    assertEquals(adopted.effects, Nil)
    assertEquals(adopted.state.confirmed.get.position, pos(10))
    val advanced = step(
      adopted.state,
      Input.Delta(attempt, delta(10, 11, rows("newer"), denied))
    )
    assertEquals(advanced.state.confirmed.get.rows, rows("newer"))
    assertEquals(advanced.state.confirmed.get.position, pos(11))

  test("publication inputs admit only recovery snapshots and socket deltas"):
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.sync.{AuthorizedSnapshot, AuthorizedDelta, ClientSync}
      import marcel.sync.ClientSync.{RecoverySource, Generation, SocketAttempt}
      def publication(value: AuthorizedSnapshot[Unit]) =
        ClientSync.Event.Snapshot(RecoverySource.Http(Generation(1)), value)
    """))
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.sync.{AuthorizedSnapshot, AuthorizedDelta, ClientSync}
      import marcel.sync.ClientSync.{RecoverySource, Generation, SocketAttempt}
      def publication(value: AuthorizedDelta[Unit]) =
        ClientSync.Event.Delta(SocketAttempt(1), value)
    """))
    assert(!scala.compiletime.testing.typeChecks("""
      import marcel.sync.{AuthorizedSnapshot, AuthorizedDelta, ClientSync}
      import marcel.sync.ClientSync.{RecoverySource, Generation, SocketAttempt}
      def publication(value: AuthorizedDelta[Unit]) =
        ClientSync.Event.Delta(RecoverySource.Http(Generation(1)), value)
    """))
    assert(!scala.compiletime.testing.typeChecks("""
      import marcel.sync.{AuthorizedSnapshot, AuthorizedDelta, ClientSync}
      import marcel.sync.ClientSync.{RecoverySource, Generation, SocketAttempt}
      def publication(value: AuthorizedSnapshot[Unit]) =
        ClientSync.Event.Snapshot(SocketAttempt(1), value)
    """))
    assert(!scala.compiletime.testing.typeChecks("""
      import marcel.sync.{AuthorizedSnapshot, AuthorizedDelta, ClientSync}
      import marcel.sync.ClientSync.{RecoverySource, Generation, SocketAttempt}
      def publication(value: AuthorizedSnapshot[Unit]) =
        ClientSync.Event.Snapshot(ClientSync.Source.Command, value)
    """))

  for isConnected <- List(false, true) do
    test(s"duplicate socket-open callbacks are idempotent (connected=$isConnected)"):
      val opened = step(ready(), Input.SocketOpened(attempt))
      val current =
        if isConnected then
          step(opened.state, Input.Snapshot(RecoverySource.Bootstrap(attempt), snapshot(10)))
        else opened
      val duplicate = step(current.state, Input.SocketOpened(attempt))
      assertEquals(duplicate.effects, Nil)
      assertEquals(duplicate.state, current.state)

  test("HTTP incarnation adoption retires a socket whose bootstrap comes from the old runtime"):
    val recovering = step(pending(ready(snapshot(10, rows("old")))), Input.Recover)
    val List(SyncEffect.Fetch(generation, _, _)) = recovering.effects: @unchecked
    val opened = step(recovering.state, Input.SocketOpened(attempt))
    val adopted = step(
      opened.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(0, rows("current"), denied, incarnation = "new-runtime")
      )
    )
    val late =
      step(
        adopted.state,
        Input.Snapshot(RecoverySource.Bootstrap(attempt), snapshot(50, rows("retired")))
      )
    assertEquals(late.state.confirmed, adopted.state.confirmed)
    assertEquals(late.state.confirmed.get.position, pos(0, "new-runtime"))
    assertEquals(late.state.confirmed.get.rows, rows("current"))
    assertEquals(late.state.confirmed.get.viewer, denied)
    assertEquals(adopted.effects, Nil)
    val List(SyncEffect.Close(`attempt`), SyncEffect.Fetch(_, _, _)) = late.effects: @unchecked
    assertEquals(late.state.requests.keySet, Set(ClientReqId("request")))
    val lateDelta = step(late.state, Input.Delta(attempt, delta(50, 51)))
    assertEquals(lateDelta.state, late.state)
    assertEquals(step(lateDelta.state, Input.SocketClosed(attempt)).state, lateDelta.state)

  test("an HTTP snapshot of the same runtime keeps the next socket awaiting its bootstrap"):
    val closed = step(connected(snapshot(10, rows("before"))), Input.SocketClosed(attempt))
    val recovering = step(closed.state, Input.Recover)
    val List(SyncEffect.Fetch(generation, _, _)) = recovering.effects: @unchecked
    val next = attempt.next
    val opened = step(recovering.state, Input.SocketOpened(next))
    val List(SyncEffect.Bootstrap(`next`, _, _)) = opened.effects: @unchecked
    val adopted = step(
      opened.state,
      Input.Snapshot(RecoverySource.Http(generation), snapshot(11, rows("fetched")))
    )
    assertEquals(adopted.effects, Nil)
    assertEquals(adopted.state.confirmed.get.rows, rows("fetched"))
    assertEquals(adopted.state.socket.map(_.attempt), Some(next))
    val bootstrapped = step(
      adopted.state,
      Input.Snapshot(RecoverySource.Bootstrap(next), snapshot(12, rows("streamed")))
    )
    assertEquals(bootstrapped.effects, Nil)
    assertEquals(bootstrapped.state.confirmed.get.rows, rows("streamed"))
    assertEquals(
      bootstrapped.state.socket,
      Some(ActiveSocket.Connected(next, CoverState.empty, Set.empty, Set.empty))
    )

  test("equal-position whole recovery replaces Latest rows and exhaustion"):
    val latest: CoveringKey.Latest = CoveringKey.Latest(activity, 5)
    def entries(indices: Range): RawDb =
      Map(
        activity -> indices
          .map(index => Ref(s"row-$index") -> Map("title" -> Json.fromInt(index)))
          .toMap
      )
    val requested = step(connected(), Input.Demand(Set(latest)))
    val List(SyncEffect.Subscribe(_, hydrationGeneration, _)) = requested.effects: @unchecked
    val hydrated = step(
      requested.state,
      Input.Hydration(
        attempt,
        PositionedHydration(
          pos(10),
          hydrationGeneration.value,
          Hydrated.Rows(latest, true, entries(1 to 3))
        )
      )
    )
    assertEquals(
      hydrated.state.confirmed.get.covers.covers(CoveringKey.Latest(activity, 100)),
      true
    )
    val grown =
      step(hydrated.state, Input.Delta(attempt, delta(10, 11, entries(4 to 7))))
    assertEquals(
      grown.state.confirmed.get.rows(activity).keySet,
      (1 to 7).map(index => Ref(s"row-$index")).toSet
    )
    val recovering = step(grown.state, Input.Recover)
    val List(SyncEffect.Rebase(_, generation, _, _)) = recovering.effects: @unchecked
    val replaced = step(
      recovering.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(11, entries(3 to 7), denied, CoverState(Set(latest)))
      )
    )
    assertEquals(replaced.state.confirmed.get.rows, entries(3 to 7))
    assertEquals(replaced.state.confirmed.get.covers, CoverState(Set(latest)))
    assertEquals(
      replaced.state.confirmed.get.covers.covers(CoveringKey.Latest(activity, 100)),
      false
    )
    assertEquals(replaced.state.confirmed.get.viewer, denied)
    val maintained =
      step(replaced.state, Input.Delta(attempt, delta(11, 12, viewer = denied)))
    assertEquals(maintained.state.confirmed.get.rows, entries(3 to 7))
    assertEquals(maintained.effects, Nil)

  test("a response sampled before a new-runtime receipt cannot confirm that receipt"):
    val initial = step(pending(ready(snapshot(10, rows("before")))), Input.Recover)
    val List(SyncEffect.Fetch(generation, _, _)) = initial.effects: @unchecked
    val reply =
      response("request", AuthorizedUpdate.Delta(delta(0, 1, incarnation = "new-runtime")))
    val received = step(initial.state, Input.Succeeded(reply))
    assertEquals(received.effects, Nil)
    val old =
      step(
        received.state,
        Input.Snapshot(RecoverySource.Http(generation), snapshot(10, rows("before")))
      )
    assertEquals(old.state.requests.keySet, Set(ClientReqId("request")))
    assertEquals(old.effects.collect { case effect: SyncEffect.Confirm => effect }, Nil)
    val List(SyncEffect.Fetch(nextGeneration, _, _)) = old.effects: @unchecked
    val current = step(
      old.state,
      Input.Snapshot(
        RecoverySource.Http(nextGeneration),
        snapshot(1, viewer = denied, incarnation = "new-runtime")
      )
    )
    assertEquals(current.state.confirmed.get.rows, Map.empty)
    assertEquals(current.state.confirmed.get.viewer, denied)
    assertEquals(
      current.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("request"))
    )
    assertEquals(current.state.requests, Map.empty)
    assertEquals(step(current.state, Input.Succeeded(reply)).effects, Nil)
    val retired =
      step(
        current.state,
        Input.Snapshot(RecoverySource.Http(generation), snapshot(10, rows("retired")))
      )
    assertEquals(retired.state, current.state)
    assertEquals(retired.effects, Nil)

  test("a receipt from a socket closed during HTTP recovery confirms after adoption"):
    val initial = step(pending(ready()), Input.Recover)
    val List(SyncEffect.Fetch(generation, _, _)) = initial.effects: @unchecked
    val opened = step(initial.state, Input.SocketOpened(attempt))
    val received = step(
      opened.state,
      Input.Succeeded(
        response("request", AuthorizedUpdate.Delta(delta(0, 1, incarnation = "new-runtime")))
      )
    )
    assertEquals(received.effects, List(SyncEffect.Close(attempt)))
    val closed = step(received.state, Input.SocketClosed(attempt))
    assertEquals(closed.effects, Nil)
    val adopted =
      step(
        closed.state,
        Input.Snapshot(RecoverySource.Http(generation), snapshot(10, viewer = denied))
      )
    assertEquals(adopted.state.confirmed.get.viewer, denied)
    assertEquals(adopted.state.requests.keySet, Set(ClientReqId("request")))
    val List(SyncEffect.Fetch(nextGeneration, _, _)) = adopted.effects.collect {
      case effect: SyncEffect.Fetch => effect
    }: @unchecked
    val completed = step(
      adopted.state,
      Input.Snapshot(
        RecoverySource.Http(nextGeneration),
        snapshot(1, viewer = denied, incarnation = "new-runtime")
      )
    )
    assertEquals(
      completed.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("request"))
    )

  test("an HTTP recovery that fails after retiring its socket runs again when the next one opens"):
    val initial = step(
      pending(connected()),
      Input.Succeeded(
        response("request", AuthorizedUpdate.Delta(delta(0, 1, incarnation = "new-runtime")))
      )
    )
    val List(SyncEffect.Close(`attempt`), SyncEffect.Fetch(generation, _, _)) =
      initial.effects: @unchecked
    val failed = step(initial.state, Input.RecoveryFailed(generation))
    assertEquals(failed.effects, Nil)
    assertEquals(failed.state.socket, None)
    val reopened = step(failed.state, Input.SocketOpened(attempt.next))
    val List(
      SyncEffect.Bootstrap(_, _, _),
      SyncEffect.Close(_),
      SyncEffect.Fetch(retry, _, _)
    ) = reopened.effects: @unchecked
    val adopted = step(
      reopened.state,
      Input.Snapshot(
        RecoverySource.Http(retry),
        snapshot(1, viewer = denied, incarnation = "new-runtime")
      )
    )
    assertEquals(
      adopted.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("request"))
    )

  test("a receipt survives failed HTTP recovery and confirms after a retry"):
    val initial = step(
      pending(connected()),
      Input.Succeeded(
        response("request", AuthorizedUpdate.Delta(delta(0, 1, incarnation = "new-runtime")))
      )
    )
    val List(SyncEffect.Close(`attempt`), SyncEffect.Fetch(generation, _, _)) =
      initial.effects: @unchecked
    val failed = step(initial.state, Input.RecoveryFailed(generation))
    assertEquals(failed.effects, Nil)
    assertEquals(failed.state.phase, Phase.Ready)
    val retry = step(failed.state, Input.Recover)
    val List(SyncEffect.Fetch(nextGeneration, _, _)) = retry.effects: @unchecked
    val adopted = step(
      retry.state,
      Input.Snapshot(
        RecoverySource.Http(nextGeneration),
        snapshot(1, viewer = denied, incarnation = "new-runtime")
      )
    )
    assertEquals(adopted.state.confirmed.get.viewer, denied)
    assertEquals(
      adopted.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("request"))
    )
    assertEquals(
      step(adopted.state, Input.Snapshot(RecoverySource.Http(nextGeneration), snapshot(1))).effects,
      Nil
    )

  private def creating(state: State[Boolean]): State[Boolean] =
    val creation = Optimistic.Pending(
      ClientReqId("create"),
      CommandName("create"),
      Json.obj(),
      List(
        marcel.core.Event.EntityCreated(
          EventEnvelope(EventId("local:create:0"), Instant.EPOCH, TxnId("local:create")),
          activity,
          Ref("local:create:0"),
          Map("title" -> Json.fromString("preview")),
          Version(1)
        )
      )
    )
    step(state, Input.Dispatched(creation, PageEpoch(7))).state

  for isSnapshotResponse <- List(false, true) do
    test(
      s"success preserves optimistic rows until active HTTP recovery adopts them (snapshot=$isSnapshotResponse)"
    ):
      val initial = step(pending(ready(snapshot(10, rows("before")))), Input.Recover)
      val List(SyncEffect.Fetch(generation, _, _)) = initial.effects: @unchecked
      val update =
        if isSnapshotResponse then AuthorizedUpdate.Snapshot(snapshot(11, rows("saved")).held)
        else AuthorizedUpdate.Delta(delta(10, 11, rows("saved")))
      val received = step(initial.state, Input.Succeeded(response("request", update)))
      val expectedPreview: RawDb = Map(
        note -> Map(
          row -> Map(
            "title" -> Json.fromString("preview"),
            "_createdAt" -> Json.fromLong(0),
            "_updatedAt" -> Json.fromLong(0)
          )
        )
      )
      assertEquals(received.state.optimistic.get.displayDb(Map.empty).rawDb, expectedPreview)
      assertEquals(received.state.confirmed.get.rows, rows("before"))
      assertEquals(received.state.requests(ClientReqId("request")).isPreviewVisible, true)
      assertEquals(received.effects, Nil)
      val older = step(
        received.state,
        Input.Snapshot(RecoverySource.Http(generation), snapshot(10, rows("before")))
      )
      val List(SyncEffect.Fetch(nextGeneration, _, _)) = older.effects: @unchecked
      assertEquals(older.state.optimistic.get.displayDb(Map.empty).rawDb, expectedPreview)
      val adopted = step(
        older.state,
        Input.Snapshot(RecoverySource.Http(nextGeneration), snapshot(11, rows("saved")))
      )
      assertEquals(adopted.state.optimistic.get.displayDb(Map.empty).rawDb, rows("saved"))
      assertEquals(
        adopted.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
        List(ClientReqId("request"))
      )
      assertEquals(adopted.state.requests, Map.empty)

  test("created preview remains until output rows are adopted and then removes the temporary ref"):
    val temporaryRef = Ref("local:create:0")
    val initial = creating(connected())
    val received = step(
      initial,
      Input.Succeeded(
        response(
          "create",
          AuthorizedUpdate.Delta(
            delta(10, 11, rows("saved", activity), covers = CoverState(Set(cover)))
          )
        )
      )
    )
    val expectedPreview: RawDb = Map(
      activity -> Map(
        temporaryRef -> Map(
          "title" -> Json.fromString("preview"),
          "_createdAt" -> Json.fromLong(0),
          "_updatedAt" -> Json.fromLong(0)
        )
      )
    )
    assertEquals(received.state.optimistic.get.displayDb(Map.empty).rawDb, expectedPreview)
    assertEquals(received.state.confirmed.get.rows, Map.empty)
    val List(SyncEffect.Rebase(`attempt`, generation, _, _)) = received.effects: @unchecked
    val adopted = step(
      received.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(11, rows("saved", activity), covers = CoverState(Set(cover)))
      )
    )
    assertEquals(adopted.state.optimistic.get.displayDb(Map.empty).rawDb, rows("saved", activity))
    assertEquals(
      adopted.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
      List(ClientReqId("create"))
    )

  test(
    "adopted output rows hide the temporary ref while the callback still waits for socket coverage"
  ):
    val installed = step(
      creating(connected()),
      Input.Delta(attempt, delta(10, 11, rows("saved", activity), covers = CoverState(Set(cover))))
    )
    val received = step(
      installed.state,
      Input.Succeeded(
        response(
          "create",
          AuthorizedUpdate.Delta(
            delta(10, 11, rows("saved", activity), covers = CoverState(Set(cover)))
          )
        )
      )
    )
    assertEquals(received.state.optimistic.get.displayDb(Map.empty).rawDb, rows("saved", activity))
    assertEquals(received.state.requests(ClientReqId("create")).isPreviewVisible, false)
    assertEquals(
      received.state.requests(ClientReqId("create")).success.map(_.position),
      Some(pos(11))
    )
    assertEquals(received.effects, Nil)
    val List(SyncEffect.Rebase(`attempt`, generation, _, _)) = installed.effects: @unchecked
    val acknowledged = step(
      received.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(11, rows("saved", activity), covers = CoverState(Set(cover)))
      )
    )
    assertEquals(
      acknowledged.state.optimistic.get.displayDb(Map.empty).rawDb,
      rows("saved", activity)
    )
    assertEquals(
      acknowledged.effects.collect { case SyncEffect.Confirm(receipt, _, _) =>
        receipt.clientReqId
      },
      List(ClientReqId("create"))
    )

  for isViewerChange <- List(false, true) do
    test(
      s"a suppressed preview stays hidden through success and later restoration (viewer=$isViewerChange)"
    ):
      val initial = pending(connected(snapshot(10, rows("before"))))
      val removed = step(
        initial,
        Input.Delta(
          attempt,
          delta(
            10,
            11,
            viewer = if isViewerChange then denied else admitted,
            deletes = if isViewerChange then Map.empty else Map(note -> Set(row))
          )
        )
      )
      val reply = response("request", AuthorizedUpdate.Delta(delta(12, 13, rows("saved"))))
      val received = step(removed.state, Input.Succeeded(reply))
      assertEquals(
        received.state.optimistic.get.displayDb(Map.empty).rawDb,
        if isViewerChange then rows("before") else Map.empty
      )
      assertEquals(received.state.requests(ClientReqId("request")).isPreviewVisible, false)
      val List(SyncEffect.Rebase(`attempt`, generation, _, _)) = received.effects: @unchecked
      val restored = step(
        received.state,
        Input.Snapshot(RecoverySource.Rebase(attempt, generation), snapshot(12, rows("restored")))
      )
      assertEquals(restored.state.optimistic.get.displayDb(Map.empty).rawDb, rows("restored"))
      assertEquals(restored.state.requests(ClientReqId("request")).isPreviewVisible, false)
      val List(SyncEffect.Rebase(`attempt`, nextGeneration, _, _)) = restored.effects: @unchecked
      val completed = step(
        restored.state,
        Input.Snapshot(RecoverySource.Rebase(attempt, nextGeneration), snapshot(13, rows("saved")))
      )
      assertEquals(completed.state.optimistic.get.displayDb(Map.empty).rawDb, rows("saved"))
      assertEquals(
        completed.effects.collect { case SyncEffect.Confirm(receipt, _, _) => receipt.clientReqId },
        List(ClientReqId("request"))
      )

  test("recovery evidence accepts only explicit runtime incarnation values"):
    assert(scala.compiletime.testing.typeChecks("""
      import marcel.sync.ClientSync
      def evidence(state: ClientSync.State[Unit]) =
        state.copy(recoveryEvidence = Set(ClientSync.RuntimeIncarnation("runtime")))
    """))
    assert(!scala.compiletime.testing.typeChecks("""
      import marcel.sync.ClientSync
      def evidence(state: ClientSync.State[Unit]) =
        state.copy(recoveryEvidence = Set("runtime"))
    """))

  test("snapshot adoption reports its source through confirmation and reconciliation"):
    val start = connected()
    val recovering = step(start, Input.Recover)
    val Phase.Recovering(generation, _, _, _) = recovering.state.phase: @unchecked
    val source = RecoverySource.Rebase(attempt, generation)
    val accepted = step(recovering.state, Input.Snapshot(source, snapshot(10)))
    assertEquals(accepted.acceptedSnapshotSource, Some(source))
    assertEquals(accepted.state.confirmed, Some(snapshot(10).held))
    val duplicate = step(accepted.state, Input.Snapshot(source, snapshot(10)))
    assertEquals(duplicate.acceptedSnapshotSource, None)
    assertEquals(duplicate.state, accepted.state)
    val again = step(accepted.state, Input.Recover)
    val Phase.Recovering(nextGeneration, _, _, _) = again.state.phase: @unchecked
    val stale =
      step(again.state, Input.Snapshot(RecoverySource.Rebase(attempt, nextGeneration), snapshot(9)))
    assertEquals(stale.acceptedSnapshotSource, None)
    assertEquals(stale.state.confirmed, Some(snapshot(10).held))
    val receiptOnly = step(
      pending(accepted.state),
      Input.Succeeded(
        response(
          "request",
          AuthorizedUpdate.Snapshot(snapshot(11, covers = CoverState(Set(cover))).held)
        )
      )
    )
    assertEquals(receiptOnly.acceptedSnapshotSource, None)
    val barrier = step(receiptOnly.state, Input.Recover)
    val Phase.Recovering(receiptGeneration, _, _, _) = barrier.state.phase: @unchecked
    val receiptSource = RecoverySource.Rebase(attempt, receiptGeneration)
    val settled = step(
      barrier.state,
      Input.Snapshot(receiptSource, snapshot(11, covers = CoverState(Set(cover))))
    )
    assertEquals(settled.acceptedSnapshotSource, Some(receiptSource))
    assert(settled.effects.exists {
      case SyncEffect.Confirm(_, _, _) => true
      case _ => false
    })

  test("only an existing unanswered command awaits an HTTP response"):
    val absent = ready()
    assertEquals(absent.isAwaitingResponse(ClientReqId("request")), false)
    val awaiting = pending(absent)
    assertEquals(awaiting.isAwaitingResponse(ClientReqId("request")), true)
    val succeeded = step(
      awaiting,
      Input.Succeeded(response("request", AuthorizedUpdate.Delta(delta(11, 12))))
    ).state
    assertEquals(succeeded.requests(ClientReqId("request")).success.map(_.position), Some(pos(12)))
    assertEquals(succeeded.isAwaitingResponse(ClientReqId("request")), false)
    assertEquals(step(succeeded, Input.Failed(ClientReqId("request"))).state, succeeded)
    assertEquals(step(awaiting, Input.Failed(ClientReqId("request"))).state.requests.size, 0)

  private val stockKey = LiveQueryKey.of(QueryName("stock"), Json.obj("shelf" -> 3.asJson))
  private val otherKey = LiveQueryKey.of(QueryName("stock"), Json.obj("shelf" -> 4.asJson))
  private def readyResult(value: Int): LiveQueryOutcome = LiveQueryOutcome.Ready(value.asJson)
  private val deniedResult: LiveQueryOutcome = LiveQueryOutcome.Failure(LiveQueryFailure.Denied)
  private val failedResult: LiveQueryOutcome = LiveQueryOutcome.Failure(LiveQueryFailure.Failed)
  private def answered(revision: Int, outcome: LiveQueryOutcome): LiveWatch.Answered =
    val frame = PositionedOutcome(pos(revision), outcome)
    LiveWatch.Answered(frame, Some(frame))
  private def liveDelta(base: Int, revision: Int, outcomes: (LiveQueryKey, LiveQueryOutcome)*) =
    delta(base, revision).copy(liveResults = LiveQueryResults(outcomes.toMap))
  private def watching(keys: LiveQueryKey*): State[Boolean] =
    step(connected(), Input.Watched(keys.toSet)).state

  test("a watched key is asked once on the connected socket and unwatched when dropped"):
    val asked = step(connected(), Input.Watched(Set(stockKey, otherKey)))
    assertEquals(
      asked.effects,
      List(SyncEffect.Watch(attempt, stockKey), SyncEffect.Watch(attempt, otherKey))
    )
    assertEquals(asked.state.watchedKeys, Set(stockKey, otherKey))
    assertEquals(
      asked.state.live,
      Map(stockKey -> LiveWatch.Unanswered, otherKey -> LiveWatch.Unanswered)
    )
    assertEquals(asked.state.liveValues, Map.empty)
    assertEquals(step(asked.state, Input.Watched(Set(stockKey, otherKey))).effects, Nil)
    val dropped = step(asked.state, Input.Watched(Set(stockKey)))
    assertEquals(dropped.effects, List(SyncEffect.Unwatch(attempt, otherKey)))
    assertEquals(dropped.state.watchedKeys, Set(stockKey))

  test("a key watched before the socket connects travels in its bootstrap and is not asked again"):
    val declared = step(ready(), Input.Watched(Set(stockKey)))
    assertEquals(declared.effects, Nil)
    val opened = step(declared.state, Input.SocketOpened(attempt))
    assertEquals(opened.effects, List(SyncEffect.Bootstrap(attempt, Set.empty, Set(stockKey))))
    val bootstrapped = step(
      opened.state,
      Input.Snapshot(
        RecoverySource.Bootstrap(attempt),
        snapshot(10).copy(liveResults = LiveQueryResults(Map(stockKey -> readyResult(1))))
      )
    )
    assertEquals(bootstrapped.effects, Nil)
    assertEquals(bootstrapped.state.liveValues, Map(stockKey -> LiveValue.Ready(1.asJson)))
    assertEquals(bootstrapped.state.confirmed, Some(snapshot(10).held))
    assertEquals(
      bootstrapped.state.live,
      Map(stockKey -> answered(10, readyResult(1)))
    )

  test("an equal-position delta delivers a first result without moving the rows"):
    val asked = watching(stockKey)
    val first = step(asked, Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1))))
    assertEquals(first.state.liveValues, Map(stockKey -> LiveValue.Ready(1.asJson)))
    assertEquals(first.state.confirmed, asked.confirmed)
    assertEquals(first.effects, Nil)

  test("a result for a key that is not watched is ignored"):
    val next = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 11, otherKey -> readyResult(9)))
    )
    assertEquals(next.state.liveValues, Map.empty)
    assertEquals(next.state.confirmed.map(_.position), Some(pos(11)))

  test("a delta buffered during recovery delivers its result after the snapshot is adopted"):
    val recovering = step(watching(stockKey), Input.Recover)
    val SyncEffect.Rebase(_, generation, _, rebasedKeys) = recovering.effects.head: @unchecked
    assertEquals(rebasedKeys, Set(stockKey))
    val olderThanSnapshot = step(
      recovering.state,
      Input.Delta(attempt, liveDelta(10, 11, stockKey -> readyResult(1)))
    )
    assertEquals(olderThanSnapshot.state.liveValues, Map.empty)
    val newerThanSnapshot = step(
      olderThanSnapshot.state,
      Input.Delta(attempt, liveDelta(12, 13, stockKey -> readyResult(3)))
    )
    assertEquals(newerThanSnapshot.state.liveValues, Map.empty)
    val adopted = step(
      newerThanSnapshot.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(12).copy(liveResults = LiveQueryResults(Map(stockKey -> readyResult(2))))
      )
    )
    assertEquals(adopted.state.liveValues, Map(stockKey -> LiveValue.Ready(3.asJson)))
    assertEquals(adopted.state.confirmed.map(_.position), Some(pos(13)))
    assertEquals(adopted.effects, Nil)

  test("a snapshot's result replaces a buffered delta older than the snapshot"):
    val recovering = step(watching(stockKey), Input.Recover)
    val SyncEffect.Rebase(_, generation, _, _) = recovering.effects.head: @unchecked
    val buffered = step(
      recovering.state,
      Input.Delta(attempt, liveDelta(10, 11, stockKey -> readyResult(1)))
    )
    val adopted = step(
      buffered.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(12).copy(liveResults = LiveQueryResults(Map(stockKey -> readyResult(2))))
      )
    )
    assertEquals(adopted.state.liveValues, Map(stockKey -> LiveValue.Ready(2.asJson)))
    assertEquals(adopted.state.confirmed.map(_.position), Some(pos(12)))

  test("a value is kept across a failed re-run and replaced by the next good one"):
    val held = step(
      watching(stockKey, otherKey),
      Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1)))
    ).state
    val failed = step(
      held,
      Input.Delta(attempt, liveDelta(10, 11, stockKey -> failedResult, otherKey -> failedResult))
    )
    assertEquals(
      failed.state.liveValues,
      Map(stockKey -> LiveValue.Failed(Some(1.asJson)), otherKey -> LiveValue.Failed(None))
    )
    assertEquals(failed.effects, Nil)
    val recovered = step(
      failed.state,
      Input.Delta(attempt, liveDelta(11, 12, stockKey -> readyResult(2)))
    )
    assertEquals(recovered.state.liveValues(stockKey), LiveValue.Ready(2.asJson))

  test("a denied key holds no value and is not asked again until access is granted"):
    val refused = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 10, stockKey -> deniedResult))
    )
    assertEquals(refused.state.liveValues, Map(stockKey -> LiveValue.Denied))
    assertEquals(refused.effects, Nil)
    assertEquals(step(refused.state, Input.Watched(Set(stockKey))).effects, Nil)
    val unrelated = step(refused.state, Input.Delta(attempt, delta(10, 11)))
    assertEquals(unrelated.effects, Nil)
    assertEquals(unrelated.state.liveValues, Map(stockKey -> LiveValue.Denied))
    val granted = step(
      unrelated.state,
      Input.Delta(attempt, liveDelta(11, 12, stockKey -> readyResult(5)))
    )
    assertEquals(granted.state.liveValues, Map(stockKey -> LiveValue.Ready(5.asJson)))

  test("a command response keeps the held value and the socket frame delivers the new one"):
    val held = pending(
      step(
        watching(stockKey),
        Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1)))
      ).state
    )
    val ownCommit = liveDelta(10, 11, stockKey -> readyResult(2))
    val responseFirst = step(
      held,
      Input.Succeeded(response("request", AuthorizedUpdate.Delta(delta(10, 11))))
    )
    assertEquals(responseFirst.state.confirmed.map(_.position), Some(pos(11)))
    assertEquals(responseFirst.state.liveValues, Map(stockKey -> LiveValue.Ready(1.asJson)))
    val frameSecond = step(responseFirst.state, Input.Delta(attempt, ownCommit))
    assertEquals(frameSecond.state.liveValues, Map(stockKey -> LiveValue.Ready(2.asJson)))
    assertEquals(frameSecond.state.confirmed.map(_.position), Some(pos(11)))

    val frameFirst = step(held, Input.Delta(attempt, ownCommit))
    assertEquals(frameFirst.state.liveValues, Map(stockKey -> LiveValue.Ready(2.asJson)))
    val responseSecond = step(
      frameFirst.state,
      Input.Succeeded(response("request", AuthorizedUpdate.Delta(delta(10, 11))))
    )
    assertEquals(responseSecond.state.liveValues, Map(stockKey -> LiveValue.Ready(2.asJson)))

    val snapshotResponse = step(
      held,
      Input.Succeeded(response("request", AuthorizedUpdate.Snapshot(snapshot(11).held)))
    )
    assertEquals(snapshotResponse.state.confirmed.map(_.position), Some(pos(11)))
    assertEquals(snapshotResponse.state.liveValues, Map(stockKey -> LiveValue.Ready(1.asJson)))
    assertEquals(
      step(snapshotResponse.state, Input.Delta(attempt, ownCommit)).state.liveValues,
      Map(stockKey -> LiveValue.Ready(2.asJson))
    )

  test("dropping a key forgets its value"):
    val held = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1)))
    ).state
    val dropped = step(held, Input.Watched(Set.empty))
    assertEquals(dropped.state.liveValues, Map.empty)
    assertEquals(dropped.effects, List(SyncEffect.Unwatch(attempt, stockKey)))

  test("logout and login clear the watched keys and their values"):
    val held = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1)))
    ).state
    val changed = step(held, Input.SessionChanged(SyncIdentity("other-identity")))
    assertEquals(changed.state.liveValues, Map.empty)
    assertEquals(changed.state.watchedKeys, Set.empty)
    assertEquals(changed.effects, List(SyncEffect.Close(attempt)))
    val lateFrame = ClientSync.transition(
      changed.state,
      held.session,
      Input.Delta(attempt, liveDelta(10, 11, stockKey -> readyResult(2)))
    )
    assertEquals(lateFrame.state, changed.state)
    val declared = step(changed.state, Input.Watched(Set(stockKey)))
    assertEquals(declared.effects, Nil)
    val reopened = step(declared.state, Input.SocketOpened(attempt.next))
    assertEquals(
      reopened.effects,
      List(SyncEffect.Bootstrap(attempt.next, Set.empty, Set(stockKey)))
    )

  test("a late bootstrap older than a held result cannot replace it"):
    val declared = step(ready(), Input.Watched(Set(stockKey))).state
    val awaiting = step(declared, Input.SocketOpened(attempt)).state
    val recovering = step(awaiting, Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = recovering.effects.head: @unchecked
    val http = step(
      recovering.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(11).copy(liveResults = LiveQueryResults(Map(stockKey -> deniedResult)))
      )
    )
    assertEquals(http.state.liveValues, Map(stockKey -> LiveValue.Denied))
    val late = step(
      http.state,
      Input.Snapshot(
        RecoverySource.Bootstrap(attempt),
        snapshot(10).copy(liveResults = LiveQueryResults(Map(stockKey -> readyResult(1))))
      )
    )
    assertEquals(late.state.liveValues, Map(stockKey -> LiveValue.Denied))
    assertEquals(late.state.confirmed.map(_.position), Some(pos(11)))

  test("an older delta cannot replace a held result and a newer one can"):
    val held = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 11, stockKey -> readyResult(5)))
    ).state
    val older = step(held, Input.Delta(attempt, liveDelta(9, 10, stockKey -> readyResult(1))))
    assertEquals(older.state.liveValues, Map(stockKey -> LiveValue.Ready(5.asJson)))
    assertEquals(older.state.confirmed.map(_.position), Some(pos(11)))
    val newer =
      step(older.state, Input.Delta(attempt, liveDelta(11, 12, stockKey -> readyResult(6))))
    assertEquals(newer.state.liveValues, Map(stockKey -> LiveValue.Ready(6.asJson)))

  test("a delta that cannot apply delivers no result before recovery"):
    val gap = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(12, 13, stockKey -> readyResult(3)))
    )
    assertEquals(gap.state.liveValues, Map.empty)
    assert(gap.effects.exists {
      case SyncEffect.Rebase(`attempt`, _, _, keys) => keys == Set(stockKey)
      case _ => false
    })

  test("recovery keeps the last success buffered before a snapshot that reports a failure"):
    val held = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1)))
    ).state
    val recovering = step(held, Input.Recover)
    val SyncEffect.Rebase(_, generation, _, _) = recovering.effects.head: @unchecked
    val succeeded = step(
      recovering.state,
      Input.Delta(attempt, liveDelta(10, 11, stockKey -> readyResult(2)))
    )
    val failed = step(
      succeeded.state,
      Input.Delta(attempt, liveDelta(11, 12, stockKey -> failedResult))
    )
    val adopted = step(
      failed.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(12).copy(liveResults = LiveQueryResults(Map(stockKey -> failedResult)))
      )
    )
    assertEquals(
      adopted.state.live,
      Map(
        stockKey -> LiveWatch.Answered(
          PositionedOutcome(pos(12), failedResult),
          Some(PositionedOutcome(pos(11), readyResult(2)))
        )
      )
    )
    assertEquals(adopted.state.confirmed.map(_.position), Some(pos(12)))

  private def heldWithHttpResult(revision: Int, value: Int): State[Boolean] =
    val declared = step(ready(), Input.Watched(Set(stockKey))).state
    val awaiting = step(declared, Input.SocketOpened(attempt)).state
    val recovering = step(awaiting, Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = recovering.effects.head: @unchecked
    step(
      recovering.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(revision).copy(liveResults = LiveQueryResults(Map(stockKey -> readyResult(value))))
      )
    ).state

  test("a failure falls back to the same result when an HTTP failure beats the socket result"):
    val held = heldWithHttpResult(10, 1)
    val recovering = step(held, Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = recovering.effects.head: @unchecked
    val failed = step(
      recovering.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(12).copy(liveResults = LiveQueryResults(Map(stockKey -> failedResult)))
      )
    )
    assertEquals(failed.state.liveValues, Map(stockKey -> LiveValue.Failed(Some(1.asJson))))
    val late = step(
      failed.state,
      Input.Snapshot(
        RecoverySource.Bootstrap(attempt),
        snapshot(11).copy(liveResults = LiveQueryResults(Map(stockKey -> readyResult(2))))
      )
    )
    assertEquals(late.state.liveValues, Map(stockKey -> LiveValue.Failed(Some(2.asJson))))
    assertEquals(late.state.confirmed.map(_.position), Some(pos(12)))

  test("a failure falls back to the same result when the socket result beats the HTTP failure"):
    val held = heldWithHttpResult(10, 1)
    val bootstrapped = step(
      held,
      Input.Snapshot(
        RecoverySource.Bootstrap(attempt),
        snapshot(11).copy(liveResults = LiveQueryResults(Map(stockKey -> readyResult(2))))
      )
    )
    val recovering = step(bootstrapped.state, Input.Recover)
    val SyncEffect.Rebase(_, generation, _, _) = recovering.effects.head: @unchecked
    val failed = step(
      recovering.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(12).copy(liveResults = LiveQueryResults(Map(stockKey -> failedResult)))
      )
    )
    assertEquals(failed.state.liveValues, Map(stockKey -> LiveValue.Failed(Some(2.asJson))))

  test("a failure falls back to the same result in either delivery order of two deltas"):
    val held = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1)))
    ).state
    val failure = liveDelta(10, 12, stockKey -> failedResult)
    val success = liveDelta(10, 11, stockKey -> readyResult(2))
    val failureFirst =
      step(step(held, Input.Delta(attempt, failure)).state, Input.Delta(attempt, success))
    assertEquals(failureFirst.state.liveValues, Map(stockKey -> LiveValue.Failed(Some(2.asJson))))
    val successFirst = step(
      step(held, Input.Delta(attempt, success)).state,
      Input.Delta(attempt, liveDelta(11, 12, stockKey -> failedResult))
    )
    assertEquals(successFirst.state.liveValues, Map(stockKey -> LiveValue.Failed(Some(2.asJson))))

  test("a denial is a barrier: no result from before it survives a failure in any order"):
    val held = step(
      watching(stockKey),
      Input.Delta(attempt, liveDelta(10, 10, stockKey -> readyResult(1)))
    ).state
    val failed = step(held, Input.Delta(attempt, liveDelta(10, 12, stockKey -> failedResult)))
    assertEquals(failed.state.liveValues, Map(stockKey -> LiveValue.Failed(Some(1.asJson))))
    val denied =
      step(failed.state, Input.Delta(attempt, liveDelta(10, 11, stockKey -> deniedResult)))
    assertEquals(denied.state.liveValues, Map(stockKey -> LiveValue.Failed(None)))
    val resurrected = step(
      denied.state,
      Input.Delta(attempt, liveDelta(9, 10, stockKey -> readyResult(0)))
    )
    assertEquals(resurrected.state.liveValues, Map(stockKey -> LiveValue.Failed(None)))

  test("a key watched during an HTTP recovery without a socket is asked at the next bootstrap"):
    val recovering = step(ready(), Input.Recover)
    val SyncEffect.Fetch(generation, _, requested) = recovering.effects.head: @unchecked
    assertEquals(requested, Set.empty)
    val declared = step(recovering.state, Input.Watched(Set(stockKey)))
    val adopted = step(
      declared.state,
      Input.Snapshot(RecoverySource.Http(generation), snapshot(11))
    )
    assertEquals(adopted.effects, Nil)
    assertEquals(adopted.state.live, Map(stockKey -> LiveWatch.Unanswered))
    val opened = step(adopted.state, Input.SocketOpened(attempt))
    assertEquals(opened.effects, List(SyncEffect.Bootstrap(attempt, Set.empty, Set(stockKey))))

  private val noteHistory: CoveringKey.History = CoveringKey.History(note, row)
  private def history(titles: String*): RecordHistory =
    RecordHistory(
      note,
      row,
      HistoryOutcome.Entries(
        titles.toList.zipWithIndex.map((title, index) =>
          HistoryEntryRow(
            EventId(s"event-$index"),
            TxnId(s"txn-$index"),
            Instant.EPOCH,
            ChangeOrigin.DirectAppend,
            EntityChange.Created(Map("title" -> Json.fromString(title))),
            Nil
          )
        )
      )
    )
  private def historyDelta(base: Int, revision: Int, records: RecordHistory*) =
    delta(base, revision).copy(histories = records.toList)
  private def hydrated(record: RecordHistory): State[Boolean] =
    val asked = step(connected(), Input.Demand(Set(noteHistory)))
    val SyncEffect.Subscribe(_, generation, _) = asked.effects.head: @unchecked
    step(
      asked.state,
      Input.Hydration(
        attempt,
        PositionedHydration(pos(10), generation.value, Hydrated.History(record))
      )
    ).state

  test("a demanded history is hydrated beside the rows and asked again only by a new socket"):
    val asked = step(connected(), Input.Demand(Set(noteHistory)))
    assertEquals(
      asked.effects,
      List(SyncEffect.Subscribe(attempt, asked.state.generation, noteHistory))
    )
    val held = hydrated(history("draft"))
    assertEquals(
      held.histories,
      Map(noteHistory -> PositionedHistory(pos(10), history("draft").outcome))
    )
    assertEquals(held.confirmed, asked.state.confirmed)
    assertEquals(step(held, Input.Demand(Set(noteHistory))).effects, Nil)
    assertEquals(
      step(held, Input.SocketOpened(attempt.next)).effects,
      List(
        SyncEffect.Close(attempt),
        SyncEffect.Bootstrap(attempt.next, Set(noteHistory), Set.empty)
      )
    )

  test("a history demanded without a socket is fetched and stays out of the confirmed covers"):
    val asked = step(ready(), Input.Demand(Set(noteHistory)))
    val SyncEffect.Fetch(generation, covers, _) = asked.effects.head: @unchecked
    assertEquals(covers, Set[CoveringKey](noteHistory))
    val served = step(
      asked.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(11).copy(histories = List(history("draft")))
      )
    )
    assertEquals(served.effects, Nil)
    assertEquals(served.state.histories.keySet, Set(noteHistory))
    assertEquals(served.state.confirmed.map(_.covers), Some(CoverState.empty))
    assertEquals(served.state.declinedCovers, Set.empty)

  test("a held history takes newer frames, ignores older ones and survives a command response"):
    val newer = step(
      hydrated(history("draft")),
      Input.Delta(attempt, historyDelta(10, 11, history("draft", "final")))
    ).state
    assertEquals(
      newer.histories,
      Map(noteHistory -> PositionedHistory(pos(11), history("draft", "final").outcome))
    )
    val older = step(newer, Input.Delta(attempt, historyDelta(9, 10, history("stale")))).state
    assertEquals(older.histories, newer.histories)
    val unchanged = step(newer, Input.Delta(attempt, historyDelta(11, 12))).state
    assertEquals(unchanged.histories, newer.histories)
    val responded = step(
      pending(unchanged),
      Input.Succeeded(
        response("request", AuthorizedUpdate.Delta(historyDelta(12, 13, history("ignored"))))
      )
    ).state
    assertEquals(responded.confirmed.map(_.position), Some(pos(13)))
    assertEquals(responded.histories, newer.histories)
    val emptied = step(responded, Input.Delta(attempt, historyDelta(12, 13, history()))).state
    assertEquals(
      emptied.histories,
      Map(noteHistory -> PositionedHistory(pos(13), HistoryOutcome.Entries(Nil)))
    )

  test("a history hydrated behind a command response's rows is kept without a rebase"):
    val asked = step(connected(), Input.Demand(Set(noteHistory)))
    val SyncEffect.Subscribe(_, generation, _) = asked.effects.head: @unchecked
    val responded = step(
      pending(asked.state),
      Input.Succeeded(response("request", AuthorizedUpdate.Delta(delta(10, 11))))
    ).state
    assertEquals(responded.confirmed.map(_.position), Some(pos(11)))
    val received = step(
      responded,
      Input.Hydration(
        attempt,
        PositionedHydration(pos(10), generation.value, Hydrated.History(history("draft")))
      )
    )
    assertEquals(received.effects, Nil)
    assertEquals(received.state.hydration, Map.empty[CoveringKey, Generation])
    assertEquals(
      received.state.histories,
      Map(noteHistory -> PositionedHistory(pos(10), history("draft").outcome))
    )

  test("reconnect confirms the original request only after receipt output rows are synchronized"):
    val id = ClientReqId("lost-ack")
    val dispatched = pending(ready(), id.value)
    val uncertain = step(dispatched, Input.Uncertain(id)).state
    assertEquals(uncertain.requests(id).previewState, PreviewState.Suppressed)
    val recovering = step(uncertain, Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = recovering.effects.head: @unchecked
    val receipt = CommandReceipt(id, TxnId("created"), DbPatch.empty(EventId("same-cursor")), Nil)
    val recovered = step(
      recovering.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(11).copy(commandOutcomes = List(RecoveredCommand.Confirmed(receipt, Set(cover))))
      )
    )
    assert(!recovered.effects.exists {
      case SyncEffect.ConfirmRecovered(_, _, _) => true; case _ => false
    })
    val SyncEffect.Fetch(outputGeneration, covers, _) = recovered.effects.last: @unchecked
    assertEquals(covers, Set[CoveringKey](cover))
    val applied = step(
      recovered.state,
      Input.Snapshot(
        RecoverySource.Http(outputGeneration),
        snapshot(11, rows("created", activity), covers = CoverState(Set(cover)))
      )
    )
    assertEquals(
      applied.state.confirmed.get.rows(activity)(row)("title"),
      Json.fromString("created")
    )
    assertEquals(
      applied.effects,
      List(SyncEffect.ConfirmRecovered(receipt, CommandName("edit"), PageEpoch(7)))
    )
    assertEquals(applied.state.requests.get(id), None)

  test("a recovered callback sees the latest visible receipt rows after a buffered delta"):
    val id = ClientReqId("lost-before-revocation")
    val created = rows("private output", activity)
    val stillVisible = rows("other output", activity, other)
    val edited = rows("edited output", activity, other)
    val outputs = Map(activity -> (created(activity) ++ stillVisible(activity)))
    val covers = Set[CoveringKey.Slice](cover, CoveringKey.Row(activity, other))
    val dispatched = pending(connected(), id.value)
    val recovering = step(step(dispatched, Input.Uncertain(id)).state, Input.Recover)
    val SyncEffect.Rebase(_, generation, _, _) = recovering.effects.head: @unchecked
    val buffered = step(
      recovering.state,
      Input.Delta(attempt, delta(11, 12, edited, deletes = Map(activity -> Set(row))))
    )
    val receipt = CommandReceipt(
      id,
      TxnId("receipt-before-revocation"),
      DbPatch(EventId("same-cursor"), EventId("same-cursor"), outputs, Map.empty, List(id)),
      Nil
    )
    val out = step(
      buffered.state,
      Input.Snapshot(
        RecoverySource.Rebase(attempt, generation),
        snapshot(11, outputs, covers = CoverState(covers)).copy(
          commandOutcomes = List(RecoveredCommand.Confirmed(receipt, covers))
        )
      )
    )
    assertEquals(out.state.confirmed.map(_.rows), Some(edited))
    val List(SyncEffect.ConfirmRecovered(confirmed, _, _)) = out.effects: @unchecked
    assertEquals(confirmed.clientReqId, id)
    assertEquals(confirmed.patch.upserts, edited)

  test("unknown recovery retains identity; rejection settles it; obsolete session cannot confirm"):
    val id = ClientReqId("unknown")
    val original = pending(ready(), id.value)
    val recovering = step(step(original, Input.Uncertain(id)).state, Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = recovering.effects.head: @unchecked
    val unknown = step(
      recovering.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(11).copy(commandOutcomes = List(RecoveredCommand.Unknown(id)))
      )
    )
    assertEquals(unknown.state.requests(id).pageEpoch, PageEpoch(7))
    assertEquals(unknown.effects, List(SyncEffect.Unresolved(id, PageEpoch(7))))
    val again = step(unknown.state, Input.Recover)
    val SyncEffect.Fetch(nextGeneration, _, _) = again.effects.head: @unchecked
    val errors = List(
      OperationError.Form("REFUSED", marcel.i18n.Message(marcel.i18n.FrameworkCopy.actionRejected))
    )
    val rejected = step(
      again.state,
      Input.Snapshot(
        RecoverySource.Http(nextGeneration),
        snapshot(12).copy(commandOutcomes = List(RecoveredCommand.Rejected(id, errors)))
      )
    )
    assertEquals(rejected.effects, List(SyncEffect.Reject(id, errors, PageEpoch(7))))
    assertEquals(rejected.state.requests.get(id), None)
    val changed = step(again.state, Input.SessionChanged(SyncIdentity("new-account"))).state
    val stale = ClientSync.transition(
      changed,
      again.state.session,
      Input.Snapshot(RecoverySource.Http(nextGeneration), snapshot(12))
    )
    assertEquals(stale.state, changed)
    assertEquals(stale.effects, Nil)

  test("a late published request ID asks sync for its typed outcome without declaring success"):
    val id = ClientReqId("late-original")
    val original = step(pending(connected(), id.value), Input.Uncertain(id)).state
    val late =
      step(original, Input.Delta(attempt, delta(10, 11, rows("late commit"), ids = List(id))))
    assertEquals(late.state.confirmed.get.rows, rows("late commit"))
    assertEquals(late.state.requests(id).lifecycle, RequestLifecycle.NeedsVerification)
    assert(late.effects.exists { case SyncEffect.Rebase(_, _, _, _) => true; case _ => false })
    assert(!late.effects.exists {
      case SyncEffect.ConfirmRecovered(_, _, _) => true; case _ => false
    })

  test("a later unknown command is checked after an earlier generation succeeds or fails"):
    val id = ClientReqId("omitted-from-first-recovery")
    val recovering = step(pending(ready(), id.value), Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = recovering.effects.head: @unchecked
    val source = RecoverySource.Http(generation)
    assertEquals(
      ClientSync.acceptedRequest(recovering.state, source).get.commandIds,
      Set.empty[ClientReqId]
    )
    val uncertain = step(recovering.state, Input.Uncertain(id))
    def checkAsked(result: ClientSync.Result[Boolean]): Generation =
      val List(SyncEffect.Fetch(next, _, _)) = result.effects: @unchecked
      assertEquals(
        ClientSync.acceptedRequest(result.state, RecoverySource.Http(next)).get.commandIds,
        Set(id)
      )
      next
    val received = step(uncertain.state, Input.Snapshot(source, snapshot(11)))
    val next = checkAsked(received)
    val answered = step(
      received.state,
      Input.Snapshot(
        RecoverySource.Http(next),
        snapshot(11).copy(commandOutcomes = List(RecoveredCommand.Unknown(id)))
      )
    )
    assertEquals(answered.effects, List(SyncEffect.Unresolved(id, PageEpoch(7))))
    val failed = step(uncertain.state, Input.RecoveryFailed(generation))
    assertEquals(failed.effects, List(SyncEffect.Recheck(id)))
    val _ = checkAsked(step(failed.state, Input.Recover))
    val retryable = step(answered.state, Input.Recover)
    val SyncEffect.Fetch(recheck, _, _) = retryable.effects.head: @unchecked
    val failedRecheck = step(retryable.state, Input.RecoveryFailed(recheck))
    assertEquals(failedRecheck.state.requests(id).lifecycle, RequestLifecycle.CanRetry)

  test("an awaited outcome can remain pending over successive read-only checks"):
    val id = ClientReqId("long-effect")
    val uncertain = step(pending(ready(), id.value), Input.Uncertain(id)).state
    val waiting = (1 to 5).foldLeft(uncertain) { (state, _) =>
      val requested = step(state, Input.Recover)
      val SyncEffect.Fetch(generation, _, _) = requested.effects.head: @unchecked
      val checked = step(
        requested.state,
        Input.Snapshot(
          RecoverySource.Http(generation),
          snapshot(11).copy(commandOutcomes = List(RecoveredCommand.Waiting(id)))
        )
      )
      assertEquals(checked.effects, List(SyncEffect.Waiting(id, PageEpoch(7))))
      checked.state
    }
    assertEquals(waiting.requests(id).lifecycle, RequestLifecycle.WaitingForOutcome)
    val requested = step(waiting, Input.Recover)
    val SyncEffect.Fetch(generation, _, _) = requested.effects.head: @unchecked
    val receipt = CommandReceipt(id, TxnId("after-five-checks"), DbPatch.empty(EventId("11")), Nil)
    val completed = step(
      requested.state,
      Input.Snapshot(
        RecoverySource.Http(generation),
        snapshot(12).copy(commandOutcomes = List(RecoveredCommand.Confirmed(receipt, Set.empty)))
      )
    )
    assertEquals(
      completed.effects,
      List(SyncEffect.ConfirmRecovered(receipt, CommandName("edit"), PageEpoch(7)))
    )
