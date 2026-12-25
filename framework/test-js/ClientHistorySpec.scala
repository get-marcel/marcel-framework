package marcel.test

import java.time.Instant

import cats.data.NonEmptyList
import io.circe.parser.decode
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.sync.*
import marcel.platform.*
import marcel.sync.ClientSync.{Event as Input, Effect as SyncEffect, *}
import munit.FunSuite

class ClientHistorySpec extends FunSuite:
  import ClientHistorySpec.*

  private val memoDef = MarcelEntity.of[Memo]
  private val memo = RefTo[Memo]("memo-1")
  private val key: CoveringKey.History = CoveringKey.History(memoDef.name, memo.toRef)
  private val attempt = SocketAttempt(1)

  private def pos(revision: Int): PublishedPosition =
    decode[PublishedPosition](s"""{"incarnation":"runtime","revision":"$revision"}""").toOption.get
  private def version(title: String): Memo = Memo(memo, Instant.EPOCH, Instant.EPOCH, title)
  private def entry(index: Int, change: EntityChange[Memo]): HistoryEntry[Memo] = HistoryEntry(
    EventId(s"event-$index"),
    TxnId(s"txn-$index"),
    Instant.ofEpochMilli(index.toLong),
    ChangeOrigin.Command(CommandName("RenameMemo"), None),
    change,
    Nil
  )
  private val created = entry(1, EntityChange.Created(version("draft")))
  private val renamed = entry(2, EntityChange.Updated(version("draft"), version("final")))
  private def record(entries: HistoryEntry[Memo]*): RecordHistory = RecordHistory(
    memoDef.name,
    memo.toRef,
    HistoryOutcome.Entries(entries.toList.map(HistoryEntryRow.of(memoDef, _)))
  )
  private def snapshot(revision: Int): AuthorizedSnapshot[Unit] = AuthorizedSnapshot(
    pos(revision),
    EventId(s"cursor-$revision"),
    Map.empty,
    AuthorizedViewer.Anonymous(()),
    CoverState.empty,
    LiveQueryResults.empty,
    Nil
  )
  private def delta(base: Int, revision: Int, records: RecordHistory*): AuthorizedDelta[Unit] =
    AuthorizedDelta(
      pos(base),
      pos(revision),
      DbPatch(EventId(s"cursor-$base"), EventId(s"cursor-$revision"), Map.empty, Map.empty, Nil),
      AuthorizedViewer.Anonymous(()),
      CoverState.empty,
      LiveQueryResults.empty,
      records.toList
    )
  private def step(state: State[Unit], input: Input[Unit]): Result[Unit] =
    ClientSync.transition(state, state.session, input)

  private def pageHistory(state: State[Unit]): SliceOne[NonEmptyList[HistoryEntry[Memo]]] =
    SliceRuntime.sync(state, state.confirmed.fold(CoverState.empty)(_.covers))
    CommittedState(Map.empty, EventId("cursor"), None).db.as[Schema].memos.history(memo)

  private def holding(outcome: HistoryOutcome): State[Unit] =
    State
      .empty[Unit](SyncIdentity("identity"))
      .copy(histories = Map(key -> PositionedHistory(pos(10), outcome)))

  override def beforeEach(context: BeforeEach): Unit =
    SliceRuntime.reset(SessionGeneration(0))

  test("a history is Pending until hydrated, then follows the deltas that change it"):
    val opened = step(State.empty[Unit](SyncIdentity("identity")), Input.SocketOpened(attempt))
    val connected =
      step(opened.state, Input.Snapshot(RecoverySource.Bootstrap(attempt), snapshot(10))).state
    assertEquals(pageHistory(connected), SliceOne.Pending)
    val misses = SliceRuntime.drain(connected.session).misses
    assertEquals(misses, List(key))
    val asked = step(connected, Input.Demand(misses.toSet))
    val SyncEffect.Subscribe(_, generation, _) = asked.effects.head: @unchecked
    assertEquals(pageHistory(asked.state), SliceOne.Pending)
    assertEquals(SliceRuntime.drain(asked.state.session).misses, Nil)
    val hydrated = step(
      asked.state,
      Input.Hydration(
        attempt,
        PositionedHydration(pos(10), generation.value, Hydrated.History(record(created)))
      )
    ).state
    assertEquals(pageHistory(hydrated), SliceOne.Found(NonEmptyList.one(created)))
    val appended =
      step(hydrated, Input.Delta(attempt, delta(10, 11, record(created, renamed)))).state
    assertEquals(pageHistory(appended), SliceOne.Found(NonEmptyList.of(created, renamed)))
    val untouched = step(appended, Input.Delta(attempt, delta(11, 12))).state
    assertEquals(pageHistory(untouched), SliceOne.Found(NonEmptyList.of(created, renamed)))
    val refused = step(untouched, Input.Delta(attempt, delta(12, 13, record()))).state
    assertEquals(pageHistory(refused), SliceOne.Absent)
    assertEquals(SliceRuntime.drain(refused.session).misses, Nil)

  test("a history the next snapshot declines is dropped and stays pending"):
    val opened = step(State.empty[Unit](SyncIdentity("identity")), Input.SocketOpened(attempt))
    val connected =
      step(opened.state, Input.Snapshot(RecoverySource.Bootstrap(attempt), snapshot(10))).state
    val asked = step(connected, Input.Demand(Set(key)))
    val SyncEffect.Subscribe(_, hydration, _) = asked.effects.head: @unchecked
    val hydrated = step(
      asked.state,
      Input.Hydration(
        attempt,
        PositionedHydration(pos(10), hydration.value, Hydrated.History(record(created)))
      )
    ).state
    val recovering = step(hydrated, Input.Recover)
    val List(SyncEffect.Rebase(_, generation, covers, _)) = recovering.effects: @unchecked
    assert(covers.contains(key), covers)
    val declined = step(
      recovering.state,
      Input.Snapshot(RecoverySource.Rebase(attempt, generation), snapshot(20))
    ).state
    assertEquals(declined.histories.get(key), None)
    assertEquals(declined.declinedCovers, Set[CoveringKey](key))
    assertEquals(pageHistory(declined), SliceOne.Pending)
    assertEquals(SliceRuntime.drain(declined.session).misses, Nil)

  test("a held entry the entity cannot decode reads as absent and is reported once"):
    val undecodable =
      HistoryEntryRow.of(memoDef, created).copy(change = EntityChange.Created(Map.empty))
    val state = holding(HistoryOutcome.Entries(List(undecodable)))
    assertEquals(pageHistory(state), SliceOne.Absent)
    SliceRuntime.drain(state.session).unavailable.toList match
      case List(
            (`key`, UnavailableHistory.Undecodable(EntityHistoryError.UndecodableVersion(event, _)))
          ) =>
        assertEquals(event, created.event)
      case other => fail(s"expected one undecodable version, got $other")
    assertEquals(pageHistory(state), SliceOne.Absent)
    assertEquals(SliceRuntime.drain(state.session), SliceRuntime.Drained(Nil, Map.empty))

  test("a history the server could not read reads as absent and is reported once"):
    val state = holding(HistoryOutcome.Failed)
    assertEquals(pageHistory(state), SliceOne.Absent)
    assertEquals(pageHistory(state), SliceOne.Absent)
    assertEquals(
      SliceRuntime.drain(state.session),
      SliceRuntime.Drained(Nil, Map(key -> UnavailableHistory.ServerFailed))
    )
    assertEquals(pageHistory(state), SliceOne.Absent)
    assertEquals(SliceRuntime.drain(state.session), SliceRuntime.Drained(Nil, Map.empty))

  test("an unavailable history wakes the listener and is reported again after it recovers"):
    var wakes = 0
    val listener = () => wakes += 1
    SliceRuntime.listen(listener)
    try
      val failed = holding(HistoryOutcome.Failed)
      val recovered = holding(HistoryOutcome.Entries(List(HistoryEntryRow.of(memoDef, created))))
      assertEquals(pageHistory(failed), SliceOne.Absent)
      assertEquals(wakes, 1)
      assertEquals(SliceRuntime.drain(failed.session).unavailable.keySet, Set(key))
      assertEquals(pageHistory(recovered), SliceOne.Found(NonEmptyList.one(created)))
      assertEquals(pageHistory(failed), SliceOne.Absent)
      assertEquals(wakes, 2)
      assertEquals(SliceRuntime.drain(failed.session).unavailable.keySet, Set(key))
    finally SliceRuntime.unlisten(listener)

object ClientHistorySpec:
  final case class Memo(
      id: RefTo[Memo],
      createdAt: Instant,
      updatedAt: Instant,
      title: String
  ) extends Entity[Memo] derives MarcelCodec, MarcelEntity

  type Schema = (memos: Memo)
