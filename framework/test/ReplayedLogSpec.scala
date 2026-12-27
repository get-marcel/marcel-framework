package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.Json
import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.read.CommittedState
import marcel.runtime.ReplayedLog
import marcel.runtime.store.EventStore
import marcel.write.Projection
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles

class ReplayedLogSpec extends CatsEffectSuite:

  private val entity = EntityName("widget")

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId(s"txn-$id"), causation = None)

  private def created(index: Int): Event =
    Event.EntityCreated(
      envelope(s"created-$index"),
      entity,
      Ref(s"$index"),
      Map("name" -> Json.fromString(s"widget $index")),
      Version(1)
    )

  private val renamedFirst: Event =
    Event.FieldUpdated(
      envelope("renamed"),
      entity,
      Ref("0"),
      Map("name" -> Json.fromString("renamed")),
      Version(1),
      None
    )

  private def replay(events: List[Event]) =
    for
      path <- IO(JFiles.createTempFile("replayed-log-spec-", ".db"))
      _ <- EventStore.appendTo(path)(events)
      replayed <- EventStore.open(path).use(ReplayedLog.of(_, Map.empty, MigrationRegistry.empty))
    yield replayed

  test("an empty log replays to the start state"):
    replay(Nil).assertEquals(ReplayedLog(CommittedState.start(None), 0L))

  test("a log of several pages replays to the state of the whole log"):
    val events = List.tabulate(EventStore.ReplayPageSize + 1)(created) :+ renamedFirst
    replay(events).assertEquals(
      ReplayedLog(
        CommittedState(Projection.projectAll(events, Map.empty), EventId("renamed"), None),
        events.size.toLong
      )
    )
