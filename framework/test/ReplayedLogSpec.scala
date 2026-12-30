package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.read.CommittedState
import marcel.rules.InvariantSet
import marcel.runtime.ReplayedLog
import marcel.runtime.db.{EntityTableRepo, EntityTables, StoredEntities}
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

  private val defs = Map(
    entity -> EntityDef[Json](entity, Map("name" -> FieldDef.Str(required = true)))
  )

  private def replay(
      events: List[Event],
      defs: Map[EntityName, EntityDef[?]] = defs
  ): IO[ReplayedLog] =
    val tables =
      EntityTables.of(defs.values.toList, Nil, InvariantSet.empty, Right(TestBuild("test")))
    for
      path <- IO(JFiles.createTempFile("replayed-log-spec-", ".db"))
      _ <- EventStore.appendTo(path)(events)
      replayed <- EventStore.open(path).use { store =>
        ReplayedLog
          .intoTables(
            defs,
            MigrationRegistry.empty,
            store,
            store.entityTables(tables),
            StoredEntities(tables, store.tableReads)
          )
          .flatMap(replayed =>
            IO.blocking(
              replayed.copy(state = replayed.state.copy(rows = rowsInMemory(replayed.state.rows)))
            )
          )
      }
    yield replayed

  private def fromLogStart(rows: RawDb, cursor: EventId, eventCount: Int): ReplayedLog =
    ReplayedLog(
      CommittedState(rows, cursor, None),
      eventCount.toLong,
      ReplayedLog.Start.AtLogStart(
        ReplayedLog.RebuildReason.Unusable(EntityTableRepo.Unusable.Missing)
      )
    )

  test("an empty log replays to the start state"):
    replay(Nil).assertEquals(fromLogStart(Map(entity -> Map.empty), EventId.logStart, 0))

  test("a log of several pages replays to the state of the whole log"):
    val events = List.tabulate(EventStore.ReplayPageSize + 1)(created) :+ renamedFirst
    replay(events).assertEquals(
      fromLogStart(Projection.projectAll(events, defs), EventId("renamed"), events.size)
    )

  test("a value whose decoder throws stops no replay that replaces it after it was saved"):
    val decodedName =
      Decoder[String].at("name").map(name => Json.obj("name" -> name.toInt.toString.asJson))
    val throwing = EntityDef[Json](entity, Map("name" -> FieldDef.Str(required = true)))(using
      decodedName,
      Encoder.encodeJson
    )
    val old = created(0)
    val fixed = Event.FieldUpdated(
      envelope("fixed"),
      entity,
      Ref("0"),
      Map("name" -> Json.fromString("1")),
      Version(1),
      None
    )
    val rowsBetween = List.tabulate(ReplayedLog.RowsPerSave)(index =>
      Event.EntityDeleted(envelope(s"gone-$index"), entity, Ref(s"gone-$index"), Version(1))
    )
    val events = old :: rowsBetween ::: List(fixed)
    replay(events, Map(entity -> throwing)).assertEquals(
      fromLogStart(Projection.projectAll(events, defs), EventId("fixed"), events.size)
    )
