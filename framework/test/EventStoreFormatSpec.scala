package marcel.test

import marcel.codec.Codecs.given
import marcel.core.*
import marcel.runtime.store.{EventStore, EventStoreFormat}

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.parser.{decode, parse}
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.sql.{Connection, DriverManager}
import java.time.Instant
import scala.util.Using

class EventStoreFormatSpec extends CatsEffectSuite:

  private val logs = List(
    "entity-history-85.0.2",
    "epoch-millis-timestamps-68.1.0",
    "epoch-millis-async-lifecycle-68.1.0",
    "stored-file-path-94.3.0",
    "effect-legacy-rewrites-115.1.0"
  )

  private def linesOf(log: String): List[String] =
    Files
      .readString(Path.of(s"framework/test/resources/$log.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList

  private def connected[A](path: Path)(use: Connection => A): A =
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path"))(use)

  private val oldSchema = List(
    """CREATE TABLE events (
      |  seq     INTEGER PRIMARY KEY,
      |  id      TEXT    NOT NULL UNIQUE,
      |  payload TEXT    NOT NULL
      |) STRICT""".stripMargin,
    "CREATE INDEX idx_events_txn ON events(json_extract(payload, '$.txn'))",
    "CREATE INDEX idx_events_entity_ref " +
      "ON events(json_extract(payload, '$.entity'), json_extract(payload, '$.ref'))",
    "CREATE INDEX idx_events_user_id ON events(json_extract(payload, '$.userId')) " +
      "WHERE json_extract(payload, '$.userId') IS NOT NULL",
    "CREATE INDEX idx_events_client_req_id ON events(json_extract(payload, '$.clientReqId')) " +
      "WHERE json_extract(payload, '$.clientReqId') IS NOT NULL",
    "CREATE INDEX idx_events_requested_job ON events(json_extract(payload, '$.trackedJobId')) " +
      "WHERE json_extract(payload, '$.kind') = 'job.requested'",
    "CREATE INDEX idx_events_migration_txn ON events(json_extract(payload, '$.txn')) " +
      "WHERE json_extract(payload, '$.entity') = 'migrationRecord'",
    "CREATE TABLE published_position (stamp TEXT, cursor TEXT)",
    "INSERT INTO published_position VALUES (NULL, 'kept')",
    "PRAGMA user_version=1"
  )

  private def oldStore(rows: List[(Long, String, String)]): IO[Path] = IO.blocking {
    val path = Files.createTempFile("event-store-format-", ".db")
    connected(path) { connection =>
      Using.resource(connection.createStatement())(statement =>
        oldSchema.foreach(statement.execute(_): Unit)
      )
      Using.resource(connection.prepareStatement("INSERT INTO events VALUES (?, ?, ?)")) { insert =>
        rows.foreach { (seq, id, payload) =>
          insert.setLong(1, seq)
          insert.setString(2, id)
          insert.setString(3, payload)
          insert.executeUpdate(): Unit
        }
      }
    }
    path
  }

  // A codec may have escaped characters that circe prints as they are.
  private def printed(line: String): String = parse(line).fold(throw _, _.noSpaces)

  private def rowsOf(lines: List[String]): List[(Long, String, String)] =
    lines.zipWithIndex.map((line, index) =>
      (index + 1L, decode[Event](line).fold(throw _, _.envelope.id.value), line)
    )

  private def first(path: Path, sql: String): String =
    connected(path)(connection =>
      Using.resource(connection.createStatement())(_.executeQuery(sql).getString(1))
    )

  private def storedLines(path: Path): List[String] =
    connected(path)(EventStoreFormat.eventLines(_)(_.toList))

  logs.foreach { log =>
    test(s"every event of $log is the same after the conversion, and its seq too"):
      val rows = rowsOf(linesOf(log))
      for
        path <- oldStore(rows)
        before <- IO.blocking(storedLines(path)).map(_.map(printed))
        (events, seqs) <- EventStore
          .open(path)
          .use(store =>
            (store.readAll, rows.traverse((_, id, _) => store.positionOf(EventId(id)))).tupled
          )
        after <- EventStore.readAllPayloads(path)
      yield
        assertEquals(after, before)
        assertEquals(events, before.map(decode[Event](_).fold(throw _, identity)))
        assertEquals(seqs, rows.map((seq, _, _) => Some(seq)))
        assertEquals(first(path, "PRAGMA user_version"), "3")
        assertEquals(first(path, "SELECT cursor FROM published_position"), "kept")
        assertEquals(
          first(path, "SELECT count(*) FROM sqlite_schema WHERE tbl_name = 'events'"),
          "0"
        )
  }

  test("a store that does not know its deletions learns them and keeps every event"):
    def deletion(id: String, entity: String): Event =
      Event.EntityDeleted(
        EventEnvelope(EventId(id), Instant.EPOCH, TxnId(id)),
        EntityName(entity),
        Ref("gone"),
        Version(1)
      )
    val created = Event.EntityCreated(
      EventEnvelope(EventId("created"), Instant.EPOCH, TxnId("created")),
      EntityName("task"),
      Ref("gone"),
      Map("name" -> Json.fromString("T")),
      Version(1)
    )
    val events = List(created, deletion("a", "task"), deletion("b", "memo"))
    def deletedTasks(store: EventStore): IO[List[(Long, Event)]] =
      store.writesToDeleted(EntityName("task"), 0L, 10)
    for
      path <- IO.blocking(Files.createTempDirectory("event-store-format-").resolve("app.db"))
      _ <- EventStore.open(path).use(_.append(events))
      _ <- IO.blocking(connected(path) { connection =>
        Using.resource(connection.createStatement()) { statement =>
          statement.execute("DELETE FROM event_keys WHERE kind = 5"): Unit
          statement.execute("PRAGMA user_version=2"): Unit
        }
      })
      printed <- IO.blocking(storedLines(path))
      (found, kept) <- EventStore
        .open(path)
        .use(store => (deletedTasks(store), store.readAll).tupled)
    yield
      assertEquals(printed.size, events.size)
      assertEquals(found, List(1L -> created))
      assertEquals(kept, events)
      assertEquals(first(path, "PRAGMA user_version"), "3")

  test("an event as deep as the old format took is converted on the stack of an app"):
    val event = Json.obj("id" -> Json.fromString("deep"), "data" -> nestedObjects(999))
    for
      path <- oldStore(List((1L, "deep", event.noSpaces)))
      _ <- IO.blocking(onAppStack(connected(path)(EventStoreFormat.prepare(_, path))))
      converted <- IO.blocking(storedLines(path))
    yield assertEquals(converted, List(event.noSpaces))

  test("a converted store takes new events after the old ones"):
    val rows = rowsOf(linesOf(logs.head))
    for
      path <- oldStore(rows.init)
      added = decode[Event](rows.last._3).fold(throw _, identity)
      range <- EventStore.open(path).use(_.append(List(added)))
    yield assertEquals(range, Some((rows.size.toLong, rows.size.toLong)))

  test("seqs without an event stay without one"):
    val rows = rowsOf(linesOf(logs.head)).filterNot((seq, _, _) => seq == 3L)
    for
      path <- oldStore(rows)
      page <- EventStore.open(path).use(_.readPage(0L, 4))
    yield assertEquals(page.map(_._1), List(1L, 2L, 4L, 5L))

  test("an event that cannot be stored stops the conversion and leaves the file as it was"):
    val rows = rowsOf(linesOf(logs.head)) :+ (1_000L, "broken", "{}")
    for
      path <- oldStore(rows)
      before <- IO.blocking(storedLines(path))
      opened <- EventStore.open(path).use_.attempt
    yield
      assertEquals(opened.left.map(_.getMessage), Left("event 1000 has no id"))
      assertEquals(storedLines(path), before)
      assertEquals(first(path, "PRAGMA user_version"), "1")

  test("a disk that fills up stops the conversion with that error and changes nothing"):
    val rows = List
      .fill(50)(linesOf(logs.head))
      .flatten
      .zipWithIndex
      .map((line, index) =>
        (
          index + 1L,
          s"id-$index",
          parse(line)
            .fold(throw _, identity)
            .deepMerge(
              Json.obj("id" -> Json.fromString(s"id-$index"))
            )
            .noSpaces
        )
      )
    for
      path <- oldStore(rows)
      before <- IO.blocking(storedLines(path))
      prepared <- IO
        .blocking(connected(path) { connection =>
          Using.resource(connection.createStatement()) { statement =>
            val pages = statement.executeQuery("PRAGMA page_count").getLong(1)
            statement.execute(s"PRAGMA max_page_count=${pages + 5}")
          }: Unit
          EventStoreFormat.prepare(connection, path)
        })
        .attempt
      after <- IO.blocking(storedLines(path))
      version <- IO.blocking(first(path, "PRAGMA user_version"))
      converted <- EventStore.readAllPayloads(path)
    yield
      assert(prepared.left.exists(_.getMessage.contains("SQLITE_FULL")), prepared)
      assertEquals(after, before)
      assertEquals(version, "1")
      assertEquals(converted, before)

  test("an old store with no events is converted"):
    oldStore(Nil).flatMap(EventStore.readAll(_)).assertEquals(Nil)

  test("a store of a newer release is refused"):
    for
      path <- oldStore(Nil)
      _ <- IO.blocking(
        connected(path)(connection =>
          Using.resource(connection.createStatement())(_.execute("PRAGMA user_version=4"))
        )
      )
      opened <- EventStore.open(path).use_.attempt
    yield assert(opened.left.exists(_.getMessage.contains("format version 4")), opened)
