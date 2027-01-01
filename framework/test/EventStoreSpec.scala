package marcel.test

import java.time.Instant

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import marcel.core.*
import marcel.policy.RowKey
import marcel.runtime.*
import marcel.runtime.store.EventStore
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.nio.file.Path
import java.sql.DriverManager
import scala.concurrent.duration.*
import scala.util.Using

class EventStoreSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  test("operator event query owns filter precedence, defaults, and caps") {
    assertEquals(
      Runtime.OperatorEventLogQuery.from(Some(999), Some(20), None, None, None),
      Runtime.OperatorEventLogQuery(500, Runtime.OperatorEventFilter.Tail(Some(20)))
    )
    assertEquals(
      Runtime.OperatorEventLogQuery.from(None, None, Some("txn-1"), None, None),
      Runtime.OperatorEventLogQuery(2000, Runtime.OperatorEventFilter.Transaction("txn-1"))
    )
    assertEquals(
      Runtime.OperatorEventLogQuery.from(
        Some(9000),
        Some(20),
        Some("txn-1"),
        Some("Task"),
        Some("task-1")
      ),
      Runtime.OperatorEventLogQuery(5000, Runtime.OperatorEventFilter.Transaction("txn-1"))
    )
    assertEquals(
      Runtime.OperatorEventLogQuery.from(None, Some(20), None, Some("Task"), Some("task-1")),
      Runtime.OperatorEventLogQuery(
        2000,
        Runtime.OperatorEventFilter.EntityInstance("Task", "task-1")
      )
    )
    assertEquals(
      Runtime.OperatorEventLogQuery.from(Some(0), Some(20), None, Some("Task"), None),
      Runtime.OperatorEventLogQuery(2000, Runtime.OperatorEventFilter.NoMatches)
    )
  }

  /** `createTempFile` leaves an empty 0-byte file — SQLite treats that as a fresh database. */
  private def freshPath: IO[Path] =
    IO(JFiles.createTempFile("event-store-spec-", ".db"))

  private def freshDir: IO[Path] =
    IO(JFiles.createTempDirectory("event-store-spec-dir-"))

  private def eventEnvelope(id: String): EventEnvelope =
    EventEnvelope(id = EventId(id), t = Instant.EPOCH, txn = TxnId("txn"), causation = None)

  private def created(ref: String): Event =
    Event.EntityCreated(
      eventEnvelope(ref),
      EntityName("user"),
      Ref(ref),
      Map("name" -> Json.fromString(ref)),
      Version(1)
    )

  // Round trip

  test("append + readAll: 1 event round trip") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a")))
      events <- EventStore.readAll(p)
    yield assertEquals(events, List(created("a")))
  }

  test("append + readAll: batch round trip preserves order") {
    val events = List(created("a"), created("b"), created("c"))
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(events)
      back <- EventStore.readAll(p)
    yield assertEquals(back, events)
  }

  test("multiple appends across store opens accumulate in commit order") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a")))
      _ <- EventStore.appendTo(p)(List(created("b"), created("c")))
      back <- EventStore.readAll(p)
    yield assertEquals(back.map(_.envelope.id.value), List("a", "b", "c"))
  }

  test("append within one open store, read through the same store") {
    for
      p <- freshPath
      back <- EventStore.open(p).use { store =>
        store.append(List(created("a"))) *>
          store.append(List(created("b"))) *>
          store.readAll
      }
    yield assertEquals(back.map(_.envelope.id.value), List("a", "b"))
  }

  test("writesToDeleted reads what was written to the rows deleted last after a position") {
    def deleted(ref: String, entity: String = "user"): Event =
      Event.EntityDeleted(eventEnvelope(s"$entity-$ref"), EntityName(entity), Ref(ref), Version(1))
    val renamed = Event.FieldUpdated(
      eventEnvelope("renamed"),
      EntityName("user"),
      Ref("b"),
      Map("name" -> Json.fromString("B")),
      Version(1)
    )
    def writes(
        store: EventStore,
        afterSeq: Long,
        limit: Int = 10
    ): IO[List[(Long, String)]] =
      store
        .writesToDeleted(EntityName("user"), afterSeq, limit)
        .map(_.map((seq, event) => seq -> event.envelope.id.value).sorted)
    for
      p <- freshPath
      rows <- EventStore.open(p).use { store =>
        for
          _ <- store.append(
            List(created("a"), created("b"), renamed, created("kept"), deleted("a"))
          )
          _ <- store.append(List(deleted("b"), deleted("x", "memo")))
          all <- writes(store, 0)
          later <- writes(store, 5)
          last <- writes(store, 0, limit = 1)
          none <- writes(store, 7)
        yield (all, later, last, none)
      }
      plan <- IO.blocking {
        Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$p")) { connection =>
          val answer = connection
            .createStatement()
            .executeQuery(s"EXPLAIN QUERY PLAN ${EventStore.WritesToDeletedSql}")
          Iterator.continually(answer).takeWhile(_.next()).map(_.getString("detail")).toList
        }
      }
    yield
      val ofB = List(2L -> "b", 3L -> "renamed")
      assertEquals(rows, ((1L -> "a") :: ofB, ofB, ofB, Nil))
      assert(plan.exists(_.contains("idx_events_deleted_entity")), plan)
      assert(plan.exists(_.contains("idx_events_entity_ref")), plan)
  }

  test("rowWrites reads one row's events of a range, and transactionsOf what commands wrote") {
    val task = EntityName("user")
    def invoked(id: String): Event =
      val envelope = eventEnvelope(id).copy(txn = TxnId(s"txn-$id"))
      Event.CommandInvoked(envelope, CommandName("save"), Map.empty, None, ClientReqId(id))
    val renamed = Event.FieldUpdated(
      eventEnvelope("renamed"),
      task,
      Ref("a"),
      Map("name" -> Json.fromString("A")),
      Version(1)
    )
    for
      p <- freshPath
      reads <- EventStore.open(p).use { store =>
        def writes(afterSeq: Long, lastSeq: Long): IO[List[String]] =
          store
            .rowWrites(RowKey(task, Ref("a")), afterSeq, lastSeq)
            .map(_.map(_.envelope.id.value))
        for
          _ <- store.append(List(created("a"), created("b"), invoked("mine"), renamed))
          _ <- store.append(List(invoked("theirs")))
          all <- writes(0, Long.MaxValue)
          earlier <- writes(0, 3)
          later <- writes(1, Long.MaxValue)
          none <- writes(4, Long.MaxValue)
          transactions <- store.transactionsOf(List("mine", "unknown").map(ClientReqId(_)))
        yield (List(all, earlier, later, none), transactions)
      }
      plan <- IO.blocking {
        Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$p")) { connection =>
          val answer = connection
            .createStatement()
            .executeQuery(s"EXPLAIN QUERY PLAN ${EventStore.TransactionsSql}")
          Iterator.continually(answer).takeWhile(_.next()).map(_.getString("detail")).toList
        }
      }
    yield
      val (writes, transactions) = reads
      assertEquals(
        writes,
        List(List("a", "renamed"), List("a"), List("renamed"), Nil)
      )
      assertEquals(transactions, Set(TxnId("txn-mine")))
      assert(plan.exists(_.startsWith("SEARCH events USING INDEX")), plan)
  }

  test("readAll on a path with no database yet returns empty") {
    for
      dir <- freshDir
      events <- EventStore.readAll(dir.resolve("nope.db"))
    yield assertEquals(events, Nil)
  }

  test("open creates missing parent directories") {
    for
      dir <- freshDir
      target = dir.resolve("nested/deeper/app.db")
      _ <- EventStore.appendTo(target)(List(created("x")))
      back <- EventStore.readAll(target)
    yield assertEquals(back, List(created("x")))
  }

  test("append of an empty batch is a no-op") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(Nil)
      back <- EventStore.readAll(p)
    yield assertEquals(back, Nil)
  }

  // seq range (append → (firstSeq, lastSeq) via RETURNING seq)

  test(
    "append returns the batch's contiguous seq range; ranges are gap-free and monotonic across batches"
  ) {
    for
      p <- freshPath
      ranges <- EventStore.open(p).use { store =>
        for
          r1 <- store.append(List(created("a"), created("b"), created("c"))) // 1..3
          r2 <- store.append(List(created("d"))) // 4..4
          r3 <- store.append(List(created("e"), created("f"))) // 5..6
        yield (r1, r2, r3)
      }
    yield
      assertEquals(ranges._1, Some((1L, 3L)))
      assertEquals(ranges._2, Some((4L, 4L)))
      assertEquals(ranges._3, Some((5L, 6L)))
  }

  test("append of an empty batch returns None (nothing to ship)") {
    for
      p <- freshPath
      r <- EventStore.open(p).use(_.append(Nil))
    yield assertEquals(r, None)
  }

  test(
    "a rolled-back (duplicate-id) batch consumes no seq — the next batch is contiguous from the prior commit"
  ) {
    for
      p <- freshPath
      result <- EventStore.open(p).use { store =>
        for
          r1 <- store.append(List(created("a"), created("b"))) // 1..2
          failed <- store.append(List(created("c"), created("a"))).attempt // dup 'a' → rollback
          r2 <- store.append(List(created("d"))) // must be 3..3, not 5
        yield (r1, failed.isLeft, r2)
      }
    yield
      assertEquals(result._1, Some((1L, 2L)))
      assert(result._2, "a batch with a duplicate id must fail")
      assertEquals(result._3, Some((3L, 3L)), "a rolled-back batch consumes no seq")
  }

  // replaceAfter (rebuild the local cache from the S3 tail)

  test(
    "replaceAfter the start discards the stale local-only tail and re-seeds from the given events"
  ) {
    for
      p <- freshPath
      back <- EventStore.open(p).use { store =>
        store.append(List(created("stale-1"), created("stale-2"))) *> // a crashed box's local tail
          store.replaceAfter(
            0L,
            Stream(created("s3-a"), created("s3-b"), created("s3-c"))
          ) *>
          store.readAll
      }
    yield assertEquals(back.map(_.envelope.id.value), List("s3-a", "s3-b", "s3-c"))
  }

  test(
    "replaceAfter the start re-seeds seq from 1 so the next live append continues the global seq"
  ) {
    for
      p <- freshPath
      result <- EventStore.open(p).use { store =>
        for
          _ <- store.append(List(created("old-1"), created("old-2"), created("old-3"))) // seq 1..3
          _ <- store.replaceAfter(0L, Stream(created("t1"), created("t2")))
          next <- store.append(List(created("live"))) // must be seq 3, not 6
        yield next
      }
    yield assertEquals(
      result,
      Some((3L, 3L)),
      "append after materialize continues from tail.size+1"
    )
  }

  test(
    "replaceAfter the start with an empty tail clears the store (fresh-box materialize of an empty app)"
  ) {
    for
      p <- freshPath
      back <- EventStore.open(p).use { store =>
        store.append(List(created("a"))) *> store.replaceAfter(0L, Stream.empty) *> store.readAll
      }
    yield assertEquals(back, Nil)
  }

  test("replaceAfter keeps the events up to its seq, and the next append continues from the end") {
    for
      p <- freshPath
      (appended, contents) <- EventStore.open(p).use { store =>
        for
          _ <- store.append(
            List(created("a"), created("b"), created("stale-1"), created("stale-2"))
          )
          _ <- store.replaceAfter(2L, Stream(created("c")))
          appended <- store.append(List(created("live")))
          contents <- store.readAll
        yield (appended, contents)
      }
    yield
      assertEquals(appended, Some((4L, 4L)))
      assertEquals(contents, List("a", "b", "c", "live").map(created))
  }

  test("a failed replaceAfter leaves nothing for the next append to commit") {
    val failing =
      Stream(created("s3-a")) ++ Stream.raiseError[IO](RuntimeException("S3 is down"))
    for
      p <- freshPath
      (failure, appended, contents) <- EventStore.open(p).use { store =>
        for
          _ <- store.append(List(created("old-1"), created("old-2")))
          failure <- store.replaceAfter(0L, failing).attempt
          appended <- store.append(List(created("live")))
          contents <- store.readAll
        yield (failure, appended, contents)
      }
    yield
      assertEquals(failure.left.map(_.getMessage), Left("S3 is down"))
      assertEquals(appended, Some((3L, 3L)))
      assertEquals(contents, List(created("old-1"), created("old-2"), created("live")))
  }

  test("a canceled replaceAfter leaves nothing for the next append to commit") {
    for
      p <- freshPath
      (appended, contents) <- EventStore.open(p).use { store =>
        for
          _ <- store.append(List(created("old-1"), created("old-2")))
          isInserted <- Deferred[IO, Unit]
          replacing <- store
            .replaceAfter(
              0L,
              Stream(created("s3-a")) ++ Stream.exec(isInserted.complete(()) *> IO.never)
            )
            .start
          _ <- isInserted.get *> replacing.cancel
          appended <- store.append(List(created("live")))
          contents <- store.readAll
        yield (appended, contents)
      }
    yield
      assertEquals(appended, Some((3L, 3L)))
      assertEquals(contents, List(created("old-1"), created("old-2"), created("live")))
  }

  test("foldAll visits every event once, in commit order, across pages") {
    val events = List.tabulate(2 * EventStore.ReplayPageSize + 1)(index => created(s"e-$index"))
    for
      p <- freshPath
      (empty, folded) <- EventStore.open(p).use { store =>
        def refs = store.foldAll(List.empty[Event])((seen, event) => event :: seen).map(_.reverse)
        (refs, store.append(events) *> refs).tupled
      }
    yield
      assertEquals(empty, Nil)
      assertEquals(folded, events)
  }

  test("foldRange visits the events of its range alone, and fails when the log ends before it") {
    val size = 2 * EventStore.ReplayPageSize
    val events = List.tabulate(size)(index => created(s"e-$index"))
    for
      p <- freshPath
      (inside, none, beyond) <- EventStore.open(p).use { store =>
        def range(afterSeq: Long, lastSeq: Long) =
          store
            .foldRange(afterSeq, lastSeq, List.empty[Event])((seen, event) => event :: seen)
            .map(_.reverse)
        store.append(events) *>
          (range(1L, size - 1L), range(5L, 5L), range(1L, size + 1L).attempt).tupled
      }
    yield
      assertEquals(inside, events.slice(1, size - 1))
      assertEquals(none, Nil)
      assert(beyond.left.exists(_.isInstanceOf[IllegalStateException]), beyond)
  }

  // Atomicity & integrity

  test("a batch with a duplicate id inside is rejected atomically — zero rows persisted") {
    for
      p <- freshPath
      attempt <- EventStore.appendTo(p)(List(created("a"), created("b"), created("a"))).attempt
      back <- EventStore.readAll(p)
    yield
      assert(attempt.isLeft, "duplicate id inside a batch must fail the append")
      assertEquals(back, Nil)
  }

  test("an id that duplicates an already-persisted event is rejected; prior data intact") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a")))
      attempt <- EventStore.appendTo(p)(List(created("b"), created("a"))).attempt
      back <- EventStore.readAll(p)
    yield
      assert(attempt.isLeft, "duplicate id across batches must fail the append")
      assertEquals(back, List(created("a")))
  }

  test("readAllPayloads exposes the exact persisted JSON") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a")))
      payloads <- EventStore.readAllPayloads(p)
    yield
      assertEquals(payloads.size, 1)
      val parsed = io.circe.parser.parse(payloads.head)
      assert(parsed.isRight, s"payload must be valid JSON: ${payloads.head}")
      val cursor = parsed.toOption.get.hcursor
      assertEquals(cursor.get[String]("kind").toOption, Some("entity.created"))
      assertEquals(cursor.downField("ref").as[String].toOption, Some("a"))
  }

  // eventsSince

  test("eventsSince: empty cursor → None (boot cursor, caller falls back to snapshot)") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a")))
      since <- EventStore.open(p).use(_.eventsSince(EventId("")))
    yield assertEquals(since, None)
  }

  test("eventsSince: unknown cursor → None (recreated app / foreign cursor)") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a")))
      since <- EventStore.open(p).use(_.eventsSince(EventId("never-written")))
    yield assertEquals(since, None)
  }

  test("eventsSince: mid cursor → exactly the strict tail, in order") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a"), created("b"), created("c")))
      since <- EventStore.open(p).use(_.eventsSince(EventId("a")))
    yield assertEquals(since.map(_.map(_.envelope.id.value)), Some(List("b", "c")))
  }

  test("eventsSince: cursor at the last event → Some(Nil), not a snapshot fallback") {
    for
      p <- freshPath
      _ <- EventStore.appendTo(p)(List(created("a"), created("b")))
      since <- EventStore.open(p).use(_.eventsSince(EventId("b")))
    yield assertEquals(since, Some(Nil))
  }

  test("eventsSince through a live store sees events appended after open") {
    for
      p <- freshPath
      since <- EventStore.open(p).use { store =>
        store.append(List(created("a"))) *>
          store.append(List(created("b"))) *>
          store.eventsSince(EventId("a"))
      }
    yield assertEquals(since.map(_.map(_.envelope.id.value)), Some(List("b")))
  }

  test("operator page is bounded, newest first, and clamped to the durable cursor") {
    for
      p <- freshPath
      page <- EventStore.open(p).use { store =>
        store.append(List(created("a"), created("b"), created("c"))) *>
          store.readAdminPage(
            EventId("b"),
            Runtime.OperatorEventLogQuery(1, Runtime.OperatorEventFilter.Tail(None))
          )
      }
    yield assertEquals(
      page.map { case (seq, event) => seq -> event.envelope.id.value },
      List(2L -> "b")
    )
  }

  test("operator entity history is oldest first and matches entity plus ref") {
    for
      p <- freshPath
      page <- EventStore.open(p).use { store =>
        store.append(List(created("a"), created("b"), created("c"))) *>
          store.readAdminPage(
            EventId("c"),
            Runtime.OperatorEventLogQuery(
              10,
              Runtime.OperatorEventFilter.EntityInstance("user", "b")
            )
          )
      }
    yield assertEquals(
      page.map { case (seq, event) => seq -> event.envelope.id.value },
      List(2L -> "b")
    )
  }

  // Concurrent reader (WAL)

  test("a second store can read while another holds the db open (WAL reader concurrency)") {
    for
      p <- freshPath
      back <- EventStore.open(p).use { store =>
        store.append(List(created("a"))) *> EventStore.readAll(p)
      }
    yield assertEquals(back, List(created("a")))
  }
