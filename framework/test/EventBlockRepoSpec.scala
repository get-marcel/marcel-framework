package marcel.test

import marcel.core.{ClientReqId, EntityName, EventId, Ref, RefTo, TxnId}
import marcel.entity.MarcelEntity
import marcel.evolution.MigrationRecord
import marcel.runtime.db.{EventBlockRepo, EventKey, StoredEvent}

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

import java.nio.file.Files
import java.sql.{Connection, DriverManager}
import java.util.UUID
import scala.util.{Try, Using}

class EventBlockRepoSpec extends FunSuite:

  private def withConnection[A](test: Connection => A): A =
    val path = Files.createTempFile("event-block-repo-", ".db")
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:$path")) { connection =>
      EventBlockRepo.createTables(connection)
      test(connection)
    }

  private def withLog[A](test: EventBlockRepo => A): A =
    withConnection(connection => Using.resource(EventBlockRepo(connection))(test))

  private def event(id: String, txn: String = "txn", ref: String = "ref"): Json =
    Json.obj(
      "kind" -> "entity.created".asJson,
      "id" -> id.asJson,
      "txn" -> txn.asJson,
      "entity" -> "task".asJson,
      "ref" -> ref.asJson
    )

  private def withFields(id: String, fields: (String, String)*): Json =
    Json.fromFields((("id" -> id) +: fields).map((name, value) => name -> value.asJson))

  private def all(log: EventBlockRepo): List[StoredEvent] = log.after(0L)(_.toList)

  private def seqs(events: IterableOnce[StoredEvent]): List[Long] =
    events.iterator.map(_.seq).toList

  private def found(log: EventBlockRepo, key: EventKey): List[Long] = log.having(key)(seqs(_))

  private def record(ref: String): EventKey = EventKey.Record(Ref(ref))

  private def transaction(id: String): EventKey = EventKey.Transaction(TxnId(id))

  private def execute(connection: Connection, sql: String): Unit =
    Using.resource(connection.createStatement())(_.executeUpdate(sql): Unit)

  private def count(connection: Connection, table: String): Int =
    Using.resource(connection.createStatement())(
      _.executeQuery(s"SELECT count(*) FROM $table").getInt(1)
    )

  private val long = (1 to 300).toList.map(index => event(s"long-$index", ref = s"r$index"))

  test("events added together share blocks up to the limit, and the next batch starts a new one"):
    withConnection { connection =>
      Using.resource(EventBlockRepo(connection)) { log =>
        val next = List(event("a", "t1"), event("b", "t1"), event("c", "t2"))
        val events = long ++ next
        log.append(long)
        assertEquals(count(connection, "event_blocks"), 10)
        log.append(next)
        assertEquals(count(connection, "event_blocks"), 11)
        assertEquals(all(log), events.zipWithIndex.map((e, index) => StoredEvent(index + 1L, e)))
        assertEquals(log.lastSeq, 303L)
      }
    }

  test("reads start and end inside a block, in both directions"):
    withLog { log =>
      log.append(long)
      assertEquals(seqs(log.after(100L)(_.take(3).toList)), List(101L, 102L, 103L))
      assertEquals(seqs(log.after(300L)(_.toList)), Nil)
      assertEquals(seqs(log.backFrom(130L)(_.take(3).toList)), List(130L, 129L, 128L))
      assertEquals(seqs(log.backFrom(1_000L)(_.take(1).toList)), List(300L))
      assertEquals(seqs(log.backFrom(0L)(_.toList)), Nil)
    }

  test("a key finds the events that have it, and no other one of their blocks"):
    withLog { log =>
      val (id, txn, ref) = (UUID.randomUUID, UUID.randomUUID, UUID.randomUUID)
      log.append(event("a", "t1", "r1") :: event(id.toString, txn.toString, ref.toString) :: long)
      log.append(List(event("b", "t2", "r1")))
      assertEquals(found(log, record("r1")), List(1L, 3L, 303L))
      assertEquals(found(log, transaction(txn.toString)), List(2L))
      assertEquals(found(log, record(ref.toString)), List(2L))
      assertEquals(found(log, record("none")), Nil)
      assertEquals(log.seqOf(EventId(id.toString)), Some(2L))
      assertEquals(log.seqOf(EventId("none")), None)
    }

  test("a key lookup after a seq finds only later events, also inside a block"):
    withLog { log =>
      log.append(event("a", "t1", "r") :: event("b", "t1", "r") :: long)
      log.append(List(event("c", "t2", "r")))
      assertEquals(log.having(record("r"), 1L)(seqs(_)), List(2L, 303L))
      assertEquals(log.having(record("r"), 303L)(seqs(_)), Nil)
    }

  test("the deletion key of an entity finds what deleted its records"):
    def deleted(id: String, entity: String) =
      withFields(id, "kind" -> "entity.deleted", "entity" -> entity, "ref" -> id)
    withLog { log =>
      log.append(List(event("a"), deleted("b", "task"), deleted("c", "memo"), deleted("d", "task")))
      assertEquals(found(log, EventKey.Deletion(EntityName("task"))), List(2L, 4L))
    }

  test("several ids and keys find each event once, in log order"):
    withLog { log =>
      log.append(event("a", "t1", "r1") :: long)
      log.append(List(event("b", "t2", "r2"), event("c", "t3", "r1")))
      assertEquals(
        log.havingAny(
          ids = List("c", "long-1", "none").map(EventId(_)),
          keys = List(record("r1"), transaction("t2"), transaction("none"))
        )(seqs(_)),
        List(1L, 2L, 302L, 303L)
      )
      assertEquals(log.havingAny(Nil, Nil)(seqs(_)), Nil)
    }

  test("the same text as another kind of key finds other events"):
    withLog { log =>
      log.append(
        List(
          event("a", txn = "x", ref = "r"),
          event("b", txn = "t", ref = "x"),
          withFields("c", "kind" -> "command.invoked", "clientReqId" -> "x"),
          withFields("d", "kind" -> "job.requested", "trackedJobId" -> "x"),
          withFields("e", "kind" -> "job.succeeded", "trackedJobId" -> "x"),
          withFields("f", "kind" -> "user.scopes.granted", "userId" -> "x")
        )
      )
      assertEquals(found(log, transaction("x")), List(1L))
      assertEquals(found(log, record("x")), List(2L, 6L))
      assertEquals(found(log, EventKey.ClientRequest(ClientReqId("x"))), List(3L))
      assertEquals(found(log, EventKey.RequestedJob(RefTo("x"))), List(4L))
      assertEquals(found(log, EventKey.Migration(TxnId("x"))), Nil)
    }

  test("client requests are read in pages, each once and as the file holds it"):
    withLog { log =>
      val uuid = "0198a0a0-0000-7000-8000-0000000000ff"
      val ids = List(uuid, "b", "", uuid.toUpperCase, "a\u0000b", "a", "\u00e9", "a\ud800", "b")
      ids.zipWithIndex.foreach((id, index) =>
        log.append(
          List(
            withFields(s"e$index", "kind" -> "command.invoked", "txn" -> "t", "clientReqId" -> id)
          )
        )
      )
      def pagesAfter(previous: Option[ClientReqId], limit: Int): List[ClientReqId] =
        val page = log.clientRequestsAfter(previous, limit)
        page ++ page.lastOption.toList.flatMap(last => pagesAfter(Some(last), limit))
      val stored =
        List("", uuid.toUpperCase, "a", "a\u0000b", "a?", "b", "\u00e9", uuid).map(ClientReqId(_))
      assertEquals(log.clientRequestsAfter(None, 100), stored)
      assertEquals(pagesAfter(None, 1), stored)
      assertEquals(pagesAfter(None, 3), stored)
    }

  test("the migration key of a transaction finds its migration record alone"):
    withLog { log =>
      val marker = event("marker", "t1").deepMerge(
        Json.obj("entity" -> MarcelEntity.of[MigrationRecord].name.asJson)
      )
      log.append(long.map(_.deepMerge(Json.obj("txn" -> "t1".asJson))) :+ marker)
      assertEquals(found(log, EventKey.Migration(TxnId("t1"))), List(301L))
    }

  test("keys that differ only in half of a surrogate pair find the same events"):
    withLog { log =>
      log.append(List(event("a", "t\ud800", "t\ud801"), event("b", "t\ud801")))
      assertEquals(found(log, transaction("t\ud802")), List(1L, 2L))
      assertEquals(found(log, record("t\ud802")), List(1L))
    }

  test("a lookup reads no block after the last event it is asked for"):
    withConnection { connection =>
      Using.resource(EventBlockRepo(connection)) { log =>
        (1 to 3).foreach(index => log.append(List(event(s"e$index"))))
        execute(connection, "UPDATE event_blocks SET body = x'00' WHERE last_seq = 2")
        assertEquals(log.having(record("ref"))(events => seqs(events.take(1).toList)), List(1L))
      }
    }

  test("a damaged block is named by its last seq"):
    def readAfter(damage: String): Either[Throwable, List[StoredEvent]] =
      withConnection { connection =>
        Using.resource(EventBlockRepo(connection))(_.append(long.take(40)))
        execute(connection, damage)
        Try(Using.resource(EventBlockRepo(connection))(all)).toEither
      }
    List(
      "UPDATE event_blocks SET body = x'FFFF' WHERE last_seq = 40" -> 40,
      "UPDATE event_blocks SET body = substr(body, 1, 20) WHERE last_seq = 40" -> 40,
      "DELETE FROM event_names" -> 32
    ).foreach { (damage, last) =>
      val error = readAfter(damage).left.map(_.getMessage)
      assert(error.left.exists(_.contains(s"ends at seq $last is damaged")), s"$damage: $error")
    }

  test("names that UTF-8 cannot hold, and names of arguments, stay out of the names table"):
    withConnection { connection =>
      def invoked(id: String, args: (String, Json)*): Json =
        Json.obj("id" -> id.asJson, "args" -> Json.obj(args*), "data" -> Json.obj(args*))
      Using.resource(EventBlockRepo(connection)) { log =>
        log.append(List(invoked("a", "\ud800" -> 1.asJson)))
        log.append(List(invoked("b", "\ud801" -> 1.asJson)))
        log.append(List(Json.obj("id" -> "c".asJson, "args" -> Json.obj("sent" -> 1.asJson))))
        assertEquals(count(connection, "event_names"), 3)
        assertEquals(
          all(log).map(_.json.hcursor.downField("args").keys.toList.flatten),
          List(List("?"), List("?"), List("sent"))
        )
      }
    }

  test("an append waits for another connection that writes"):
    val path = Files.createTempFile("event-block-repo-", ".db")
    def connect() =
      val connection = DriverManager.getConnection(s"jdbc:sqlite:$path")
      execute(connection, "PRAGMA journal_mode=WAL")
      execute(connection, "PRAGMA busy_timeout=5000")
      connection
    Using.Manager { use =>
      val (holding, writing) = (use(connect()), use(connect()))
      EventBlockRepo.createTables(holding)
      val log = use(EventBlockRepo(writing))
      log.append(long)
      writing.setAutoCommit(false)
      List[() => Unit](() => log.append(List(event("a"))), () => log.truncateAfter(10L)).foreach {
        write =>
          execute(holding, "BEGIN IMMEDIATE")
          val release = Thread.ofPlatform().start { () =>
            Thread.sleep(300)
            execute(
              holding,
              "INSERT INTO event_names SELECT max(number) + 1, seq FROM event_names, " +
                "(SELECT count(*) AS seq FROM event_names)"
            )
            execute(holding, "COMMIT")
          }
          write()
          log.commit()
          release.join()
      }
      assertEquals(seqs(all(log)), (1L to 10L).toList)
    }.get

  test("truncation inside a block keeps what comes before, and its keys"):
    // Each event has its own record, and the events of a block share a transaction.
    def keys(events: Int): Int =
      events + (events + EventBlockRepo.MaxEventsPerBlock - 1) / EventBlockRepo.MaxEventsPerBlock
    withConnection { connection =>
      Using.resource(EventBlockRepo(connection)) { log =>
        log.append(long)
        log.truncateAfter(200L)
        assertEquals(all(log).map(_.json), long.take(200))
        assertEquals(count(connection, "event_keys"), keys(200))
        assertEquals(found(log, record("r200")), List(200L))
        assertEquals(found(log, record("r201")), Nil)
        assertEquals(log.seqOf(EventId("long-201")), None)
        log.append(long.drop(200))
        assertEquals(all(log).map(_.json), long)
        assertEquals(count(connection, "event_keys"), keys(200) + 100 + 4)
        log.truncateAfter(0L)
        assertEquals(all(log), Nil)
        List("event_blocks", "event_ids", "event_keys").foreach(table =>
          assertEquals(count(connection, table), 0, table)
        )
      }
    }

  test("a rolled back batch leaves no names behind in memory"):
    withConnection { connection =>
      connection.setAutoCommit(false)
      Using.resource(EventBlockRepo(connection)) { log =>
        val other = Json.obj("other" -> 1.asJson, "id" -> "x".asJson)
        log.append(List(other))
        log.rollback()
        log.append(List(event("a")))
        log.commit()
        assertEquals(Using.resource(EventBlockRepo(connection))(all).map(_.json), List(event("a")))
      }
    }

  test("an open log reads names that another connection added"):
    val path = Files.createTempFile("event-block-repo-", ".db")
    def connect() = DriverManager.getConnection(s"jdbc:sqlite:$path")
    Using.Manager { use =>
      val (writing, reading) = (use(connect()), use(connect()))
      EventBlockRepo.createTables(writing)
      val (writer, reader) = (use(EventBlockRepo(writing)), use(EventBlockRepo(reading)))
      assertEquals(all(reader), Nil)
      writer.append(List(event("a")))
      assertEquals(all(reader).map(_.json), List(event("a")))
      reader.append(List(Json.obj("id" -> "b".asJson, "new" -> 1.asJson)))
      writer.append(List(Json.obj("id" -> "c".asJson, "newer" -> 1.asJson)))
      assertEquals(seqs(all(reader)), List(1L, 2L, 3L))
      assertEquals(all(writer), all(reader))
    }.get

  test("lookups go through indexes, without a sort"):
    def isSlow(step: String) = step.startsWith("SCAN") || step.contains("TEMP B-TREE")
    withConnection { connection =>
      EventBlockRepo.LookupSqls.foreach { sql =>
        Using.resource(connection.prepareStatement(s"EXPLAIN QUERY PLAN $sql")) { statement =>
          val rows = statement.executeQuery()
          val plan =
            List.unfold(rows)(rest => Option.when(rest.next())(rest.getString("detail") -> rest))
          assert(plan.nonEmpty && !plan.exists(isSlow), plan)
        }
      }
    }
