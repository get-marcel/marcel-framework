package marcel.test

import marcel.core.EventId
import marcel.runtime.db.{EventBlockRepo, StoredEvent}

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

import java.nio.file.Files
import java.sql.{Connection, DriverManager}
import java.util.UUID
import scala.util.Using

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

  private def all(log: EventBlockRepo): List[StoredEvent] = log.after(0L)(_.toList)

  private def seqs(events: Iterable[StoredEvent]): List[Long] = events.map(_.seq).toList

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

  test("keys and ids find their blocks, also when they are UUIDs"):
    withLog { log =>
      val (id, txn, ref) = (UUID.randomUUID, UUID.randomUUID, UUID.randomUUID)
      log.append(List(event("a", "t1", "r1")))
      log.append(List(event(id.toString, txn.toString, ref.toString)))
      List(txn, ref).foreach(key => assertEquals(seqs(log.near(List(key.toString))), List(2L)))
      assertEquals(seqs(log.near(Nil, ids = List(id.toString))), List(2L))
      assertEquals(seqs(log.near(List("t1", "r1", ref.toString), ids = List("a"))), List(1L, 2L))
      assertEquals(log.near(List("none"), ids = List("none")), Vector.empty)
      assertEquals(log.seqOf(EventId(id.toString)), Some(2L))
      assertEquals(log.seqOf(EventId("none")), None)
    }

  test("truncation inside a block keeps what comes before, and its keys"):
    withConnection { connection =>
      Using.resource(EventBlockRepo(connection)) { log =>
        log.append(long)
        log.truncateAfter(200L)
        assertEquals(all(log).map(_.json), long.take(200))
        assertEquals(seqs(log.near(List("r200"))), (193L to 200L).toList)
        assertEquals(log.near(List("r201")), Vector.empty)
        assertEquals(log.seqOf(EventId("long-201")), None)
        log.append(long.drop(200))
        assertEquals(all(log).map(_.json), long)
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

  test("lookups go through indexes"):
    withConnection { connection =>
      List(EventBlockRepo.BlocksOfKeySql, EventBlockRepo.BlockOfIdSql).foreach { sql =>
        Using.resource(connection.prepareStatement(s"EXPLAIN QUERY PLAN $sql")) { statement =>
          val rows = statement.executeQuery()
          val plan =
            List.unfold(rows)(rest => Option.when(rest.next())(rest.getString("detail") -> rest))
          assert(plan.nonEmpty && !plan.exists(_.startsWith("SCAN")), plan)
        }
      }
    }
