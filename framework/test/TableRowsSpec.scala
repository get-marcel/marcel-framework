package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.DependencyPath
import marcel.read.*
import marcel.runtime.db.*
import marcel.runtime.store.EventStore

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.Files
import java.time.Instant
import scala.util.Random

class TableRowsSpec extends CatsEffectSuite:
  import TableRowsSpec.*

  private val note = MarcelEntity.of[Note]
  private val tables = EntityTables.of(marcel.entity.Schema.entitiesOf[Schema], Nil, None)

  private def rowOf(ref: Ref, text: String, email: Option[String], parent: Option[String]) =
    ref -> Map(
      "id" -> ref.value.asJson,
      "createdAt" -> text.length.asJson,
      "updatedAt" -> 0.asJson,
      "text" -> text.asJson,
      "email" -> email.asJson,
      "parentId" -> parent.asJson,
      "kept" -> Json.obj("unknown" -> 1.5.asJson)
    )

  private def randomRow(random: Random): (Ref, EntityInstance) =
    rowOf(
      Ref(s"note-${random.nextInt(8)}é"),
      s"text-${random.nextInt(3)}",
      Option.when(random.nextBoolean())(s" Person${random.nextInt(4)}@example.com"),
      Option.when(random.nextBoolean())(s"note-${random.nextInt(3)}é")
    )

  /** What the tables, the runtime and earlier readers hold after some changes. */
  private final case class World(
      current: RawDb,
      pending: Vector[Commit],
      cursor: Int,
      seen: List[(Map[Ref, EntityInstance], Map[Ref, EntityInstance])],
      expected: Map[Ref, EntityInstance]
  )

  private def assertReadsAs(rows: Map[Ref, EntityInstance], expected: Map[Ref, EntityInstance]) =
    val refs = (0 until 8).map(index => Ref(s"note-${index}é"))
    assertEquals(rows.iterator.toMap, expected)
    assertEquals(rows.iterator.size, expected.size)
    assertEquals(rows.size, expected.size)
    assertEquals(rows.keySet, expected.keySet)
    assertEquals(refs.map(rows.get), refs.map(expected.get))
    val stored: RawDb = Map(note.name -> rows)
    val inMemory: RawDb = Map(note.name -> expected)
    def answers(db: RawDb) =
      val view = TypedDb.detached[Schema](db).notes
      (
        view.all,
        view.count,
        view.where(_.text == "text-1"),
        view.where(_.email.isEmpty),
        view.referencing(_.parentId, RefTo[Note]("note-1é"))
      )
    assertEquals(answers(stored), answers(inMemory))
    def pointingAtNote1(before: Map[Ref, EntityInstance]) =
      DependencyPath.matchingRefs[Note](
        Set(Ref("note-1é")),
        before,
        before.removed(refs.head),
        note.decoder,
        Some("parentId"),
        _.parentId.map(_.toRef)
      )
    assertEquals(pointingAtNote1(rows), pointingAtNote1(expected))
    expected.values.foreach { row =>
      val created = Event.EntityCreated(
        EventEnvelope(EventId("new"), Instant.EPOCH, TxnId("new"), None),
        note.name,
        Ref("new"),
        row.updated("email", row("email").asString.map(_.toUpperCase).asJson),
        Version(1)
      )
      def checked(db: RawDb) =
        Uniqueness.validate(Map(note.name -> note), db, List(created)).isRight
      assertEquals(checked(stored), checked(inMemory))
    }

  private def step(
      world: World,
      entities: StoredEntities,
      repo: EntityTableRepo,
      random: Random
  ): IO[World] =
    if world.pending.nonEmpty && random.nextInt(3) == 0 then
      repo.record(world.pending.head).as(world.copy(pending = world.pending.tail))
    else
      IO {
        val before = world.current.getOrElse(note.name, Map.empty)
        val (after, expected) =
          (0 to random.nextInt(3)).foldLeft((before, world.expected)) { case ((rows, plain), _) =>
            val (ref, row) = randomRow(random)
            if random.nextInt(4) == 0 then (rows.removed(ref), plain.removed(ref))
            else (rows.updated(ref, row), plain.updated(ref, row))
          }
        val state = entities.committed(world.current.updated(note.name, after))
        val next = world.cursor + 1
        val commit = Commit(
          Nil,
          world.current,
          state,
          EventId(world.cursor.toString),
          EventId(next.toString)
        )
        World(
          state,
          world.pending :+ commit,
          next,
          (state(note.name) -> expected) :: (after -> expected) :: world.seen,
          expected
        )
      }

  (1 to 6).foreach { seed =>
    test(s"every version reads as it did when it was made, whatever the table holds: $seed"):
      val random = Random(seed)
      EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
        val repo = store.entityTables(tables)
        val entities = StoredEntities(tables, store.tableReads)
        val start = World(Map.empty, Vector.empty, 0, Nil, Map.empty)
        repo.catchUp(CommittedState(Map.empty, EventId("0"), None)) *>
          (1 to 40).toList
            .foldLeftM(start) { (world, _) =>
              step(world, entities, repo, random)
                .flatTap(next => IO(random.shuffle(next.seen).take(3).foreach(assertReadsAs(_, _))))
            }
            .map(_.seen.foreach(assertReadsAs(_, _)))
      }
  }

  test("a version stays the same for readers that run while the table moves on"):
    EventStore.open(Files.createTempFile("table-rows-", ".db")).use { store =>
      val repo = store.entityTables(tables)
      val entities = StoredEntities(tables, store.tableReads)
      val rows = (0 until 1_200).map(i => rowOf(Ref(f"note-$i%04d"), "first", None, None)).toMap
      val first: RawDb = Map(note.name -> rows)
      def rewritten(db: RawDb, text: String): RawDb =
        entities.committed(
          db.updated(
            note.name,
            (0 until 1_200 by 7).foldLeft(db(note.name)) { (current, i) =>
              val ref = Ref(f"note-$i%04d")
              current + rowOf(ref, text, None, None)
            }
          )
        )
      for
        _ <- repo.catchUp(CommittedState(first, EventId("0"), None))
        stored = entities.readFromTables(first)
        writes = (1 to 30).toList.foldLeftM(stored) { (db, i) =>
          val next = rewritten(db, s"text-$i")
          repo
            .record(Commit(Nil, db, next, EventId((i - 1).toString), EventId(i.toString)))
            .as(next)
        }
        reads = IO
          .blocking {
            assertEquals(stored(note.name).iterator.toMap, rows)
            assertEquals(
              TypedDb.detached[Schema](stored).notes.where(_.text == "first").size,
              1_200
            )
            (0 until 1_200 by 7).foreach { i =>
              val ref = Ref(f"note-$i%04d")
              assertEquals(stored(note.name).get(ref), rows.get(ref))
            }
          }
          .replicateA_(8)
        last <- (writes, reads, reads, reads).parMapN((last, _, _, _) => last)
      yield assertEquals(TypedDb.detached[Schema](last).notes.where(_.text == "text-30").size, 172)
    }

object TableRowsSpec:
  @uniqueKeysNormalized("email")
  final case class Note(
      id: RefTo[Note],
      createdAt: Instant,
      updatedAt: Instant,
      text: String,
      email: Option[String],
      parentId: Option[RefTo[Note]]
  ) extends Entity[Note] derives MarcelCodec, MarcelEntity:
    def replies(using db: TypedDb[Schema]): List[Note] =
      db.notes.where(_.parentId.contains(this.id))
    def parent(using db: TypedDb[Schema]): Option[Note] = parentId.flatMap(_.resolve)

  final case class Schema(notes: Note)
