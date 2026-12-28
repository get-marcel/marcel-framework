package marcel.test

import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.db.{BuildFingerprint, EntityTables, StoredEntities}
import marcel.runtime.store.EventStore
import marcel.test.TableRowsSpec.{Note, Schema}

import cats.effect.IO
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.Files

class SettledIndexedRowsSpec extends CatsEffectSuite:
  private val note = MarcelEntity.of[Note]
  private val tables =
    EntityTables.of(List(note), Nil, Nil, Right(BuildFingerprint("settled")))

  private final class NotesWithoutSecrets extends ReadPolicy[Schema]:
    type AuthContext = Unit
    @volatile var isEverythingHidden = false
    @volatile var checks: Int = 0
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Unit = ()
    val rules: ReadRules[Schema, Unit] = ReadRules.unsafePartial(
      ReadRuleEntry.of[Schema, Unit, Note](
        ReadPredicate.auth[Schema, Unit, Note] { (note, _) =>
          checks += 1
          !isEverythingHidden && note.text != "secret"
        }
      )
    )

  private def refOf(number: Int): Ref = Ref(f"note-$number%02d")

  private val rows: Map[Ref, EntityInstance] = (0 until 40).map { i =>
    refOf(i) -> Map(
      "id" -> refOf(i).value.asJson,
      "createdAt" -> i.asJson,
      "updatedAt" -> i.asJson,
      EntityRecord.CreatedAtField -> i.asJson,
      "text" -> (if i % 2 == 0 then "secret" else "open").asJson,
      "email" -> s"$i@example.com".asJson,
      "parentId" -> refOf(i % 4).value.asJson
    )
  }.toMap

  private def withStoredNotes(use: (NotesWithoutSecrets, SettledRows[Unit]) => Unit): IO[Unit] =
    EventStore.open(Files.createTempFile("settled-rows-", ".db")).use { store =>
      val state: RawDb = Map(note.name -> rows)
      fillTables(store.entityTables(tables), CommittedState(state, EventId("0"), None)) *>
        IO.blocking {
          val policy = NotesWithoutSecrets()
          val stored = StoredEntities(tables, store.tableReads).reopen(state)
          val definitions = Map[EntityName, EntityDef[?]](note.name -> note)
          use(policy, policy.viewerRows(None, TypedDb.detached(stored), definitions).settled)
        }
    }

  test("settled rows of a table answer every read as the readable rows in memory do"):
    val readable: RawDb = Map(note.name -> rows.filter((_, row) => row("text") == "open".asJson))
    def answers(db: RawDb) =
      val notes = TypedDb.detached[Schema](db).notes
      (
        List(1, 2, 90).map(number => notes.findByRef(refOf(number))),
        notes.where(_.email.contains("3@example.com")),
        notes.referencingByField("parentId", refOf(1)),
        notes.referencingByField("parentId", refOf(2)),
        notes.latest(5),
        EntityRows
          .candidates(db(note.name), note.uniqueness.head, List("5@example.com".asJson))
          .count((_, row) => row("email") == "5@example.com".asJson)
      )
    def wholeAnswers(db: RawDb) =
      val notes = TypedDb.detached[Schema](db).notes
      val stored = db(note.name)
      (notes.all, notes.count, stored.size, stored.isEmpty, stored.toMap, stored.removed(refOf(1)))
    withStoredNotes { (_, settled) =>
      assertEquals(answers(settled.readable), answers(readable))
      assertEquals(wholeAnswers(settled.readable), wholeAnswers(readable))
      assertEquals(answers(settled.readable), answers(readable))
    }

  test("a read through an index checks only the rows it finds, and each row keeps its verdict"):
    withStoredNotes { (policy, settled) =>
      val notes = TypedDb.detached[Schema](settled.readable).notes
      def seen = List(1, 2).map(number => notes.findByRef(refOf(number)).isDefined)
      assertEquals(seen, List(true, false))
      assertEquals(notes.latest(3).rowsOrEmpty.size, 3)
      assertEquals(policy.checks, 7)
      policy.isEverythingHidden = true
      assertEquals(seen, List(true, false))
      assertEquals(policy.checks, 7)
      // The rows not yet checked are hidden by now.
      assertEquals(notes.all.map(_.id.toRef), List(1, 35, 37, 39).map(refOf))
      assertEquals(policy.checks, 40)
      assertEquals(seen, List(true, false))
      assertEquals(notes.latest(3).rowsOrEmpty.size, 3)
      assertEquals(policy.checks, 40)
    }
