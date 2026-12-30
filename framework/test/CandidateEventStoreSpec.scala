package marcel.test

import marcel.core.*
import marcel.read.CommittedState
import marcel.rules.InvariantSet
import marcel.runtime.PromotionFailure
import marcel.runtime.db.{EntityTables, StoredEntities}
import marcel.runtime.store.{CandidateEventStore, EventStore}

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}

class CandidateEventStoreSpec extends CatsEffectSuite:
  private val note =
    EntityDef[Json](EntityName("note"), Map("text" -> FieldDef.Str(required = true)))
  private val tables =
    EntityTables.of(List(note), Nil, InvariantSet.empty, Right(TestBuild("test")))

  private def rowsOf(texts: String*): RawDb =
    Map(note.name -> texts.map(text => Ref(text) -> rowOf(text)).toMap)

  private def rowOf(text: String): EntityInstance =
    Map(
      "text" -> text.asJson,
      EntityRecord.CreatedAtField -> 0.asJson,
      EntityRecord.UpdatedAtField -> 0.asJson
    )

  private def storedTexts(path: Path): IO[RawDb] =
    EventStore.open(path).use { store =>
      IO.blocking(
        rowsInMemory(StoredEntities(tables, store.tableReads).reopen(rowsOf("old")))
      )
    }

  test("rows stay readable after a promotion that failed, and it can be repeated"):
    val rows = rowsOf("old")
    for
      directory <- IO.blocking(Files.createTempDirectory("candidate-"))
      path = directory.resolve("app.db")
      // The move deletes this file first, and cannot delete a directory with files.
      obstacle = directory.resolve("app.db-wal")
      _ <- CandidateEventStore.open(path).use { candidate =>
        val repo = candidate.store.entityTables(tables)
        val entities = StoredEntities(tables, candidate.store.tableReads)
        for
          _ <- fillTables(repo, CommittedState(rows, EventId("0"), None))
          stored = entities.reopen(rows)
          _ <- IO.blocking(Files.createDirectories(obstacle.resolve("file")))
          failed <- candidate.replaceCanonical
          afterFailure <- IO.blocking(rowsInMemory(stored))
          _ <- IO.blocking {
            Files.delete(obstacle.resolve("file"))
            Files.delete(obstacle)
          }
          promoted <- candidate.replaceCanonical
          afterPromotion <- IO.blocking(rowsInMemory(stored))
          next = entities.asCommitted(
            stored.updated(note.name, stored(note.name) ++ rowsOf("new")(note.name))
          )
          _ <- repo.record(Commit(Nil, stored, next, EventId("0"), EventId("1")))
        yield
          failed match
            case Left(PromotionFailure.NotWritten(_)) => ()
            case other => fail(s"the first promotion ended $other")
          assertEquals(promoted, Right(()))
          assertEquals((afterFailure, afterPromotion), (rows, rows))
      }
      written <- storedTexts(path)
    yield assertEquals(written, rowsOf("old", "new"))
