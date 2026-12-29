package marcel.test

import marcel.codec.Codecs.given
import marcel.core.{EntityDef, EntityName, Event}
import marcel.evolution.MigrationRegistry
import marcel.read.StoredScalar
import marcel.runtime.{ReplayedLog, Runtime}
import marcel.runtime.db.*
import marcel.runtime.store.{DatabaseFile, EventStore}

import cats.effect.{IO, Resource}
import fs2.Stream
import io.circe.parser.decode

import java.lang.Double.doubleToLongBits
import java.nio.file.{Files, Path}
import java.sql.Connection
import scala.io.{Codec, Source}
import scala.util.Using

/** What the framework stores for the events of `row-samples.ndjson`. An app upgrades without
  * computing its tables again while this stays the same (`docs/adr/0008-framework-rows.md`).
  */
object RowSamples:
  val entities: List[EntityDef[?]] = Runtime.systemEntities ++ SampleSchema.entities

  val tables: EntityTables = EntityTables.of(
    entities,
    SampleSchema.migrations,
    SampleSchema.invariants,
    Left(BuildFingerprint.Unavailable.ClassesNotOnClassPath)
  )

  val events: List[Event] =
    Using.resource(Source.fromResource("row-samples.ndjson")(using Codec.UTF8))(
      _.getLines().toList.map(decode[Event](_).fold(throw _, identity))
    )

  /** One digest for each entity, of its tables, their indexes and its rows. */
  def digests(contents: Map[EntityName, List[String]]): Map[EntityName, Digest[Digest.Rows]] =
    contents.map((entity, parts) => entity -> Digest.of[Digest.Rows](parts*))

  def contents: IO[Map[EntityName, List[String]]] =
    temporaryFile.flatMap(EventStore.open).use { store =>
      for
        _ <- store.replaceAfter(0L, Stream.emits(events))
        _ <- ReplayedLog.intoTables(
          Runtime.entityDefsByName(entities),
          MigrationRegistry.fromMigrations(SampleSchema.migrations),
          store,
          store.entityTables(tables),
          StoredEntities(tables, store.tableReads)
        )
        contents <- IO.blocking(store.tableReads.read(contentsIn))
      yield contents
    }

  private val temporaryFile: Resource[IO, Path] =
    Resource
      .make(IO.blocking(Files.createTempDirectory("row-samples-")))(directory =>
        IO.blocking(Files.delete(directory))
      )
      .flatMap(directory => DatabaseFile.scratch(directory.resolve("samples"), "db"))

  private val otherTables = Set("events", "published_position", "event_count_at_analysis")
  private val sharedTables = List("rows_without_table", UndecodedRows.Name)

  private def ownTables(entity: EntityName): List[String] =
    List(EntityTable.nameOf(entity), s"${KeyTable.NamePrefix}${entity.value}")

  private def contentsIn(connection: Connection): Map[EntityName, List[String]] =
    val schemas = select(
      connection,
      "SELECT tbl_name, sql FROM sqlite_schema WHERE sql NOTNULL ORDER BY name"
    ).collect { case List(Some(StoredScalar.Text(table)), Some(StoredScalar.Text(sql))) =>
      table -> sql
    }.groupMap(_._1)(_._2)
    val sampled = entities.map(_.name).flatMap(ownTables) ++ sharedTables ++ otherTables
    val unknown = schemas.keySet.filterNot(_.startsWith("sqlite_")) -- sampled
    if unknown.nonEmpty then
      throw IllegalStateException(s"no sample covers the tables ${unknown.mkString(", ")}")
    entities
      .map(_.name)
      .map { entity =>
        val own = ownTables(entity).flatMap(table =>
          schemas.get(table).toList.flatMap { schema =>
            schema ++ select(
              connection,
              s"SELECT * FROM ${EntityTable.quoted(table)} ORDER BY 1, 2"
            ).map(textOf)
          }
        )
        val shared = sharedTables.flatMap { table =>
          schemas(table) ++
            select(connection, s"SELECT * FROM $table WHERE entity = ? ORDER BY ref", entity.value)
              .map(textOf)
        }
        entity -> (own ++ shared)
      }
      .toMap

  private def select(
      connection: Connection,
      sql: String,
      parameters: String*
  ): List[List[Option[StoredScalar]]] =
    Using.resource(connection.prepareStatement(sql)) { statement =>
      parameters.zipWithIndex.foreach((value, index) => statement.setString(index + 1, value))
      Using.resource(statement.executeQuery()) { rows =>
        val columnCount = rows.getMetaData.getColumnCount
        Iterator
          .continually(rows)
          .takeWhile(_.next())
          .map(RowQuery.values(_, 1, columnCount).toList)
          .toList
      }
    }

  private def textOf(row: List[Option[StoredScalar]]): String =
    row.map(_.fold("null")(textOf)).mkString("\n")

  // Not the decimal text of a real, which the JVM decides.
  def textOf(value: StoredScalar): String = value match
    case StoredScalar.Text(text) => s"text ${text.length} $text"
    case StoredScalar.Integer(integer) => s"integer $integer"
    case StoredScalar.Real(real) => s"real ${doubleToLongBits(real)}"
