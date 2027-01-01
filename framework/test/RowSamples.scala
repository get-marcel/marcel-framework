package marcel.test

import marcel.codec.Codecs.given
import marcel.core.{EntityDef, EntityName, Event}
import marcel.evolution.MigrationRegistry
import marcel.read.StoredScalar
import marcel.runtime.{ReplayedLog, Runtime}
import marcel.runtime.ReplayedLog.{RebuildReason, Start}
import marcel.runtime.db.*
import marcel.runtime.db.EntityTableRepo.Unusable
import marcel.runtime.db.StoredSamples.SampleDigests
import marcel.runtime.store.{DatabaseFile, EventStore}

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.parser.decode

import java.lang.Double.doubleToLongBits
import java.nio.file.{Files, Path}
import java.sql.Connection
import scala.io.{Codec, Source}
import scala.util.Using

/** What the framework stores for the events of `row-samples.ndjson`. */
object RowSamples:
  val entities: List[EntityDef[?]] = Runtime.systemEntities ++ SampleSchema.entities

  val tables: EntityTables = EntityTables.of(
    entities,
    SampleSchema.migrations,
    SampleSchema.invariants,
    Right(TestBuild("samples"))
  )

  val events: List[Event] =
    Using.resource(Source.fromResource("row-samples.ndjson")(using Codec.UTF8))(
      _.getLines().toList.map(decode[Event](_).fold(throw _, identity))
    )

  /** One digest for each entity, of its tables, their indexes and its rows. */
  def digests(contents: Map[EntityName, List[String]]): Map[EntityName, Digest[Digest.Rows]] =
    contents.map((entity, parts) => entity -> Digest.of[Digest.Rows](parts*))

  /** The samples of `digests`, each with the first digest it has in `before`, if any. */
  def updated(
      before: Map[EntityName, SampleDigests],
      digests: Map[EntityName, Digest[Digest.Rows]]
  ): Map[EntityName, SampleDigests] =
    digests.map((entity, current) =>
      entity -> SampleDigests(before.get(entity).fold(current)(_.first), current)
    )

  /** What the tables hold once they followed the log one event at a time, each over stored rows. */
  def contents: IO[Map[EntityName, List[String]]] =
    temporaryFile.flatMap(EventStore.open).use { store =>
      events.traverse_(follow(store, _)) *>
        IO.blocking(store.tableReads.read(contentsIn))
    }

  private def follow(store: EventStore, event: Event): IO[Unit] =
    for
      _ <- store.append(List(event))
      replayed <- ReplayedLog.intoTables(
        Runtime.entityDefsByName(entities),
        MigrationRegistry.fromMigrations(SampleSchema.migrations),
        store,
        store.entityTables(tables),
        StoredEntities(tables, store.tableReads)
      )
      _ <- replayed.start match
        case Start.AtLogStart(RebuildReason.Unusable(Unusable.Missing)) | Start.AtTables(_) =>
          IO.unit
        case other => IO.raiseError(IllegalStateException(s"the tables did not go on: $other"))
    yield ()

  private val temporaryFile: Resource[IO, Path] =
    Resource
      .make(IO.blocking(Files.createTempDirectory("row-samples-")))(directory =>
        IO.blocking(Files.delete(directory))
      )
      .flatMap(directory => DatabaseFile.scratch(directory.resolve("samples"), "db"))

  private val otherTables = Set(
    "event_blocks",
    "event_ids",
    "event_keys",
    "event_names",
    "published_position",
    "event_count_at_analysis"
  )
  private val sharedTables = WholeRecords.all.map(_.name)

  private final case class SampledTable(name: String, rowOrder: String)

  private def ownTables(entity: EntityName): List[SampledTable] =
    tables
      .tableOf(entity)
      .toList
      .flatMap(table =>
        SampledTable(table.name, EntityTable.quoted(table.refColumn)) ::
          table.keys.map(keys => SampledTable(keys.name, "ref, key")).toList
      )

  private def contentsIn(connection: Connection): Map[EntityName, List[String]] =
    val schemas = select(
      connection,
      "SELECT tbl_name, sql FROM sqlite_schema WHERE sql NOTNULL ORDER BY name"
    ).collect { case List(Some(StoredScalar.Text(table)), Some(StoredScalar.Text(sql))) =>
      table -> sql
    }.groupMap(_._1)(_._2)
    val sampled = entities.map(_.name).flatMap(ownTables).map(_.name) ++ sharedTables ++ otherTables
    val unknown = schemas.keySet.filterNot(_.startsWith("sqlite_")) -- sampled
    if unknown.nonEmpty then
      throw IllegalStateException(s"no sample covers the tables ${unknown.mkString(", ")}")
    entities
      .map(_.name)
      .map { entity =>
        val own = ownTables(entity).flatMap(table =>
          schemas(table.name) ++ select(
            connection,
            s"SELECT * FROM ${EntityTable.quoted(table.name)} ORDER BY ${table.rowOrder}"
          ).map(textOf)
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
