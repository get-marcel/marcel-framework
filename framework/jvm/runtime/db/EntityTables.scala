package marcel.runtime.db

import marcel.core.*
import marcel.evolution.Migration
import marcel.read.RowGrouping
import marcel.schema.SchemaHash

import java.util.Locale

/** One table per durable entity, for the rows that the code named by `stamp` computes. */
private[marcel] final case class EntityTables private (
    tables: List[EntityTable],
    stamp: Either[BuildFingerprint.Unavailable, EntityTables.Stamp]
):
  private val byEntity = tables.map(table => table.entity -> table).toMap

  def tableOf(entity: EntityName): Option[EntityTable] = byEntity.get(entity)

private[marcel] object EntityTables:
  /** Equal for code that computes the same rows from one log. Definitions of one name in one class
    * path count as equal, so a test that edits a migration must rename it, and one that edits an
    * invariant must open another database file.
    */
  final case class Stamp(text: String)

  def of(
      entities: List[EntityDef[?]],
      migrations: List[Migration[?]],
      groupings: List[RowGrouping[?]],
      build: Either[BuildFingerprint.Unavailable, BuildFingerprint]
  ): EntityTables =
    val stamp = build.map(fingerprint =>
      Stamp(
        List(
          s"build=${fingerprint.text}",
          s"schema=${SchemaHash.of(entities)}",
          s"migrations=${migrations.map(_.name).sorted.mkString(",")}",
          s"groupings=${groupings.map(_.entity.value).mkString(",")}"
        ).mkString(";")
      )
    )
    EntityTables(durable(entities).map(tableFor(_, groupings)), stamp)

  /** Names SQLite would take for the same table or column; it ignores letter case. */
  def nameClashes(
      entities: List[EntityDef[?]],
      groupings: List[RowGrouping[?]]
  ): List[String] =
    clashing(durable(entities).map(_.name.value)).map(names =>
      s"entities ${names.mkString(", ")} differ only in letter case"
    ) ++ durable(entities).flatMap(entity =>
      clashing(entity.fields.keys.toList.sorted).map(names =>
        s"${entity.name.value}: fields ${names.mkString(", ")} differ only in letter case"
      ) ++ tableFor(entity, groupings).reservedFields.map(field =>
        s"${entity.name.value}: field $field has the name of a column the framework adds"
      )
    )

  private def tableFor(entity: EntityDef[?], groupings: List[RowGrouping[?]]): EntityTable =
    EntityTable(entity, groupings.filter(_.entity == entity.name))

  // The log cannot rebuild an ephemeral entity, so it has no table.
  private def durable(entities: List[EntityDef[?]]): List[EntityDef[?]] =
    entities.filterNot(_.ephemeral)

  private def clashing(names: List[String]): List[List[String]] =
    names.distinct.groupBy(_.toLowerCase(Locale.ROOT)).values.filter(_.size > 1).toList
