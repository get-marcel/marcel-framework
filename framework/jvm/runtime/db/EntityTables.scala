package marcel.runtime.db

import marcel.core.*

import java.util.Locale

/** One table per durable entity, for the rows that `build` computes from the log. */
private[marcel] final case class EntityTables private (
    tables: List[EntityTable],
    build: Either[BuildFingerprint.Unavailable, BuildFingerprint]
):
  private val byEntity = tables.map(table => table.entity -> table).toMap

  def tableOf(entity: EntityName): Option[EntityTable] = byEntity.get(entity)

private[marcel] object EntityTables:
  def of(
      entities: List[EntityDef[?]],
      build: Either[BuildFingerprint.Unavailable, BuildFingerprint]
  ): EntityTables =
    EntityTables(durable(entities).map(EntityTable(_)), build)

  /** Names SQLite would take for the same table or column; it ignores letter case. */
  def nameClashes(entities: List[EntityDef[?]]): List[String] =
    clashing(durable(entities).map(_.name.value)).map(names =>
      s"entities ${names.mkString(", ")} differ only in letter case"
    ) ++ durable(entities).flatMap(entity =>
      clashing(entity.fields.keys.toList.sorted).map(names =>
        s"${entity.name.value}: fields ${names.mkString(", ")} differ only in letter case"
      ) ++ EntityTable(entity).reservedFields.map(field =>
        s"${entity.name.value}: field $field has the name of a column the framework adds"
      )
    )

  // The log cannot rebuild an ephemeral entity, so it has no table.
  private def durable(entities: List[EntityDef[?]]): List[EntityDef[?]] =
    entities.filterNot(_.ephemeral)

  private def clashing(names: List[String]): List[List[String]] =
    names.distinct.groupBy(_.toLowerCase(Locale.ROOT)).values.filter(_.size > 1).toList
