package marcel.policy

import marcel.core.{DbRows, EntityInstance, EntityName, RawDb, Ref}
import marcel.read.IndexedRows
import marcel.sync.AuthorizedViewer

/** The rows of `committed` that `viewer`, resolved there, may read. */
private[marcel] final case class ViewerRows[+A] private[policy] (
    committed: RawDb,
    viewer: AuthorizedViewer[A]
)(isReadable: (EntityName, EntityInstance) => Boolean):
  def row(key: RowKey): Option[EntityInstance] =
    committed.get(key.entity).flatMap(_.get(key.ref)).filter(isReadable(key.entity, _))

  def contains(key: RowKey): Boolean = row(key).isDefined

  /** Whatever the entity of the row with this id. */
  def containsId(id: Ref): Boolean =
    committed.keysIterator.exists(entity => contains(RowKey(entity, id)))

  def matching(
      entity: EntityName,
      isWanted: EntityInstance => Boolean
  ): Map[Ref, EntityInstance] =
    committed
      .getOrElse(entity, Map.empty)
      .filter((_, row) => isWanted(row) && isReadable(entity, row))

  def referencing(entity: EntityName, field: String, target: Ref): Map[Ref, EntityInstance] =
    committed.getOrElse(entity, Map.empty) match
      case indexed: IndexedRows =>
        indexed.referencing(field, target).filter((_, row) => isReadable(entity, row)).toMap
      case _ => matching(entity, _.get(field).flatMap(_.asString).contains(target.value))

  /** The first `count` readable rows of `entity`, ordered by `sortKey`. */
  def first[K](entity: EntityName, count: Int)(sortKey: (Ref, EntityInstance) => K)(using
      Ordering[K]
  ): List[(Ref, EntityInstance)] =
    // Decoding a key costs more than comparing two, so decode one per row.
    committed
      .getOrElse(entity, Map.empty)
      .toList
      .map((ref, row) => (sortKey(ref, row), ref, row))
      .sortBy((key, _, _) => key)
      .iterator
      .collect { case (_, ref, row) if isReadable(entity, row) => ref -> row }
      .take(count)
      .toList

  def ofEntities(isWanted: EntityName => Boolean): DbRows =
    committed.keysIterator
      .filter(isWanted)
      .map(entity => entity -> matching(entity, _ => true))
      .filter((_, rows) => rows.nonEmpty)
      .toMap
