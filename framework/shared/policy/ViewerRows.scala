package marcel.policy

import marcel.core.{DbRows, EntityInstance, EntityName, RawDb, Ref}

/** The rows of one committed state that one viewer may read. Every read runs the read rules on the
  * rows it looks at, and none of the verdicts are kept.
  */
private[marcel] final class ViewerRows private[policy] (
    rows: RawDb,
    isReadable: (EntityName, EntityInstance) => Boolean
):
  def row(key: RowKey): Option[EntityInstance] =
    rows.get(key.entity).flatMap(_.get(key.ref)).filter(isReadable(key.entity, _))

  def contains(key: RowKey): Boolean = row(key).isDefined

  /** Whether the viewer may read a row with this id, whatever its entity. */
  def containsId(id: Ref): Boolean =
    rows.keysIterator.exists(entity => contains(RowKey(entity, id)))

  /** The readable rows of `entity` that `isWanted` accepts; rules run only on those. */
  def matching(
      entity: EntityName,
      isWanted: EntityInstance => Boolean
  ): Map[Ref, EntityInstance] =
    rows
      .getOrElse(entity, Map.empty)
      .filter((_, row) => isWanted(row) && isReadable(entity, row))

  /** The first `count` readable rows of `entity` in `order`; rules stop at the last one. */
  def first(entity: EntityName, count: Int)(using
      order: Ordering[(Ref, EntityInstance)]
  ): List[(Ref, EntityInstance)] =
    rows
      .getOrElse(entity, Map.empty)
      .toList
      .sorted
      .iterator
      .filter((_, row) => isReadable(entity, row))
      .take(count)
      .toList

  /** Every readable row of the entities `isWanted` accepts. */
  def ofEntities(isWanted: EntityName => Boolean): DbRows =
    rows.keysIterator
      .filter(isWanted)
      .map(entity => entity -> matching(entity, _ => true))
      .filter((_, readable) => readable.nonEmpty)
      .toMap
