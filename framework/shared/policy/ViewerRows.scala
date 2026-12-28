package marcel.policy

import cats.Eval
import marcel.core.{DbRows, EntityInstance, EntityName, RawDb, Ref}
import marcel.read.{EntityRows, IndexedRows}
import marcel.sync.AuthorizedViewer

/** The rows of `committed` that `viewer`, resolved there, may read. */
private[marcel] final case class ViewerRows[+A] private[policy] (
    committed: RawDb,
    viewer: AuthorizedViewer[A]
)(newRowCheck: () => ViewerRows.RowCheck):
  import ViewerRows.*

  def row(key: RowKey): Option[EntityInstance] = reading.row(key)

  def contains(key: RowKey): Boolean = row(key).isDefined

  /** Whatever the entity of the row with this id. */
  def containsId(id: Ref): Boolean =
    committed.keysIterator.exists(entity => contains(RowKey(entity, id)))

  /** The readable rows of `entity`, all in memory. */
  def of(entity: EntityName): Map[Ref, EntityInstance] =
    val isReadable = newRowCheck()
    rowsOf(entity).filter((_, row) => isReadable(entity, row))

  def refsOf(entity: EntityName): List[Ref] =
    val isReadable = newRowCheck()
    rowsOf(entity).iterator.collect { case (ref, row) if isReadable(entity, row) => ref }.toList

  def referencing(entity: EntityName, field: String, target: Ref): Map[Ref, EntityInstance] =
    val isReadable = newRowCheck()
    EntityRows
      .referencing(rowsOf(entity), field, Set(target))
      .filter((_, row) => isReadable(entity, row))
      .toMap

  /** The `count` newest readable rows of `entity`, newest first. */
  def newest(entity: EntityName, count: Int): List[(Ref, EntityInstance)] =
    val isReadable = newRowCheck()
    EntityRows
      .newestFirst(rowsOf(entity))
      .filter((_, row) => isReadable(entity, row))
      .take(count)
      .toList

  def settled: SettledRows[A] =
    val entities = committed.transform {
      case (entity, indexed: IndexedRows) =>
        val isReadable = newRowCheck()
        Eval.now(SettledIndexedRows(indexed, isReadable(entity, _)))
      case (entity, _) => Eval.later(of(entity))
    }
    SettledRows(RowsOnFirstRead(entities), viewer)

  def ofEntities(isWanted: EntityName => Boolean): DbRows =
    committed.keysIterator
      .filter(isWanted)
      .map(entity => entity -> of(entity))
      .filter((_, rows) => rows.nonEmpty)
      .toMap

  /** For the reads of one thread that come together. */
  private[policy] def reading: Reading = Reading(committed, newRowCheck())

  private def rowsOf(entity: EntityName): Map[Ref, EntityInstance] =
    committed.getOrElse(entity, Map.empty)

private[policy] object ViewerRows:
  /** Whether a row may be read. It holds what it read for earlier rows, so drop it soon. */
  type RowCheck = (EntityName, EntityInstance) => Boolean

  final class Reading(committed: RawDb, val isReadable: RowCheck):
    def row(key: RowKey): Option[EntityInstance] =
      committed.get(key.entity).flatMap(_.get(key.ref)).filter(isReadable(key.entity, _))
