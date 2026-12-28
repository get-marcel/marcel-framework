package marcel.runtime.db

import marcel.core.*

/** The app's own entities, whose rows are read from tables instead of memory. */
private[marcel] final class StoredEntities(tables: EntityTables, reads: TableReads):
  private val readers = tables.tables
    .filterNot(_.isSystem)
    .map(table => table.entity -> EntityTableReader(table, reads))

  /** `rows`, which the tables hold, read from there; with an entry for every stored entity. */
  def readFromTables(rows: RawDb): RawDb =
    rows ++ readers.map((entity, reader) => entity -> TableRows.of(reader))

  /** The rows of a commit, ready for [[EntityTableRepo.record]]. */
  def asCommitted(rows: RawDb): RawDb =
    readers.foldLeft(rows) { case (kept, (entity, _)) =>
      kept.get(entity) match
        case Some(stored: TableRows) if stored.isCommitted => kept
        case Some(changed: TableRows) => kept.updated(entity, changed.asCommitted)
        case Some(_) | None =>
          throw IllegalStateException(s"the rows of ${entity.value} do not come from its table")
    }
