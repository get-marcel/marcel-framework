package marcel.runtime.db

import marcel.core.*

/** The durable entities, whose rows are read from tables instead of memory. */
private[marcel] final class StoredEntities(tables: EntityTables, reads: TableReads):
  private val readers = tables.tables.map(table => table.entity -> EntityTableReader(table, reads))

  /** What the tables hold, with an entry for every stored entity. */
  def open(): RawDb = reopen(Map.empty)

  /** `rows`, once the tables hold them, without the changes they kept in memory. */
  def reopen(rows: RawDb): RawDb =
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
