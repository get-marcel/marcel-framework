package marcel.runtime.db

import marcel.core.*
import marcel.read.EntityRows

/** The entities whose rows are read from their tables instead of being held in memory: the app's
  * own.
  */
private[marcel] final class StoredEntities(tables: EntityTables, reads: TableReads):
  private val readers = tables.tables
    .filterNot(_.isSystem)
    .map(table => table.entity -> EntityTableReader(table, reads))

  /** `rows`, which the tables hold, without the copy in memory and what was computed from it. */
  def readFromTables(rows: RawDb): RawDb =
    EntityRows.forgetRowsInMemory()
    readers.foldLeft(rows) { case (kept, (entity, reader)) =>
      if kept.contains(entity) then kept.updated(entity, TableRows.stored(reader)) else kept
    }

  /** The rows of a commit about to be published, ready for [[EntityTableRepo.record]]. */
  def committed(rows: RawDb): RawDb =
    readers.foldLeft(rows) { case (kept, (entity, reader)) =>
      kept.get(entity) match
        case None => kept
        case Some(stored: TableRows) if stored.isCommitted => kept
        case Some(changed: TableRows) => kept.updated(entity, changed.committed)
        case Some(first) => kept.updated(entity, TableRows.first(reader, first))
    }
