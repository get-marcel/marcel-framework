package marcel.runtime.db

import marcel.core.*

import scala.collection.immutable.HashMap

/** The app's own entities, whose rows are read from tables instead of memory. */
private[marcel] final class StoredEntities(tables: EntityTables, reads: TableReads):
  private val (systemReaders, readers) = tables.tables
    .map(table => (table.isSystem, table.entity -> EntityTableReader(table, reads)))
    .partitionMap((isSystem, reader) => if isSystem then Left(reader) else Right(reader))

  /** What the tables hold, with an entry for every stored entity. It blocks to read the rows that
    * stay in memory.
    */
  def open(): RawDb =
    val inMemory =
      systemReaders.map((entity, reader) => entity -> HashMap.from(TableRows.of(reader)))
    reopen(inMemory.filter(_._2.nonEmpty).toMap)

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
