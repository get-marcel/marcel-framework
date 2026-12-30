package marcel.runtime.db

/** A table of whole records, as the log gives them, for rows that no [[EntityTable]] can hold. */
private[marcel] final class WholeRecords private (val name: String):
  val createTable: String =
    s"CREATE TABLE $name (entity TEXT NOT NULL, ref TEXT NOT NULL, " +
      "instance TEXT NOT NULL, PRIMARY KEY (entity, ref)) WITHOUT ROWID"

  val selectAll: String = s"SELECT entity, ref, instance FROM $name"

  val upsert: String = s"INSERT OR REPLACE INTO $name (entity, ref, instance) VALUES (?, ?, ?)"

  val delete: String = s"DELETE FROM $name WHERE entity = ? AND ref = ?"

private[marcel] object WholeRecords:
  /** The records that the current code cannot read. */
  val Undecoded = WholeRecords("undecoded_rows")

  /** The records of removed entities, and of `@ephemeral` ones that the log holds events of. */
  val WithoutTable = WholeRecords("rows_without_table")

  val all: List[WholeRecords] = List(Undecoded, WithoutTable)
