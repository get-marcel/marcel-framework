package marcel.runtime.db

import marcel.core.EntityName

/** The table of the records that the current code cannot read, whole as the log gives them. A
  * migration can still repair one while the app boots, and boot fails if any is left, so a running
  * app has none.
  */
private[marcel] object UndecodedRows:
  val Name = "undecoded_rows"

  val createTable: String =
    s"CREATE TABLE $Name (entity TEXT NOT NULL, ref TEXT NOT NULL, " +
      "instance TEXT NOT NULL, PRIMARY KEY (entity, ref)) WITHOUT ROWID"

  /** The SQL of the record of a row of `entity`; NULL when the columns of the row hold it. `ref` is
    * the row's ref column, with the name of its table.
    */
  def recordOf(entity: EntityName, ref: String): String =
    s"CASE WHEN ${EntityTable.UndecodedColumn} = 1 THEN (SELECT instance FROM $Name " +
      s"WHERE entity = ${literal(entity)} AND ref = $ref) END"

  private def literal(entity: EntityName): String = s"'${entity.value.replace("'", "''")}'"
