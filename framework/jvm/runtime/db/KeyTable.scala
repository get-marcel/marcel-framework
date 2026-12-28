package marcel.runtime.db

import marcel.core.{EntityInstance, EntityName}
import marcel.read.RowLookup

import io.circe.syntax.*

/** The table beside the one of `lookup.entity` with one row for each key of each of its rows. */
private[marcel] final class KeyTable(val lookup: RowLookup[?]):
  import KeyTable.*

  val entity: EntityName = lookup.entity
  val name: String = s"$NamePrefix${entity.value}"
  private val quotedName = EntityTable.quoted(name)

  val createTable: String =
    s"CREATE TABLE $quotedName (ref TEXT NOT NULL, key TEXT NOT NULL, " +
      "PRIMARY KEY (ref, key)) WITHOUT ROWID"

  val createIndex: String =
    s"CREATE INDEX IF NOT EXISTS ${EntityTable.quoted(s"$name.key")} ON $quotedName (key, ref)"

  /** Takes the key twice: as given, and [[AnyKey]]. */
  val selectRefs: String = s"SELECT ref FROM $quotedName WHERE key IN (?, ?)"

  /** Both take the ref and then the [[keysText]]. */
  val deleteOthers: String =
    s"DELETE FROM $quotedName WHERE ref = ? AND key NOT IN (SELECT value FROM json_each(?))"
  val insertMissing: String =
    s"INSERT OR IGNORE INTO $quotedName (ref, key) SELECT ?, value FROM json_each(?)"

  val selectAll: String = s"SELECT ref, key FROM $quotedName"

  val analyze: String = s"ANALYZE $quotedName"

  /** The keys of `row` as a JSON array; `row` is None once it is gone. */
  def keysText(row: Option[EntityInstance]): String =
    row.fold(Set.empty[String])(keysOf).toList.asJson.noSpaces

  def keysOf(row: EntityInstance): Set[String] = lookup.textsOf(row).getOrElse(Set(AnyKey))

private[marcel] object KeyTable:
  val NamePrefix = "keys_"

  /** Stands for every key, for a row that does not tell its own. A lookup's texts are arrays. */
  val AnyKey = ""
