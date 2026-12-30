package marcel.runtime.db

import marcel.core.*
import marcel.entity.Uniqueness
import marcel.read.{ColumnForm, RowGrouping, RowLookup, StoredField, StoredScalar}
import marcel.write.EntityTimestamps

import io.circe.numbers.BiggerDecimal
import io.circe.parser.decode
import io.circe.{Json, JsonNumber}

import java.sql.ResultSet
import java.time.Instant
import java.util.Locale

/** The table of one entity: a column per field in its [[ColumnForm]], and one per unique key. A
  * record that does not decode is in [[WholeRecords.Undecoded]].
  */
private[marcel] final class EntityTable(
    definition: EntityDef[?],
    groupings: List[RowGrouping[?]],
    lookup: Option[RowLookup[?]]
):
  import EntityTable.*

  val entity: EntityName = definition.name
  val name: String = nameOf(entity)
  val keys: Option[KeyTable] = lookup.map(KeyTable(_))

  private val fields = definition.fields.toList.sortBy(_._1)

  val refColumn: String = definition.frameworkFields.fold(UndeclaredRef)(_.id)

  /** Fields whose decoder can tell null from absent. */
  val requiredFields: Set[String] = definition.fields.filter((_, field) => field.required).keySet

  private val declaresRef = definition.fields.contains(refColumn)

  private val undeclaredTimestamps: List[String] =
    RecordColumns.timestampsOf(definition.frameworkFields).filterNot(definition.fields.contains)

  /** The columns that a record is read back from. */
  val record: RecordColumns = RecordColumns(
    definition.fields.view.mapValues(ColumnForm.of).toMap - refColumn ++
      undeclaredTimestamps.map(_ -> ColumnForm.Integer),
    definition.frameworkFields
  )

  private val emptyRecord: EntityInstance = record.names.map(_ -> Json.Null).toMap

  private val uniqueColumns: List[(UniqueKey, String)] =
    definition.uniqueness.zipWithIndex.map((key, index) => key -> s"$UniqueColumnPrefix$index")

  private val groupColumns: List[GroupColumns[?]] = groupings.zipWithIndex.map(GroupColumns.of)

  /** Only an entity read through `latest` has one. */
  val recencyColumn: Option[String] = Option.when(definition.unbounded)("_recency")

  val columns: List[String] =
    (if declaresRef then Nil else List(refColumn)) ++ undeclaredTimestamps ++ fields.map(_._1) ++
      uniqueColumns.map(_._2) ++ groupColumns.flatMap(_.columns) ++ recencyColumn ++
      List(UndecodedColumn, RestatedColumn)

  /** Fields that SQLite would take for a column added beside them. */
  val reservedFields: List[String] =
    val added = columns.diff(fields.map(_._1)).map(_.toLowerCase(Locale.ROOT))
    fields.map(_._1).filter(field => added.contains(field.toLowerCase(Locale.ROOT)))

  def isReference(field: String): Boolean = definition.isReference(field)

  def uniqueColumn(key: UniqueKey): String =
    uniqueColumns
      .collectFirst { case (`key`, column) => column }
      .getOrElse(throw IllegalArgumentException(s"${entity.value} declares no $key"))

  def columnsOf[A](grouping: RowGrouping[A]): Option[GroupColumns[A]] =
    // The grouping in the columns fixes the type of their contribution.
    groupColumns.find(_.grouping eq grouping).map(_.asInstanceOf[GroupColumns[A]])

  def decodes(instance: EntityInstance): Boolean = StoredField.allOf(definition, instance).isRight

  def row(ref: Ref, instance: EntityInstance): Row =
    StoredField.allOf(definition, instance) match
      case Right(stored) =>
        val isRestated = fields.exists((field, _) =>
          stored.get(field).map(_.json) != StoredField.presentIn(instance, field)
        )
        // Not from `instance`: the columns alone must give the same row again.
        rowOf(ref, heldRecord(ref, instance, stored), stored.get(_).map(_.scalar))(
          undecoded = None,
          isRestated
        )
      case Left(_) =>
        rowOf(ref, instance, referencesIn(instance).get)(Some(instance), isRestated = false)

  /** The record that the table gives back for `instance`. */
  def held(ref: Ref, instance: EntityInstance): EntityInstance =
    StoredField.allOf(definition, instance).fold(_ => instance, heldRecord(ref, instance, _))

  private def heldRecord(
      ref: Ref,
      instance: EntityInstance,
      stored: Map[String, StoredField]
  ): EntityInstance =
    val held = stored.foldLeft(emptyRecord) { case (fields, (name, field)) =>
      fields.updated(name, field.json)
    }
    record.withFramework(ref, held ++ timestampsIn(instance))

  private def timestampsIn(instance: EntityInstance): Map[String, Json] =
    undeclaredTimestamps
      .flatMap(name => StoredField.presentIn(instance, name).map(name -> _))
      .toMap

  private def referencesIn(instance: EntityInstance): Map[String, StoredScalar] =
    fields
      .collect { case (field, _: FieldDef.Ref) =>
        instance.get(field).flatMap(_.asString).map(id => field -> StoredScalar.Text(id))
      }
      .flatten
      .toMap

  private def rowOf(
      ref: Ref,
      instance: EntityInstance,
      scalarOf: String => Option[StoredScalar]
  )(
      undecoded: Option[EntityInstance],
      isRestated: Boolean
  ): Row =
    val refValue = Some(StoredScalar.Text(ref.value))
    val timestamps = timestampsIn(instance)
    val uniqueValues = uniqueColumns.map((key, _) =>
      Uniqueness
        .valuesIn(key, instance)
        .map(values => StoredScalar.Text(uniqueValue(values)))
    )
    Row(
      (if declaresRef then Nil else List(refValue)) ++
        undeclaredTimestamps.map(timestamps.get(_).flatMap(ColumnForm.Integer.write)) ++
        fields.map((field, _) => if field == refColumn then refValue else scalarOf(field)) ++
        uniqueValues ++ groupColumns.flatMap(_.valuesOf(instance)) ++
        recencyColumn.map(_ => Some(StoredScalar.Integer(recencyOf(instance)))) ++
        List(undecoded.map(_ => Mark), Option.when(isRestated)(Mark)),
      undecoded
    )

  val columnTypes: Map[String, String] =
    val declared = record.forms.view.mapValues(columnType).toMap ++
      (List(UndecodedColumn, RestatedColumn) ::: recencyColumn.toList ::: groupColumns.flatMap(
        columns => columns.contribution :+ columns.failedMark
      )).map(_ -> "INTEGER")
    columns.map(column => column -> declared.getOrElse(column, "TEXT")).toMap

  val createTable: String =
    columns
      .map { column =>
        val declared = s"${quoted(column)} ${columnTypes(column)}"
        if column == refColumn then s"$declared PRIMARY KEY NOT NULL" else declared
      }
      .mkString(s"CREATE TABLE ${quoted(name)} (", ", ", ")")

  /** Adds a column that holds `value` in every row the table has, or NULL when SQL text cannot say
    * `value`. It writes to none of them.
    */
  def addColumn(column: String, value: Option[StoredScalar]): String =
    s"ALTER TABLE ${quoted(name)} ADD COLUMN ${quoted(column)} ${columnTypes(column)}" +
      value.flatMap(literalOf).fold("")(literal => s" DEFAULT $literal")

  val createIndexes: List[String] =
    val uniqueKeys = definition.uniqueness.map(_.fields)
    val singleFieldKeys = fields.collect {
      case (field, _: (FieldDef.Ref | FieldDef.Enum | FieldDef.DateOnly | FieldDef.DateTime))
          if !definition.frameworkFields.exists(_.updatedAt == field) =>
        List(field)
    }
    val keys =
      (uniqueKeys ++ uniqueColumns.map((_, column) => List(column)) ++ singleFieldKeys).distinct
        .filterNot(_ == List(refColumn))
    keys
      .filterNot(key => keys.exists(other => other != key && other.startsWith(key)))
      .map { key =>
        val index = quoted(s"$name.${key.mkString("+")}")
        s"CREATE INDEX IF NOT EXISTS $index ON ${quoted(name)} (${key.map(quoted).mkString(", ")})"
      } ++ (groupColumns.map(_.indexedColumns) ++ recencyColumn.map(List(_))).map(key =>
      s"CREATE INDEX IF NOT EXISTS ${quoted(s"$name.${key.head}")} ON ${quoted(name)} " +
        s"(${(key :+ refColumn).map(quoted).mkString(", ")})"
    ) ++ (UndecodedColumn :: RestatedColumn :: groupColumns.map(_.failedMark)).map(mark =>
      s"CREATE INDEX IF NOT EXISTS ${quoted(s"$name.$mark")} ON ${quoted(name)} " +
        s"($mark) WHERE $mark = 1"
    )

  val upsert: String =
    val updates = columns.map {
      // A record read back from the columns no longer shows how the log wrote it.
      case RestatedColumn =>
        s"$RestatedColumn = coalesce(excluded.$RestatedColumn, ${quoted(name)}.$RestatedColumn)"
      case column => s"${quoted(column)} = excluded.${quoted(column)}"
    }
    s"INSERT INTO ${quoted(name)} (${columns.map(quoted).mkString(", ")}) " +
      s"VALUES (${columns.map(_ => "?").mkString(", ")}) " +
      s"ON CONFLICT (${quoted(refColumn)}) DO UPDATE SET ${updates.mkString(", ")}"

  val delete: String = s"DELETE FROM ${quoted(name)} WHERE ${quoted(refColumn)} = ?"

  private val columnsInRecord = refColumn :: record.names

  /** SQL for the whole record of a row of `table` that does not decode, and NULL for the others. */
  def undecodedRecordIn(table: String): String =
    s"CASE WHEN $UndecodedColumn = 1 THEN (SELECT instance FROM ${WholeRecords.Undecoded.name} " +
      s"WHERE entity = ${quotedText(entity.value)} " +
      s"AND ref = ${quoted(table)}.${quoted(refColumn)}) END"

  /** Every record, by columns in SQL. */
  val records: Selection[(Ref, EntityInstance)] =
    Selection(
      columnsInRecord.map(quoted) :+ undecodedRecordIn(name),
      row =>
        Option(row.getString(columnsInRecord.size + 1))
          .fold(recordInColumns(row))(whole => refIn(row) -> instanceOf(whole))
    )

  /** The records that decode, and None for the others, by the names of columns. */
  val decodedRecords: Selection[Option[(Ref, EntityInstance)]] =
    Selection(
      columnsInRecord :+ UndecodedColumn,
      row => Option.when(row.getObject(columnsInRecord.size + 1) == null)(recordInColumns(row))
    )

  private def recordInColumns(row: ResultSet): (Ref, EntityInstance) =
    val ref = refIn(row)
    ref -> record.instanceOf(ref, RowQuery.values(row, 2, record.names.size))

  private def refIn(row: ResultSet): Ref = Ref(row.getString(1))

  val selectAll: String =
    s"SELECT ${columns.map(quoted).mkString(", ")} FROM ${quoted(name)}"

  val analyze: String = s"ANALYZE ${quoted(name)}"

private[marcel] object EntityTable:
  // Keeps an entity named "events" apart from the log's own table.
  val NamePrefix = "entity_"

  private val UndeclaredRef = "_ref"
  private val UniqueColumnPrefix = "_unique_"

  /** 1 for a row whose record is in [[WholeRecords.Undecoded]], and NULL for the others. */
  val UndecodedColumn = "_undecoded"

  /** 1 when the log may write a field of the record otherwise than its column does, else NULL.
    * Other code could read the two differently, so it cannot take such a row over.
    */
  val RestatedColumn = "_restated"

  private val Mark = StoredScalar.Integer(1)

  /** `read` takes a row of a query that selects `columns` first. */
  final case class Selection[A](columns: List[String], read: ResultSet => A)

  /** `values` has one per column, in the order of `columns`, and `undecoded` a record that they do
    * not hold.
    */
  final case class Row(values: List[Option[StoredScalar]], undecoded: Option[EntityInstance])

  /** Lower for a row created later, over all 64 bits of milliseconds. */
  def recencyOf(instance: EntityInstance): Long =
    // An invalid timestamp sorts as the epoch, like an absent one.
    val createdAt = EntityTimestamps.decode(instance).toOption.flatMap(_.createdAt)
    ~createdAt.getOrElse(Instant.EPOCH).toEpochMilli

  def groupText(group: Json): String = uniqueValue(List(group))

  /** The group that [[groupText]] wrote as `text`, with its numbers in plain form. */
  def groupOf(text: String): Json =
    decode[List[Json]](text) match
      case Right(List(group)) => group
      case _ => throw IllegalStateException(s"an entity table holds no group: $text")

  def instanceText(instance: EntityInstance): String =
    Json.fromFields(instance.toList.sortBy(_._1)).noSpaces

  def instanceOf(stored: String): EntityInstance =
    decode[EntityInstance](stored).fold(
      failure => throw IllegalStateException(s"an entity table holds no JSON object: $failure"),
      identity
    )

  /** One text for all values that are equal as [[Json]], and only for them. */
  def uniqueValue(values: List[Json]): String =
    Json.fromValues(values.map(withPlainNumbers)).noSpacesSortKeys

  // `1` and `1.0` are equal numbers, each kept as it was written.
  private def withPlainNumbers(value: Json): Json =
    value
      .mapNumber(number =>
        BiggerDecimal
          .parseBiggerDecimal(number.toString)
          .flatMap(decimal => JsonNumber.fromString(decimal.toString))
          .getOrElse(number)
      )
      .mapArray(_.map(withPlainNumbers))
      .mapObject(_.mapValues(withPlainNumbers))

  def nameOf(entity: EntityName): String = s"$NamePrefix${entity.value}"

  // SQL text ends at a NUL character.
  private def literalOf(value: StoredScalar): Option[String] = value match
    case StoredScalar.Text(text) =>
      Option.unless(text.contains('\u0000'))(quotedText(text))
    case StoredScalar.Integer(integer) => Some(integer.toString)
    case StoredScalar.Real(real) => Some(real.toString)

  def quotedText(text: String): String = s"'${text.replace("'", "''")}'"

  def quoted(identifier: String): String = s"\"${identifier.replace("\"", "\"\"")}\""

  private def columnType(form: ColumnForm): String = form match
    case ColumnForm.Real => "REAL"
    case ColumnForm.Integer | ColumnForm.Flag => "INTEGER"
    case ColumnForm.Text | ColumnForm.Document => "TEXT"
