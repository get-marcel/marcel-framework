package marcel.runtime.db

import marcel.core.*
import marcel.entity.Uniqueness
import marcel.read.{RowGrouping, StoredScalar, encodedInstance}

import io.circe.numbers.BiggerDecimal
import io.circe.parser.decode
import io.circe.{Json, JsonNumber}

import java.util.Locale
import scala.util.{Failure, Success, Try}

/** The table of one entity: a column per field, one per unique key, and one with the whole row. A
  * field's column holds the encoded form of the decoded value: a stored `"09:00"` that reads as a
  * `LocalTime` is `"09:00:00"`, an absent field is NULL and a Boolean is 1 or 0. A `FieldDef.Json`
  * field holds its JSON as the log has it. A row that does not decode is marked, and only its
  * references and unique keys can be looked up. Each of `groupings` adds columns for the place it
  * gives a row.
  */
private[marcel] final class EntityTable(definition: EntityDef[?], groupings: List[RowGrouping[?]]):
  import EntityTable.*

  val entity: EntityName = definition.name
  val name: String = nameOf(entity)
  val isSystem: Boolean = definition.system

  private val fields = definition.fields.toList.sortBy(_._1)

  val refColumn: String = definition.frameworkFields.fold(UndeclaredRef)(_.id)

  private val declaresRef = definition.fields.contains(refColumn)

  private val uniqueColumns: List[(UniqueKey, String)] =
    definition.uniqueness.zipWithIndex.map((key, index) => key -> s"$UniqueColumnPrefix$index")

  private val groupColumns: List[(RowGrouping[?], GroupColumns)] =
    groupings.zipWithIndex.map((grouping, index) => grouping -> GroupColumns(index))

  val columns: List[String] =
    (if declaresRef then Nil else List(refColumn)) ++ fields.map(_._1) ++
      uniqueColumns.map(_._2) ++ groupColumns.flatMap(_._2.all) ++ List(
        UndecodedColumn,
        InstanceColumn
      )

  /** Fields that SQLite would take for a column added beside them. */
  val reservedFields: List[String] =
    val added = columns.diff(fields.map(_._1)).map(_.toLowerCase(Locale.ROOT))
    fields.map(_._1).filter(field => added.contains(field.toLowerCase(Locale.ROOT)))

  def isReference(field: String): Boolean = definition.isReference(field)

  def uniqueColumn(key: UniqueKey): String =
    uniqueColumns
      .collectFirst { case (`key`, column) => column }
      .getOrElse(throw IllegalArgumentException(s"${entity.value} declares no $key"))

  /** None when this table was made without `grouping`. */
  def columnsOf(grouping: RowGrouping[?]): Option[GroupColumns] =
    groupColumns.collectFirst { case (`grouping`, columns) => columns }

  def decodes(instance: EntityInstance): Boolean = encodedInstance(definition, instance).isRight

  /** One value per column, in the order of `columns`. */
  def row(ref: Ref, instance: EntityInstance): List[Option[StoredScalar]] =
    val encoded = encodedInstance(definition, instance).toOption
    val values = encoded.fold(undecodedValues(ref, instance))(decodedValues(instance, _))
    val uniqueValues = uniqueColumns.map((key, _) =>
      Uniqueness
        .keyValues(definition, key, instance)
        .map(values => StoredScalar.Text(uniqueValue(values)))
    )
    val undecoded = Option.when(encoded.isEmpty)(StoredScalar.Integer(1))
    (if declaresRef then Nil else List(Some(StoredScalar.Text(ref.value)))) ++ values ++
      uniqueValues ++ groupings.flatMap(placed(_, instance)) ++ List(
        undecoded,
        Some(StoredScalar.Text(instanceText(instance)))
      )

  private def placed(
      grouping: RowGrouping[?],
      instance: EntityInstance
  ): List[Option[StoredScalar]] =
    val place = Try(grouping match
      case measured: RowGrouping.Measured =>
        measured.placeOf(instance).map(place => place.group -> List(place.contribution, None))
      case timed: RowGrouping.Timed =>
        timed
          .placeOf(instance)
          .map(place =>
            place.group -> List(place.contribution.map(_.start), place.contribution.map(_.end))
          ))
    place match
      case Success(None) => List(None, None, None)
      case Success(Some((group, contribution))) =>
        Some(StoredScalar.Text(groupText(group))) ::
          contribution.map(_.map(StoredScalar.Integer(_)))
      case Failure(_) => List(Some(StoredScalar.Text(Unplaced)), None, None)

  private def undecodedValues(ref: Ref, instance: EntityInstance): List[Option[StoredScalar]] =
    fields.map {
      case (field, _) if field == refColumn => Some(StoredScalar.Text(ref.value))
      case (field, _: FieldDef.Ref) =>
        instance.get(field).flatMap(_.asString).map(StoredScalar.Text(_))
      case _ => None
    }

  private def decodedValues(
      instance: EntityInstance,
      encodedRow: Json
  ): List[Option[StoredScalar]] =
    val encoded = encodedRow.asObject.fold(Map.empty[String, Json])(_.toMap)
    fields.map {
      case (field, FieldDef.Json(_)) =>
        instance.get(field).filterNot(_.isNull).map(json => StoredScalar.Text(json.noSpaces))
      case (field, FieldDef.Num(_, NumberKind.Decimal, _)) =>
        encoded.get(field).flatMap(_.asNumber).map(number => StoredScalar.Real(number.toDouble))
      case (field, _) => encoded.get(field).flatMap(scalarOf)
    }

  val createTable: String =
    val columnTypes = fields.toMap.view.mapValues(columnType).toMap ++
      (UndecodedColumn :: groupColumns.flatMap(_._2.contribution)).map(_ -> "INTEGER")
    columns
      .map { column =>
        val declared = s"${quoted(column)} ${columnTypes.getOrElse(column, "TEXT")}"
        if column == refColumn then s"$declared PRIMARY KEY NOT NULL" else declared
      }
      .mkString(s"CREATE TABLE ${quoted(name)} (", ", ", ")")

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
      } ++ groupColumns.map { (_, columns) =>
      s"CREATE INDEX IF NOT EXISTS ${quoted(s"$name.${columns.group}")} ON ${quoted(name)} " +
        s"(${columns.all.map(quoted).mkString(", ")})"
    } :+
      s"CREATE INDEX IF NOT EXISTS ${quoted(s"$name.$UndecodedColumn")} ON ${quoted(name)} " +
      s"($UndecodedColumn) WHERE $UndecodedColumn = 1"

  val upsert: String =
    val updates = columns.map(column => s"${quoted(column)} = excluded.${quoted(column)}")
    s"INSERT INTO ${quoted(name)} (${columns.map(quoted).mkString(", ")}) " +
      s"VALUES (${columns.map(_ => "?").mkString(", ")}) " +
      s"ON CONFLICT (${quoted(refColumn)}) DO UPDATE SET ${updates.mkString(", ")}"

  val delete: String = s"DELETE FROM ${quoted(name)} WHERE ${quoted(refColumn)} = ?"

  val selectAll: String =
    s"SELECT ${columns.map(quoted).mkString(", ")} FROM ${quoted(name)}"

  val analyze: String = s"ANALYZE ${quoted(name)}"

private[marcel] object EntityTable:
  // Keeps an entity named "events" apart from the log's own table.
  val NamePrefix = "entity_"

  private val UndeclaredRef = "_ref"
  private val UniqueColumnPrefix = "_unique_"

  val InstanceColumn = "_row"

  // 1 for a row that does not decode, and NULL for the others.
  val UndecodedColumn = "_undecoded"

  /** The group of a row that its grouping failed to place, which no [[groupText]] equals. */
  val Unplaced = "unplaced"

  /** Where a table keeps a row's group and what the row gives it: a measure, or a period. */
  final case class GroupColumns(index: Int):
    val group: String = s"_group_$index"
    val start: String = s"_value_$index"
    val end: String = s"_until_$index"
    def contribution: List[String] = List(start, end)
    def all: List[String] = group :: contribution

  def groupText(group: Json): String = uniqueValue(List(group))

  /** The group that [[groupText]] wrote as `text`. */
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

  def quoted(identifier: String): String = s"\"${identifier.replace("\"", "\"\"")}\""

  private def columnType(field: FieldDef): String = field match
    case FieldDef.Num(_, NumberKind.Decimal, _) => "REAL"
    case _: (FieldDef.Num | FieldDef.Bool | FieldDef.DateTime | FieldDef.Money |
          FieldDef.Duration) =>
      "INTEGER"
    case _ => "TEXT"

  private def scalarOf(value: Json): Option[StoredScalar] = value.fold(
    None,
    isTrue => Some(StoredScalar.Integer(if isTrue then 1 else 0)),
    number => Some(number.toLong.fold(StoredScalar.Real(number.toDouble))(StoredScalar.Integer(_))),
    text => Some(StoredScalar.Text(text)),
    _ => Some(StoredScalar.Text(value.noSpaces)),
    _ => Some(StoredScalar.Text(value.noSpaces))
  )
