package marcel.runtime.db

import marcel.core.*
import marcel.read.{StoredScalar, decodeInstance}

import io.circe.{Encoder, Json}

/** The table of one entity, with a column per field. A column holds the encoded form of the decoded
  * value: a stored `"09:00"` that reads as a `LocalTime` is `"09:00:00"`, an absent field is NULL
  * and a Boolean is 1 or 0. A `FieldDef.Json` field holds its JSON as the log has it.
  */
private[marcel] final class EntityTable(definition: EntityDef[?]):
  import EntityTable.*

  val entity: EntityName = definition.name
  val name: String = nameOf(entity)

  private val fields = definition.fields.toList.sortBy(_._1)

  val refColumn: String = definition.frameworkFields.fold(UndeclaredRef)(_.id)

  private val declaresRef = definition.fields.contains(refColumn)

  val columns: List[String] = (if declaresRef then Nil else List(refColumn)) ++ fields.map(_._1)

  /** One value per column, in the order of `columns`. Throws when the instance does not decode,
    * which no committed row does.
    */
  def row(ref: Ref, instance: EntityInstance): List[Option[StoredScalar]] =
    val encoded = encodedFields(definition, instance)
    val values = fields.map {
      case (field, FieldDef.Json(_)) =>
        instance.get(field).filterNot(_.isNull).map(json => StoredScalar.Text(json.noSpaces))
      case (field, FieldDef.Num(_, NumberKind.Decimal, _)) =>
        encoded(field).flatMap(_.asNumber).map(number => StoredScalar.Real(number.toDouble))
      case (field, _) => encoded(field).flatMap(scalarOf)
    }
    if declaresRef then values else Some(StoredScalar.Text(ref.value)) :: values

  private def encodedFields[A](
      typed: EntityDef[A],
      instance: EntityInstance
  ): String => Option[Json] =
    given Encoder[A] = typed.encoder
    val value = decodeInstance(instance)(using typed.decoder).fold(
      failure => throw IllegalStateException(s"a row of ${entity.value} does not decode: $failure"),
      identity
    )
    val encoded = Encoder[A].apply(value).asObject
    field => encoded.flatMap(_(field))

  val createTable: String =
    val columnTypes = fields.toMap.view.mapValues(columnType)
    columns
      .map { column =>
        val declared = s"${quoted(column)} ${columnTypes.getOrElse(column, "TEXT")}"
        if column == refColumn then s"$declared PRIMARY KEY NOT NULL" else declared
      }
      .mkString(s"CREATE TABLE ${quoted(name)} (", ", ", ")")

  /** One index for each unique key, reference, enum and date of the entity except `updatedAt`,
    * unless another index starts with the same columns.
    */
  val createIndexes: List[String] =
    val uniqueKeys = definition.uniqueness.map(_.fields)
    val singleFieldKeys = fields.collect {
      case (field, _: (FieldDef.Ref | FieldDef.Enum | FieldDef.DateOnly | FieldDef.DateTime))
          if !definition.frameworkFields.exists(_.updatedAt == field) =>
        List(field)
    }
    val keys = (uniqueKeys ++ singleFieldKeys).distinct.filterNot(_ == List(refColumn))
    keys
      .filterNot(key => keys.exists(other => other != key && other.startsWith(key)))
      .map { key =>
        val index = quoted(s"$name.${key.mkString("+")}")
        s"CREATE INDEX $index ON ${quoted(name)} (${key.map(quoted).mkString(", ")})"
      }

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
