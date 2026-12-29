package marcel.read

import marcel.codec.EnumCodec
import marcel.core.{FieldDef, NumberKind}

import io.circe.Json
import io.circe.parser.parse

/** How a table column holds a field's JSON. Reading a column gives JSON equal to what was written,
  * so the row alone tells the record.
  */
private[marcel] enum ColumnForm derives EnumCodec, CanEqual:
  case Text, Integer, Real

  /** The integer 1 or 0. */
  case Flag

  /** JSON as text, for a field of more than one value. */
  case Document

  /** None when the column cannot hold `value` exactly. */
  def write(value: Json): Option[StoredScalar] = this match
    case Text => value.asString.map(StoredScalar.Text(_))
    case Integer => value.asNumber.flatMap(_.toLong).map(StoredScalar.Integer(_))
    case Real =>
      value.asNumber
        .map(_.toDouble)
        .filter(Json.fromDouble(_).contains(value))
        // SQLite keeps no negative zero.
        .map(number => StoredScalar.Real(number + 0.0))
    case Flag => value.asBoolean.map(isTrue => StoredScalar.Integer(if isTrue then 1 else 0))
    case Document => Some(StoredScalar.Text(value.noSpaces))

  def read(stored: StoredScalar): Json = (this, stored) match
    case (Text, text: StoredScalar.Text) => text.toJson
    case (Integer, integer: StoredScalar.Integer) => integer.toJson
    case (Real, real: StoredScalar.Real) => real.toJson
    case (Flag, StoredScalar.Integer(1)) => Json.True
    case (Flag, StoredScalar.Integer(0)) => Json.False
    case (Document, StoredScalar.Text(text)) =>
      parse(text).fold(
        failure => throw IllegalStateException(s"a column holds no JSON: ${failure.message}"),
        identity
      )
    case _ => throw IllegalStateException(s"a column of the form $this holds $stored")

private[marcel] object ColumnForm:
  def of(field: FieldDef): ColumnForm = field match
    case FieldDef.Num(_, kind, _) => ofNumber(kind)
    case _: (FieldDef.DateTime | FieldDef.Money | FieldDef.Duration) => Integer
    case _: FieldDef.Bool => Flag
    case _: (FieldDef.DateTimeInterval | FieldDef.DateInterval | FieldDef.MonthInterval |
          FieldDef.TimeOfDayInterval | FieldDef.Json) =>
      Document
    case _: (FieldDef.Str | FieldDef.DateOnly | FieldDef.Enum | FieldDef.Ref | FieldDef.File) =>
      Text

  private def ofNumber(kind: NumberKind): ColumnForm = kind match
    case NumberKind.Integer => Integer
    case NumberKind.Decimal => Real
