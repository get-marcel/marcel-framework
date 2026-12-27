package marcel.read

import io.circe.Json
import kyo.{Sql, SqlSchema}

/** A present value of a stored field that is not nested JSON, as a table column holds it: a Boolean
  * is the integer 1 or 0.
  */
enum StoredScalar:
  case Text(value: String)
  case Integer(value: Long)
  case Real(value: Double)

  private[marcel] def toJson: Json = this match
    case Text(value) => Json.fromString(value)
    case Integer(value) => Json.fromLong(value)
    case Real(value) => Json.fromDoubleOrNull(value)

  /** The value as a bound parameter of a kyo-sql query, never as SQL text. */
  private[marcel] def term: Sql.Term[StoredScalar] =
    Sql.Literal(this, StoredScalar.unusedColumn, "")

object StoredScalar:
  // Rendering returns the bound values as they are and calls neither function.
  private val unusedColumn: SqlSchema.Column[StoredScalar] =
    SqlSchema.of[StoredScalar](
      (_, _) => sys.error("The framework binds no parameters through kyo-sql"),
      _ => sys.error("The framework reads no rows through kyo-sql")
    )
