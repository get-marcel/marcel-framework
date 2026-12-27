package marcel.read

import io.circe.{Encoder, Json}

/** A condition on one stored row, over the JSON its fields hold. An absent field equals `Json.Null`
  * and satisfies no other test, so a condition is always true or false and `Not` is exact.
  */
enum RowCondition:
  case Constant(holds: Boolean)
  case Equals(field: String, value: Json)
  case OneOf(field: String, values: List[Json])

  /** `field` ordered against `value`; both are numbers, or both are ISO dates of years 0 to 9999.
    */
  case Compares(field: String, comparison: Comparison, value: Json)
  case And(left: RowCondition, right: RowCondition)
  case Or(left: RowCondition, right: RowCondition)
  case Not(negated: RowCondition)

  /** The condition as one line of prose for reports. */
  override def toString: String = this match
    case Constant(holds) => holds.toString
    case Equals(field, Json.Null) => s"$field is absent"
    case Equals(field, value) => s"$field = ${value.noSpaces}"
    case OneOf(field, values) => s"$field in ${values.map(_.noSpaces).mkString("[", ", ", "]")}"
    case Compares(field, comparison, value) => s"$field ${comparison.symbol} ${value.noSpaces}"
    case And(left, right) => s"($left and $right)"
    case Or(left, right) => s"($left or $right)"
    case Not(Equals(field, Json.Null)) => s"$field is present"
    case Not(negated) => s"not $negated"

enum Comparison(val symbol: String):
  case Less extends Comparison("<")
  case LessOrEqual extends Comparison("<=")
  case Greater extends Comparison(">")
  case GreaterOrEqual extends Comparison(">=")

object RowCondition:

  /** `left && right`; skips `right` when `left` is constantly false, as Scala does. */
  def and(left: RowCondition, right: => RowCondition): RowCondition = left match
    case Constant(true) => right
    case Constant(false) => left
    case _ => And(left, right)

  /** `left || right`; skips `right` when `left` is constantly true, as Scala does. */
  def or(left: RowCondition, right: => RowCondition): RowCondition = left match
    case Constant(true) => left
    case Constant(false) => right
    case _ => Or(left, right)

  def isAbsent(field: String): RowCondition = Equals(field, Json.Null)

  def equalsOptional[V](field: String, value: Option[V], encoder: Encoder[V]): RowCondition =
    Equals(field, value.fold(Json.Null)(encoder(_)))

  def oneOf[V](field: String, values: IterableOnce[V], encode: V => Json): RowCondition =
    OneOf(field, values.iterator.map(encode).toList)
