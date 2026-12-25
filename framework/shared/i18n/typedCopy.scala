package marcel.i18n

import java.time.{Instant, LocalDate, YearMonth}
import scala.annotation.implicitNotFound
import scala.util.NotGiven

/** Proof that no argument is statically [[Translated]]: a placeholder carries data, never words. */
@implicitNotFound(
  "A typed copy argument is translated text. A placeholder carries data (a name, a number, a " +
    "date, an amount), never a word: declare one copy per case and pick it with `match`."
)
final class PlaceholderData[Supplied <: Tuple] private ()

object PlaceholderData:
  given empty: PlaceholderData[EmptyTuple] = PlaceholderData()

  given cons[Head, Tail <: Tuple](using
      NotGiven[Head <:< Translated],
      PlaceholderData[Tail]
  ): PlaceholderData[Head *: Tail] = PlaceholderData()

/** One typed placeholder: how a call-site value of type `Input` becomes the [[Arg]] it renders. */
final class CopyParam[Input] private[i18n] (private[i18n] val toArg: Input => Arg)

/** The named parameters of a [[TypedCopy]] in declaration order. */
sealed trait CopyParams[Args <: Tuple]:
  private[i18n] def encode(args: Args): List[(String, Arg)]

object CopyParams:
  private[marcel] case object Empty extends CopyParams[EmptyTuple]:
    private[i18n] def encode(args: EmptyTuple): List[(String, Arg)] = Nil

  private[marcel] final case class Cons[Head, Tail <: Tuple](
      name: String,
      head: CopyParam[Head],
      tail: CopyParams[Tail]
  ) extends CopyParams[Head *: Tail]:
    private[i18n] def encode(args: Head *: Tail): List[(String, Arg)] =
      (name -> head.toArg(args.head)) :: tail.encode(args.tail)

/** The value types a typed placeholder accepts. `Input` is what a call passes for it. */
sealed trait CopyParamType[A]:
  type Input
  private[i18n] def default: CopyParam[Input]

object CopyParamType:
  type Aux[A, In] = CopyParamType[A] { type Input = In }

  /** A calendar type, whose placeholder takes a [[DateFormat]] and an [[Arg.Formatted]] override.
    */
  sealed trait Calendar[A] extends CopyParamType[A]:
    type Input = A | Arg.Formatted[A]
    private[i18n] def withFormat(format: DateFormat[A]): CopyParam[Input]

  private def plain[A <: ArgValue]: Aux[A, A] =
    new CopyParamType[A]:
      type Input = A
      private[i18n] def default: CopyParam[A] = CopyParam(Arg.fromData)

  given text: Aux[String, String] = plain[String]
  given int: Aux[Int, Int] = plain[Int]
  given long: Aux[Long, Long] = plain[Long]
  given double: Aux[Double, Double] = plain[Double]
  given decimal: Aux[BigDecimal, BigDecimal] = plain[BigDecimal]
  given instant: Aux[Instant, Instant] = plain[Instant]

  given yearMonth: Calendar[YearMonth] = new Calendar[YearMonth]:
    private[i18n] def default: CopyParam[Input] = withFormat(DateFormat.MonthYear)
    private[i18n] def withFormat(format: DateFormat[YearMonth]): CopyParam[Input] = CopyParam:
      case Arg.Formatted(value, chosen) => Arg.Month(value, chosen)
      case value: YearMonth => Arg.Month(value, format)

  given localDate: Calendar[LocalDate] = new Calendar[LocalDate]:
    private[i18n] def default: CopyParam[Input] = withFormat(DateFormat.Date)
    private[i18n] def withFormat(format: DateFormat[LocalDate]): CopyParam[Input] = CopyParam:
      case Arg.Formatted(value, chosen) => dateArg(value, chosen)
      case value: LocalDate => dateArg(value, format)

  private def dateArg(value: LocalDate, format: DateFormat[LocalDate]): Arg = format match
    case DateFormat.Date => Arg.fromData(value)
    case DateFormat.MonthYear => Arg.Month(YearMonth.from(value), DateFormat.MonthYear)
    case DateFormat.ShortMonthYear => Arg.Month(YearMonth.from(value), DateFormat.ShortMonthYear)

/** A typed placeholder of `A` with the type's own default format, for
  * `copy(source, "name" -> param[A], ...)`.
  */
def param[A](using kind: CopyParamType[A]): CopyParam[kind.Input] = kind.default

/** A calendar placeholder whose default format is `format`:
  * `param[YearMonth](DateFormat.MonthYear)`. A call may still override it with
  * `Arg(value, otherFormat)`.
  */
def param[A](format: DateFormat[A])(using
    kind: CopyParamType.Calendar[A]
): CopyParam[A | Arg.Formatted[A]] = kind.withFormat(format)
