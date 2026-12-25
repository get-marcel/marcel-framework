package marcel.values

import marcel.forms.*

import marcel.i18n.Locale

enum MoneyInputError:
  case InvalidFormat(locale: Locale)
  case Negative
  case ExcessPrecision
  case OutOfRange

  def atField(field: String): ValidationError.Field = this match
    case InvalidFormat(locale) =>
      val example = MoneyText.format(MoneyCents.unsafe["currency"](1990L), locale)
      ValidationError.Field(
        field,
        ValidationCode.InvalidMoney,
        ValidationCode.InvalidMoney.args("example" -> example)
      )
    case Negative => ValidationError.Field(field, ValidationCode.MustBeNonNegative)
    case ExcessPrecision => ValidationError.Field(field, ValidationCode.MoneyPrecision)
    case OutOfRange => ValidationError.Field(field, ValidationCode.MoneyOutOfRange)

/** Exact localized money drafts. Empty input is absence; malformed input keeps its failure. */
object MoneyText:
  private final case class Separators(decimal: Char, grouping: Char)

  /** Parse major units without rounding. Locale grouping is strict; cents must fit in a Long. */
  def parse[Currency <: String & Singleton](
      raw: String,
      locale: Locale
  ): Either[MoneyInputError, Option[MoneyCents[Currency]]] =
    val stripped = raw.strip
    val separators = separatorsFor(locale)
    if stripped.isEmpty then Right(None)
    else if stripped.startsWith("-") then Left(MoneyInputError.Negative)
    else
      splitAmount(stripped, separators, locale).flatMap { case (integerDigits, fractionDigits) =>
        val cents = BigInt(integerDigits) * 100 + BigInt(fractionDigits.padTo(2, '0'))
        if cents > BigInt(Long.MaxValue) then Left(MoneyInputError.OutOfRange)
        else Right(Some(MoneyCents.unsafe[Currency](cents.longValue)))
      }

  /** Format typed cents as a localized, grouped draft with exactly two decimal places. */
  def format[Currency <: String](value: MoneyCents[Currency], locale: Locale): String =
    val separators = separatorsFor(locale)
    val cents = value.value
    val integerPart = (cents / 100).toString
    val fractionPart = (cents % 100).toString.reverse.padTo(2, '0').reverse
    val groupedInteger =
      integerPart.reverse.grouped(3).mkString(separators.grouping.toString).reverse
    s"$groupedInteger${separators.decimal}$fractionPart"

  private def separatorsFor(locale: Locale): Separators = locale match
    case Locale.PtBr => Separators(decimal = ',', grouping = '.')
    case Locale.En => Separators(decimal = '.', grouping = ',')

  private def splitAmount(
      raw: String,
      separators: Separators,
      locale: Locale
  ): Either[MoneyInputError, (String, String)] =
    val decimalParts = splitKeepingEmpty(raw, separators.decimal)
    decimalParts match
      case integerPart :: Nil =>
        normalizedInteger(integerPart, separators.grouping)
          .toRight(MoneyInputError.InvalidFormat(locale))
          .map(_ -> "00")
      case integerPart :: fractionPart :: Nil
          if fractionPart.nonEmpty && isAsciiDigits(fractionPart) =>
        normalizedInteger(integerPart, separators.grouping)
          .toRight(MoneyInputError.InvalidFormat(locale))
          .flatMap { integerDigits =>
            if fractionPart.length > 2 then Left(MoneyInputError.ExcessPrecision)
            else Right(integerDigits -> fractionPart)
          }
      case _ => Left(MoneyInputError.InvalidFormat(locale))

  private def normalizedInteger(raw: String, grouping: Char): Option[String] =
    val groups = splitKeepingEmpty(raw, grouping)
    groups match
      case integerPart :: Nil if integerPart.nonEmpty && isAsciiDigits(integerPart) =>
        Some(integerPart)
      case firstGroup :: remainingGroups
          if firstGroup.nonEmpty && firstGroup.length <= 3 && isAsciiDigits(firstGroup) &&
            remainingGroups.nonEmpty &&
            remainingGroups.forall(group => group.length == 3 && isAsciiDigits(group)) =>
        Some((firstGroup :: remainingGroups).mkString)
      case _ => None

  private def splitKeepingEmpty(raw: String, separator: Char): List[String] =
    @annotation.tailrec
    def loop(
        remaining: List[Char],
        currentPartReversed: List[Char],
        partsReversed: List[String]
    ): List[String] =
      remaining match
        case Nil => currentPartReversed.reverse.mkString :: partsReversed
        case head :: tail if head == separator =>
          loop(tail, Nil, currentPartReversed.reverse.mkString :: partsReversed)
        case head :: tail =>
          loop(tail, head :: currentPartReversed, partsReversed)
    loop(raw.toList, Nil, Nil).reverse

  private def isAsciiDigits(value: String): Boolean =
    value.forall(character => character >= '0' && character <= '9')
