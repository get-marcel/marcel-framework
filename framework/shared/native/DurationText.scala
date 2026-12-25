package marcel.native

import marcel.forms.*
import marcel.values.*

import java.util.concurrent.TimeUnit
import marcel.i18n.Locale
import scala.concurrent.duration.{DurationInt, FiniteDuration}

private[marcel] enum DurationInputError:
  case InvalidFormat(locale: Locale)
  case Negative
  case OutOfRange

  def atField(field: String): ValidationError.Field = this match
    case InvalidFormat(locale) =>
      val example = DurationText.amount(90.minutes, DurationUnit.Hours, locale)
      ValidationError.Field(
        field,
        ValidationCode.InvalidDuration,
        ValidationCode.InvalidDuration.args("example" -> example)
      )
    case Negative => ValidationError.Field(field, ValidationCode.MustBeNonNegative)
    case OutOfRange => ValidationError.Field(field, ValidationCode.DurationOutOfRange)

/** A form's draft of a duration: the amount a person typed and the unit they typed it in, such as
  * `1,5 hours`. Blank text is absence; malformed text keeps its failure.
  */
private[marcel] object DurationText:
  /** Blank `amount` is an empty draft. */
  def draft(amount: String, unit: DurationUnit): String =
    if amount.isBlank then "" else s"$amount ${DurationUnit.wireName(unit)}"

  /** The draft of `value` in the largest unit that holds it whole, else in minutes. */
  def draft(value: FiniteDuration, locale: Locale): String =
    val unit = DurationUnit.values.reverse
      .find(unit => value.toMillis % unit.millis == 0)
      .getOrElse(DurationUnit.Minutes)
    draft(amount(value, unit, locale), unit)

  /** `value` counted in `unit` with the locale's decimal separator: 90 minutes is `1,5` hours in
    * pt-BR. It keeps only the decimals that parse back to the same millisecond: 20 minutes is
    * `0,3333333` hours.
    */
  def amount(value: FiniteDuration, unit: DurationUnit, locale: Locale): String =
    // As many decimals as the unit has digits stays within half a millisecond.
    val scale = unit.millis.toString.length
    val counted = (BigDecimal(value.toMillis) / BigDecimal(unit.millis))
      .setScale(scale, BigDecimal.RoundingMode.HALF_UP)
    counted.bigDecimal.stripTrailingZeros.toPlainString.replace('.', decimalSeparator(locale))

  /** The duration a draft holds, rounded half up to whole milliseconds. */
  def parse(draft: String, locale: Locale): Either[DurationInputError, Option[FiniteDuration]] =
    val stripped = draft.strip
    if stripped.isEmpty then Right(None)
    else
      split(stripped) match
        case None => Left(DurationInputError.InvalidFormat(locale))
        case Some((typed, _)) if typed.startsWith("-") => Left(DurationInputError.Negative)
        case Some((typed, unit)) =>
          decimal(typed, locale)
            .toRight(DurationInputError.InvalidFormat(locale))
            .flatMap { counted =>
              val millis =
                (counted * BigDecimal(unit.millis)).setScale(0, BigDecimal.RoundingMode.HALF_UP)
              if millis > BigDecimal(WholeMillis.Maximum) then Left(DurationInputError.OutOfRange)
              else Right(Some(FiniteDuration(millis.toLongExact, TimeUnit.MILLISECONDS)))
            }

  /** The amount a draft shows in `unit`: as typed in that unit, converted from another unit, and
    * left as it is when it does not parse.
    */
  def shown(draft: String, unit: DurationUnit, locale: Locale): String =
    split(draft.strip) match
      case Some((typed, draftUnit)) if draftUnit == unit => typed
      case Some((typed, _)) =>
        parse(draft, locale).toOption.flatten.fold(typed)(amount(_, unit, locale))
      case None => draft

  private def split(stripped: String): Option[(String, DurationUnit)] =
    val separator = stripped.lastIndexOf(' ')
    Option
      .when(separator > 0)(stripped.substring(separator + 1))
      .flatMap(unitName => DurationUnit.values.find(DurationUnit.wireName(_) == unitName))
      .map(unit => stripped.substring(0, separator).strip -> unit)

  private def decimal(typed: String, locale: Locale): Option[BigDecimal] =
    val separator = typed.indexOf(decimalSeparator(locale))
    val (whole, fraction) =
      if separator < 0 then (typed, None)
      else (typed.substring(0, separator), Some(typed.substring(separator + 1)))
    Option.when(isDigits(whole) && fraction.forall(isDigits))(
      BigDecimal(fraction.fold(whole)(digits => s"$whole.$digits"))
    )

  private def isDigits(text: String): Boolean =
    text.nonEmpty && text.forall(character => character >= '0' && character <= '9')

  private def decimalSeparator(locale: Locale): Char = locale match
    case Locale.PtBr => ','
    case Locale.En => '.'
