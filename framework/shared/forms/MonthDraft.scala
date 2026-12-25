package marcel.forms

import marcel.native.*
import marcel.schema.*

import java.time.YearMonth
import java.time.format.{DateTimeFormatter, DateTimeFormatterBuilder, ResolverStyle, SignStyle}
import java.time.temporal.ChronoField
import java.util.Locale
import scala.util.Try

enum MonthDraftError:
  case Invalid
  case BeforeMinimum(minimum: YearMonth)
  case AfterMaximum(maximum: YearMonth)

  def atField(field: String): ValidationError.Field =
    this match
      case MonthDraftError.Invalid =>
        ValidationError.Field(field, ValidationCode.InvalidMonth)
      case MonthDraftError.BeforeMinimum(minimum) =>
        ValidationError.Field(
          field,
          ValidationCode.MonthBeforeMinimum,
          ValidationCode.MonthBeforeMinimum.args("min" -> minimum.toString)
        )
      case MonthDraftError.AfterMaximum(maximum) =>
        ValidationError.Field(
          field,
          ValidationCode.MonthAfterMaximum,
          ValidationCode.MonthAfterMaximum.args("max" -> maximum.toString)
        )

/** Month editing state, including native bad-input evidence whose wire value is empty. `Text` is an
  * uncommitted edit in the text editor shown for a month the native editor cannot hold, such as
  * year 0. Validation commits readable `Text` to `Raw` with the same text, so a cleared edit is
  * `Text("")` until then and `empty` afterwards.
  */
enum MonthDraft:
  case Raw(text: String)
  case NativeBadInput
  case Text(text: String)

  def raw: String =
    this match
      case Raw(text) => text
      case Text(text) => text
      case NativeBadInput => ""

  def hasBadInput: Boolean = this == NativeBadInput

  private[marcel] def mode: Option[NativeDraftMode] =
    this match
      case Raw(_) => None
      case NativeBadInput => Some(NativeDraftMode.BadInput)
      case Text(_) => Some(NativeDraftMode.Text)

  private[marcel] def isTextPresented: Boolean =
    this match
      case Raw(_) => parse().toOption.flatten.exists(MonthWire.native(_).isEmpty)
      case Text(_) => true
      case NativeBadInput => false

  private[marcel] def onValidation(observed: MonthDraft): MonthDraft =
    if NativeDraftValidation.shouldRetainCurrent(parse(), observed.parse()) then committed
    else observed

  private[marcel] def committed: MonthDraft =
    this match
      case Text(text) if parse().isRight => Raw(text)
      case other => other

  private[marcel] def isSameCommitted(other: MonthDraft): Boolean =
    def spelled(draft: MonthDraft): MonthDraft =
      draft.committed match
        case Raw(text) => Raw(MonthWire.parse(text).fold(text)(MonthWire.format))
        case uncommitted => uncommitted
    spelled(this) == spelled(other)

  def parse(bounds: MonthBounds = MonthBounds()): Either[MonthDraftError, Option[YearMonth]] =
    this match
      case NativeBadInput => Left(MonthDraftError.Invalid)
      case Raw(text) => MonthDraft.parseText(text, bounds)
      case Text(text) => MonthDraft.parseText(text, bounds)

// JSON months sign years past 9999; native month editors omit that sign.
private[marcel] object MonthWire:
  private val canonical: DateTimeFormatter =
    new DateTimeFormatterBuilder()
      .appendValue(ChronoField.YEAR, 4, 10, SignStyle.EXCEEDS_PAD)
      .appendLiteral('-')
      .appendValue(ChronoField.MONTH_OF_YEAR, 2)
      .toFormatter(Locale.ROOT)
      .withResolverStyle(ResolverStyle.STRICT)

  private val unsignedExtended: DateTimeFormatter =
    new DateTimeFormatterBuilder()
      .appendValue(ChronoField.YEAR, 5, 10, SignStyle.NOT_NEGATIVE)
      .appendLiteral('-')
      .appendValue(ChronoField.MONTH_OF_YEAR, 2)
      .toFormatter(Locale.ROOT)
      .withResolverStyle(ResolverStyle.STRICT)

  private val lastFourDigitYear = 9999
  private val firstNativeMonth = YearMonth.of(1, 1)
  // Chrome sanitizes months after this value to empty.
  private val lastNativeMonth = YearMonth.of(275760, 9)

  def format(month: YearMonth): String = canonical.format(month)

  def parse(raw: String): Option[YearMonth] =
    Try(YearMonth.parse(raw, canonical)).toOption.orElse(
      Try(YearMonth.parse(raw, unsignedExtended)).toOption.filter(month =>
        month.getYear > lastFourDigitYear && unsignedExtended.format(month) == raw
      )
    )

  def native(month: YearMonth): Option[String] =
    Option.when(!month.isBefore(firstNativeMonth) && !month.isAfter(lastNativeMonth))(
      if month.getYear > lastFourDigitYear then unsignedExtended.format(month) else format(month)
    )

  // A bound outside the native range excludes all native months or none.
  def isNativeRangeExcluded(bounds: MonthBounds): Boolean =
    bounds.min.exists(_.isAfter(lastNativeMonth)) || bounds.max.exists(_.isBefore(firstNativeMonth))

object MonthDraft:
  val empty: MonthDraft = MonthDraft.Raw("")

  def fromValue(value: Option[YearMonth]): MonthDraft =
    MonthDraft.Raw(value.fold("")(MonthWire.format))

  private[marcel] def fromRaw(raw: String): MonthDraft =
    MonthDraft.Raw(raw)

  private[marcel] def fromNative(raw: String, hasBadInput: Boolean): MonthDraft =
    if hasBadInput then MonthDraft.NativeBadInput
    else MonthDraft.Raw(MonthWire.parse(raw).fold(raw)(MonthWire.format))

  private[marcel] def stored(raw: String, mode: Option[NativeDraftMode]): MonthDraft =
    mode match
      case None => Raw(raw)
      case Some(NativeDraftMode.BadInput) => NativeBadInput
      case Some(NativeDraftMode.Text) => Text(raw)

  private def parseText(
      text: String,
      bounds: MonthBounds
  ): Either[MonthDraftError, Option[YearMonth]] =
    val value = text.strip
    if value.isEmpty then Right(None)
    else
      MonthWire
        .parse(value)
        .toRight(MonthDraftError.Invalid)
        .flatMap(month => bounds.failure(month).toLeft(Some(month)))

/** Inclusive limits checked on every parse. Inverted limits permit no nonempty month. */
final case class MonthBounds(min: Option[YearMonth] = None, max: Option[YearMonth] = None):
  private[marcel] def failure(value: YearMonth): Option[MonthDraftError] =
    min
      .filter(value.isBefore)
      .map(MonthDraftError.BeforeMinimum.apply)
      .orElse(max.filter(value.isAfter).map(MonthDraftError.AfterMaximum.apply))
