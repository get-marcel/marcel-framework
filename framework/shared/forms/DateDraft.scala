package marcel.forms

import marcel.native.*
import marcel.schema.*
import marcel.write.*

import java.time.LocalDate

enum DateDraftError:
  case Invalid
  case BeforeMinimum(minimum: LocalDate)
  case AfterMaximum(maximum: LocalDate)

  def atField(field: String): ValidationError.Field =
    this match
      case DateDraftError.Invalid =>
        ValidationError.Field(field, ValidationCode.InvalidDate)
      case DateDraftError.BeforeMinimum(minimum) =>
        ValidationError.Field(
          field,
          ValidationCode.DateBeforeMinimum,
          ValidationCode.DateBeforeMinimum.args("min" -> minimum)
        )
      case DateDraftError.AfterMaximum(maximum) =>
        ValidationError.Field(
          field,
          ValidationCode.DateAfterMaximum,
          ValidationCode.DateAfterMaximum.args("max" -> maximum)
        )

/** Native date editing state, including bad-input evidence whose wire value is empty. `Text` is an
  * uncommitted edit in the text editor shown for a date the native editor cannot hold, such as year
  * 0. Validation commits readable `Text` to `Raw` with the same text, so a cleared edit is
  * `Text("")` until then and `empty` afterwards.
  */
enum DateDraft:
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
      case Raw(_) => parse().toOption.flatten.exists(DateDraft.nativeWire(_).isEmpty)
      case Text(_) => true
      case NativeBadInput => false

  private[marcel] def onValidation(observed: DateDraft): DateDraft =
    if NativeDraftValidation.shouldRetainCurrent(parse(), observed.parse()) then committed
    else observed

  private[marcel] def committed: DateDraft =
    this match
      case Text(text) if parse().isRight => Raw(text)
      case other => other

  def parse(bounds: DateBounds = DateBounds()): Either[DateDraftError, Option[LocalDate]] =
    this match
      case NativeBadInput => Left(DateDraftError.Invalid)
      case Raw(text) => DateDraft.parseText(text, bounds)
      case Text(text) => DateDraft.parseText(text, bounds)

object DateDraft:
  val empty: DateDraft = DateDraft.Raw("")

  def fromValue(value: Option[LocalDate]): DateDraft =
    DateDraft.Raw(value.fold("")(_.toString))

  private[marcel] def fromRaw(raw: String): DateDraft =
    DateDraft.Raw(raw)

  private[marcel] def fromNative(raw: String, hasBadInput: Boolean): DateDraft =
    if hasBadInput then DateDraft.NativeBadInput else DateDraft.Raw(raw)

  private[marcel] def stored(raw: String, mode: Option[NativeDraftMode]): DateDraft =
    mode match
      case None => Raw(raw)
      case Some(NativeDraftMode.BadInput) => NativeBadInput
      case Some(NativeDraftMode.Text) => Text(raw)

  // Browser date wire excludes year 0, which the four-digit domain accepts.
  private[marcel] def nativeWire(date: LocalDate): Option[String] =
    Option.when(date.getYear >= 1 && date.getYear <= 9999)(date.toString)

  // A bound outside the native range excludes all native dates or none.
  private[marcel] def isNativeRangeExcluded(bounds: DateBounds): Boolean =
    bounds.min.exists(_.getYear > 9999) || bounds.max.exists(_.getYear < 1)

  private def parseText(
      text: String,
      bounds: DateBounds
  ): Either[DateDraftError, Option[LocalDate]] =
    val value = text.strip
    if value.isEmpty then Right(None)
    else if !FieldSanity.isCalendarDate(value) then Left(DateDraftError.Invalid)
    else
      val date = LocalDate.parse(value)
      bounds.failure(date).toLeft(Some(date))

/** Inclusive limits checked on every parse. Inverted limits permit no nonempty date. */
final case class DateBounds(min: Option[LocalDate] = None, max: Option[LocalDate] = None):
  private[marcel] def failure(value: LocalDate): Option[DateDraftError] =
    min
      .filter(value.isBefore)
      .map(DateDraftError.BeforeMinimum.apply)
      .orElse(max.filter(value.isAfter).map(DateDraftError.AfterMaximum.apply))
