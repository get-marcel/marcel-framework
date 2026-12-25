package marcel.forms

import marcel.core.*
import marcel.native.*
import marcel.write.*

import java.time.temporal.ChronoUnit
import java.time.{Instant, LocalDateTime}
import scala.util.Try

enum DateTimeDraftError:
  case Invalid

  def atField(field: String): ValidationError.Field =
    this match
      case DateTimeDraftError.Invalid =>
        ValidationError.Field(field, ValidationCode.InvalidDateTime)

/** Native date-time editing state: a local date and time in [[AppTime.zone]], such as
  * `2026-06-18T14:30`, or bad-input evidence whose wire value is empty.
  */
enum DateTimeDraft:
  case Raw(text: String)
  case NativeBadInput

  def raw: String =
    this match
      case Raw(text) => text
      case NativeBadInput => ""

  def hasBadInput: Boolean = this == NativeBadInput

  private[marcel] def onValidation(observed: DateTimeDraft): DateTimeDraft =
    if NativeDraftValidation.shouldRetainCurrent(parse(), observed.parse()) then this
    else observed

  /** Empty text is `Right(None)`. Native bad input, text that is not an ISO local date-time,
    * precision finer than a millisecond, or an instant outside the writer's date-time sanity bounds
    * (`FieldSanity.checkDateTimeMs`) is `Invalid`.
    */
  def parse(): Either[DateTimeDraftError, Option[Instant]] =
    this match
      case NativeBadInput => Left(DateTimeDraftError.Invalid)
      case Raw(text) =>
        val value = text.strip
        if value.isEmpty then Right(None)
        else
          Try(LocalDateTime.parse(value))
            .filter(local => local.getNano % 1_000_000 == 0)
            .map(_.toInstant(AppTime.zone))
            .filter(instant => FieldSanity.checkDateTimeMs(instant.toEpochMilli).isEmpty)
            .toOption
            .map(Some(_))
            .toRight(DateTimeDraftError.Invalid)

object DateTimeDraft:
  val empty: DateTimeDraft = DateTimeDraft.Raw("")

  /** The instant as local date and time in [[AppTime.zone]], to the millisecond. */
  def fromValue(value: Option[Instant]): DateTimeDraft =
    DateTimeDraft.Raw(value.fold("")(format))

  private[marcel] def format(instant: Instant): String =
    AppTime.toLocal(instant.truncatedTo(ChronoUnit.MILLIS)).toString

  private[marcel] def fromRaw(raw: String): DateTimeDraft =
    DateTimeDraft.Raw(raw)

  // Browsers may trim fraction zeros; keep one spelling per value.
  private[marcel] def fromNative(raw: String, hasBadInput: Boolean): DateTimeDraft =
    if hasBadInput then DateTimeDraft.NativeBadInput
    else DateTimeDraft.Raw(Try(LocalDateTime.parse(raw).toString).getOrElse(raw))
