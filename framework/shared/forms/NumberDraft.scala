package marcel.forms

import marcel.native.*

import io.circe.Json
import scala.util.Try

enum NumberInputError:
  case Invalid

  def atField(field: String): ValidationError.Field =
    ValidationError.Field(field, ValidationCode.InvalidNumber)

/** Number editing state, retaining native bad input whose wire value is empty. Parsing is
  * locale-independent; the browser owns localized display and editing. Bounds and whole-number
  * rules belong to the schema, never to the draft.
  */
enum NumberDraft:
  case Raw(text: String)
  case NativeBadInput

  def raw: String = this match
    case Raw(text) => text
    case NativeBadInput => ""

  def hasBadInput: Boolean = this == NativeBadInput

  private[marcel] def onValidation(observed: NumberDraft): NumberDraft =
    if NativeDraftValidation.shouldRetainCurrent(parse(), observed.parse()) then this
    else observed

  /** Empty is successful absence; bad input stays failure even when its wire is empty. */
  def parse(): Either[NumberInputError, Option[BigDecimal]] = this match
    case NativeBadInput => Left(NumberInputError.Invalid)
    case Raw(text) =>
      val value = text.strip
      if value.isEmpty then Right(None)
      else
        NumberDraft
          .finiteJson(value)
          .flatMap(_.asNumber.flatMap(_.toBigDecimal))
          .toRight(NumberInputError.Invalid)
          .map(Some(_))

object NumberDraft:
  val empty: NumberDraft = NumberDraft.Raw("")

  def fromValue(value: Option[BigDecimal]): NumberDraft =
    NumberDraft.Raw(value.fold("")(_.toString))

  def fromNative(raw: String, hasBadInput: Boolean): NumberDraft =
    if hasBadInput then NumberDraft.NativeBadInput else NumberDraft.Raw(raw)

  /** The one number parser for drafts and schema coercion; `text` is stripped and non-empty. */
  private[marcel] def finiteJson(text: String): Option[Json] =
    text.toDoubleOption.filter(_.isFinite).map { approximate =>
      // Preserve Double zero/underflow and legacy nondecimal spellings.
      Option.unless(approximate == 0)(text).flatMap(value => Try(BigDecimal(value)).toOption) match
        case Some(exact) => Json.fromBigDecimal(exact)
        case None => Json.fromDoubleOrNull(approximate)
    }
