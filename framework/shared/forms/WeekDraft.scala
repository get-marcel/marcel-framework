package marcel.forms

import marcel.native.*
import marcel.values.*

/** Week editing state, retaining native bad input whose wire value is empty. */
enum WeekDraft:
  case Raw(text: String)
  case NativeBadInput

  def raw: String = this match
    case Raw(text) => text
    case NativeBadInput => ""

  def hasBadInput: Boolean = this == NativeBadInput

  private[marcel] def onValidation(observed: WeekDraft): WeekDraft =
    if NativeDraftValidation.shouldRetainCurrent(parse(), observed.parse()) then this
    else observed

  def parse(): Either[YearWeekError, Option[YearWeek]] = this match
    case NativeBadInput => Left(YearWeekError.Invalid)
    case Raw(text) =>
      val value = text.strip
      if value.isEmpty then Right(None) else YearWeek.parse(value).map(Some(_))

object WeekDraft:
  val empty: WeekDraft = WeekDraft.Raw("")

  def fromValue(value: Option[YearWeek]): WeekDraft = WeekDraft.Raw(value.fold("")(_.toString))

  private[marcel] def fromNative(raw: String, hasBadInput: Boolean): WeekDraft =
    if hasBadInput then WeekDraft.NativeBadInput else WeekDraft.Raw(raw)
