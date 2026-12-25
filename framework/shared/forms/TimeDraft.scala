package marcel.forms

import marcel.native.*
import marcel.schema.*

import java.time.{Duration, LocalTime}

/** Positive exact time step, or no step restriction. */
opaque type TimeStep = Option[Long]

object TimeStep:
  val Any: TimeStep = None
  val Minute: TimeStep = Some(60_000_000_000L)

  def every(duration: Duration): TimeStep =
    require(!duration.isZero && !duration.isNegative, "time step must be positive")
    val nanos =
      try duration.toNanos
      catch
        case _: ArithmeticException =>
          throw new IllegalArgumentException("time step exceeds supported nanoseconds")
    Some(nanos)

  extension (step: TimeStep)
    def nanoseconds: Option[Long] = step

    def htmlValue: String =
      step.fold("any")(nanos =>
        new java.math.BigDecimal(nanos).movePointLeft(9).stripTrailingZeros.toPlainString
      )

    def needsTextInput: Boolean = step.exists(_ % 1_000_000L != 0L)

enum TimeDraftError:
  case Invalid
  case BeforeMinimum(minimum: LocalTime)
  case AfterMaximum(maximum: LocalTime)
  case OutsideOvernightRange(minimum: LocalTime, maximum: LocalTime)
  case StepMismatch(intervalNanoseconds: Long, base: LocalTime)

  def atField(field: String): ValidationError.Field =
    this match
      case Invalid => ValidationError.Field(field, ValidationCode.InvalidTime)
      case BeforeMinimum(minimum) =>
        ValidationError.Field(
          field,
          ValidationCode.TimeBeforeMinimum,
          ValidationCode.TimeBeforeMinimum.args("min" -> minimum.toString)
        )
      case AfterMaximum(maximum) =>
        ValidationError.Field(
          field,
          ValidationCode.TimeAfterMaximum,
          ValidationCode.TimeAfterMaximum.args("max" -> maximum.toString)
        )
      case OutsideOvernightRange(minimum, maximum) =>
        ValidationError.Field(
          field,
          ValidationCode.TimeOutsideOvernightRange,
          ValidationCode.TimeOutsideOvernightRange.args(
            "min" -> minimum.toString,
            "max" -> maximum.toString
          )
        )
      case StepMismatch(intervalNanoseconds, base) =>
        ValidationError.Field(
          field,
          ValidationCode.TimeStepMismatch,
          ValidationCode.TimeStepMismatch.args(
            "step" -> BigDecimal(BigInt(intervalNanoseconds), 9),
            "base" -> base.toString
          )
        )

/** Inclusive periodic bounds and an exact step based on min, or midnight without min. */
final case class TimeRules(
    min: Option[LocalTime] = None,
    max: Option[LocalTime] = None,
    step: TimeStep = TimeStep.Any
):
  def needsTextInput: Boolean =
    step.needsTextInput ||
      min.exists(_.getNano % 1_000_000 != 0) ||
      max.exists(_.getNano % 1_000_000 != 0)

  private[marcel] def failure(value: LocalTime): Option[TimeDraftError] =
    val rangeFailure = (min, max) match
      case (Some(minimum), Some(maximum)) if minimum.isAfter(maximum) =>
        Option.when(value.isBefore(minimum) && value.isAfter(maximum))(
          TimeDraftError.OutsideOvernightRange(minimum, maximum)
        )
      case _ =>
        min
          .filter(value.isBefore)
          .map(TimeDraftError.BeforeMinimum.apply)
          .orElse(max.filter(value.isAfter).map(TimeDraftError.AfterMaximum.apply))
    rangeFailure.orElse(
      step.nanoseconds.flatMap { nanos =>
        val base = min.getOrElse(LocalTime.MIDNIGHT).toNanoOfDay
        Option.when((value.toNanoOfDay - base) % nanos != 0L)(
          TimeDraftError.StepMismatch(nanos, min.getOrElse(LocalTime.MIDNIGHT))
        )
      }
    )

enum TimeDraft:
  case Native(text: String)
  case NativeEditing(text: String, renderedRules: TimeRules)
  case Text(text: String)
  case TextEditing(text: String)
  case NativeBadInput(renderedRules: TimeRules)

  def raw: String = this match
    case Native(value) => value
    case NativeEditing(value, _) => value
    case Text(value) => value
    case TextEditing(value) => value
    case NativeBadInput(_) => ""

  def hasBadInput: Boolean = this match
    case NativeBadInput(_) => true
    case _ => false

  private[marcel] def shouldPreserveNativeDom: Boolean = this match
    case NativeEditing(_, _) | NativeBadInput(_) => true
    case _ => false

  def shouldUseTextInput: Boolean = this match
    case Text(_) => true
    case TextEditing(_) => true
    case Native(raw) => !TimeDraft.isNativeCompatible(raw)
    case NativeEditing(_, _) => false
    case NativeBadInput(_) => false

  private[marcel] def editingMode: Option[TimeEditingMode] = this match
    case NativeEditing(_, renderedRules) => Some(TimeEditingMode.Native(renderedRules))
    case NativeBadInput(renderedRules) => Some(TimeEditingMode.Native(renderedRules))
    case Text(_) => Some(TimeEditingMode.Text)
    case TextEditing(_) => Some(TimeEditingMode.TextEditing)
    case Native(_) => None

  def parse(rules: TimeRules = TimeRules()): Either[TimeDraftError, Option[LocalTime]] =
    this match
      case NativeBadInput(_) => Left(TimeDraftError.Invalid)
      case Native(raw) => TimeDraft.parseRaw(raw, rules)
      case NativeEditing(raw, _) => TimeDraft.parseRaw(raw, rules)
      case Text(raw) => TimeDraft.parseRaw(raw, rules)
      case TextEditing(raw) => TimeDraft.parseRaw(raw, rules)

private[marcel] enum TimeEditingMode:
  case Native(renderedRules: TimeRules)
  case Text
  case TextEditing

private[marcel] enum TimeControlKind:
  case Native, Text, NativeDowngradedToText

object TimeDraft:
  val empty: TimeDraft = Native("")

  def fromValue(value: Option[LocalTime]): TimeDraft =
    fromRaw(value.fold("")(LocalTimeWire.format))

  private[marcel] def fromRaw(raw: String): TimeDraft =
    if isNativeCompatible(raw) then Native(raw) else Text(raw)

  private[marcel] def fromInput(
      raw: String,
      hasBadInput: Boolean,
      controlKind: TimeControlKind,
      action: TemporalInputAction,
      renderedRules: TimeRules
  ): TimeDraft =
    if hasBadInput then NativeBadInput(renderedRules)
    else if controlKind == TimeControlKind.NativeDowngradedToText then TextEditing(raw)
    else if controlKind == TimeControlKind.Text &&
      !(action == TemporalInputAction.Validate && isNativeCompatible(raw))
    then Text(raw)
    else if action == TemporalInputAction.Validate then Native(raw)
    else NativeEditing(raw, renderedRules)

  private def parseRaw(
      raw: String,
      rules: TimeRules
  ): Either[TimeDraftError, Option[LocalTime]] =
    val value = raw.strip
    if value.isEmpty then Right(None)
    else
      LocalTimeWire.parse(value).toRight(TimeDraftError.Invalid).flatMap { time =>
        rules.failure(time).toLeft(Some(time))
      }

  private[marcel] def isNativeCompatible(raw: String): Boolean =
    if raw.isEmpty then true
    else
      LocalTimeWire.parse(raw).exists { time =>
        val dot = raw.lastIndexOf('.')
        (dot < 0 || raw.length - dot - 1 <= 3) && time.getNano % 1_000_000 == 0
      }
