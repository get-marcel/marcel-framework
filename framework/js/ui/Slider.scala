package marcel.ui

import marcel.forms.{ValidationCode, ValidationError}
import marcel.ui.Internal.{boolAttr, nonEmptyAttr}
import org.scalajs.dom
import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum SliderError:
  case Missing, Invalid, BelowMinimum, AboveMaximum, StepMismatch

  def atField(field: String): ValidationError.Field =
    this match
      case Missing => ValidationError.Field(field, ValidationCode.RequiredFieldMissing)
      case Invalid => ValidationError.Field(field, ValidationCode.TypeMismatch)
      case BelowMinimum | AboveMaximum | StepMismatch =>
        ValidationError.Field(field, ValidationCode.InvalidSliderValue)

/** Native range rules reject nonfinite or reversed bounds and nonpositive steps. */
final case class SliderRules private (min: Double, max: Double, step: Double)

object SliderRules:
  def apply(min: Double = 0, max: Double = 100, step: Double = 1): SliderRules =
    require(min.isFinite, "Slider min must be finite")
    require(max.isFinite, "Slider max must be finite")
    require(min <= max, "Slider min must not exceed max")
    require(step.isFinite && step > 0, "Slider step must be positive and finite")
    new SliderRules(min, max, step)

  private[marcel] def format(value: Double): String =
    if value >= Long.MinValue.toDouble && value <= Long.MaxValue.toDouble &&
      value == value.toLong.toDouble
    then value.toLong.toString
    else value.toString

  private[marcel] def result(
      raw: Option[String],
      hasBadInput: Boolean,
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  ): Either[SliderError, Double] =
    if hasBadInput then Left(SliderError.Invalid)
    else
      raw match
        case None | Some("") => Left(SliderError.Missing)
        case Some(text) =>
          text.toDoubleOption.filter(_.isFinite) match
            case None => Left(SliderError.Invalid)
            case Some(value) if value < rules.min => Left(SliderError.BelowMinimum)
            case Some(value) if value > rules.max => Left(SliderError.AboveMaximum)
            case Some(value) if evaluator.normalized(value, rules) != value =>
              Left(SliderError.StepMismatch)
            case Some(value) => Right(value)

  private[marcel] def display(
      raw: Option[String],
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  ): Double =
    raw.flatMap(_.toDoubleOption).filter(_.isFinite) match
      case Some(value) => evaluator.normalized(value, rules)
      case None => evaluator.nativeDefault(rules)

/** Results must be stable for repeated evaluations of the same value and rules. */
trait SliderRangeEvaluator:
  /** The range value chosen when no candidate exists under valid author rules. */
  def nativeDefault(rules: SliderRules): Double

  /** The numeric value a native range displays for this candidate and rules. */
  def normalized(value: Double, rules: SliderRules): Double

object SliderRangeEvaluator:
  /** Requires a browser DOM whenever a range value is evaluated. */
  val browser: SliderRangeEvaluator = new SliderRangeEvaluator:
    def nativeDefault(rules: SliderRules): Double =
      val input = dom.document.createElement("input").asInstanceOf[dom.HTMLInputElement]
      // Set constraints before type for native default rounding.
      input.min = SliderRules.format(rules.min)
      input.max = SliderRules.format(rules.max)
      input.step = SliderRules.format(rules.step)
      input.`type` = "range"
      input.valueAsNumber

    def normalized(value: Double, rules: SliderRules): Double =
      val input = dom.document.createElement("input").asInstanceOf[dom.HTMLInputElement]
      // Set type before value so the browser normalizes the candidate.
      input.`type` = "range"
      input.min = SliderRules.format(rules.min)
      input.max = SliderRules.format(rules.max)
      input.step = SliderRules.format(rules.step)
      input.value = value.toString
      input.valueAsNumber

/** Key releases outside range navigation produce `Ignored`. */
enum SliderObservation:
  case Ignored
  case Selected(raw: String, hasBadInput: Boolean)

/** Holds the original candidate across rule changes, including native rejection evidence. */
final class SliderSelection private (
    val rules: SliderRules,
    private val raw: Option[String],
    private val hasBadInput: Boolean,
    private val evaluator: SliderRangeEvaluator
):
  /** The exact current selection, or a recoverable error under current rules. */
  def result: Either[SliderError, Double] =
    SliderRules.result(raw, hasBadInput, rules, evaluator)

  /** Apply a native observation to this current selection. A same-value valid event is a no-op. */
  def updated(observation: SliderObservation): SliderSelection = observation match
    case SliderObservation.Ignored => this
    case SliderObservation.Selected(nextRaw, hasNextBadInput) =>
      val current = result
      if !hasNextBadInput && current.isRight &&
        current == SliderRules.result(Some(nextRaw), false, rules, evaluator)
      then this
      else new SliderSelection(rules, Some(nextRaw), hasNextBadInput, evaluator)

  /** Keep the original candidate when rules change; the visible thumb may differ. */
  def withRules(nextRules: SliderRules): SliderSelection =
    new SliderSelection(nextRules, raw, hasBadInput, evaluator)

  private[ui] def displayValue: Double = SliderRules.display(raw, rules, evaluator)

  override def equals(other: Any): Boolean = other match
    case that: SliderSelection =>
      rules == that.rules && raw == that.raw && hasBadInput == that.hasBadInput &&
      (evaluator eq that.evaluator)
    case _ => false

  override def hashCode(): Int = (rules, raw, hasBadInput, evaluator).hashCode

object SliderSelection:
  /** Capture the initial native default; later rule changes do not reseed it. */
  def initial(rules: SliderRules, evaluator: SliderRangeEvaluator): SliderSelection =
    from(evaluator.nativeDefault(rules), rules, evaluator)

  /** Keep a supplied value even if it is invalid under these rules. */
  def from(
      value: Double,
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  ): SliderSelection =
    new SliderSelection(rules, Some(value.toString), false, evaluator)

  private[marcel] def fromRaw(
      raw: Option[String],
      hasBadInput: Boolean,
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  ): SliderSelection = new SliderSelection(rules, raw, hasBadInput, evaluator)

/** A required, single-thumb native range. Apply observations to the current selection.
  *
  * ```scala
  * val range = SliderRangeEvaluator.browser
  * case class Model(level: SliderSelection)
  * val initial = Model(SliderSelection.initial(SliderRules(0, 100, 5), range))
  * enum Msg:
  *   case LevelChanged(observation: SliderObservation)
  *
  * def update(model: Model, observation: SliderObservation): Model =
  *   model.copy(level = model.level.updated(observation))
  *
  * Slider(
  *   model.level,
  *   Msg.LevelChanged.apply,
  *   elemId = "level",
  *   attrs = List(attribute("aria-label", t(Copy.level)))
  * )
  * ```
  */
object Slider:
  private val base =
    "h-2 w-full cursor-pointer touch-none select-none appearance-none rounded-full " +
      "bg-muted accent-primary transition-[color,box-shadow] " +
      "focus-visible:outline-none focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:cursor-not-allowed disabled:opacity-50"

  private def observation(event: dom.Event): SliderObservation =
    val input = event.target.asInstanceOf[dom.HTMLInputElement]
    SliderObservation.Selected(input.value, Internal.hasBadInput(input))

  private def isSelectionKey(key: String): Boolean =
    key == "ArrowLeft" || key == "ArrowRight" || key == "ArrowUp" ||
      key == "ArrowDown" || key == "Home" || key == "End" ||
      key == "PageUp" || key == "PageDown"

  private[ui] def render[M](
      rules: SliderRules,
      displayValue: Double,
      onInput: SliderObservation => M,
      elemId: String,
      name: String,
      isDisabled: Boolean,
      cls: String,
      attrs: List[Attr[M]]
  ): Html[M] =
    val classes = s"$base $cls"
    input(
      (attrs ++ List(
        _class := ClassNames(classes),
        `type` := "range",
        attribute("data-slot", "slider"),
        attribute("min", SliderRules.format(rules.min)),
        attribute("max", SliderRules.format(rules.max)),
        attribute("step", SliderRules.format(rules.step)),
        attribute("value", SliderRules.format(displayValue)),
        // Tyrian patches attributes and properties independently; own both.
        property("type", "range"),
        property("min", SliderRules.format(rules.min)),
        property("max", SliderRules.format(rules.max)),
        property("step", SliderRules.format(rules.step)),
        Html.value := SliderRules.format(displayValue)
      ) ++ nonEmptyAttr(name)(Html.name := _) ++ nonEmptyAttr(elemId)(id := _) ++
        boolAttr(isDisabled, "disabled") ++ List(
          onEvent(
            "input",
            (event: dom.Event) => onInput(observation(event))
          ).noPreventDefault.noStopPropagation,
          onEvent(
            "click",
            (event: dom.Event) => onInput(observation(event))
          ).noPreventDefault.noStopPropagation,
          onEvent(
            "keyup",
            (event: dom.KeyboardEvent) =>
              if isSelectionKey(event.key) then onInput(observation(event))
              else onInput(SliderObservation.Ignored)
          ).noPreventDefault.noStopPropagation
        ))*
      // Remount so Tyrian cannot reuse a thumb clamped under previous rules.
    ).setKey(s"${rules.min}:${rules.max}:${rules.step}")

  /** A nonempty `elemId` links the translated field alert to this control. */
  def apply[M](
      selection: SliderSelection,
      onInput: SliderObservation => M,
      elemId: String,
      name: String = "",
      isDisabled: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    require(elemId.nonEmpty, "Slider elemId must be non-empty")
    val field = if name.nonEmpty then name else elemId
    val errors = selection.result.left.toOption.map(_.atField(field)).toList
    div(
      render(
        selection.rules,
        selection.displayValue,
        onInput,
        elemId,
        name,
        isDisabled,
        cls,
        FormUi.fieldErrorAttrs(elemId, errors) ++ attrs
      ),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )
