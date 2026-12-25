package marcel.ui

import marcel.core.NumberKind
import marcel.forms.{
  FieldConstraint,
  NumberDraft,
  NumberInputError,
  ValidationCode,
  ValidationError
}
import marcel.sync.InputRevision
import org.scalajs.dom
import tyrian.*
import tyrian.Html.*

enum NumberStep:
  case Any
  case Fixed(value: Double)

/** The native `min`, `max` and `step` attributes. They guide the browser's editor and never
  * validate: a command form's rules come from its schema.
  */
final case class NumberHints(
    min: Option[Double] = None,
    max: Option[Double] = None,
    step: NumberStep = NumberStep.Fixed(1)
):
  require(min.forall(_.isFinite), "Number min must be finite")
  require(max.forall(_.isFinite), "Number max must be finite")
  step match
    case NumberStep.Any => ()
    case NumberStep.Fixed(value) =>
      require(value.isFinite && value > 0, "Number step must be positive and finite")

object NumberHints:
  private[marcel] def of(kind: NumberKind, constraints: List[FieldConstraint]): NumberHints =
    val minimums = constraints.collect {
      case FieldConstraint.NonNegative => 0.0
      case FieldConstraint.Positive if kind == NumberKind.Integer => 1.0
      case FieldConstraint.Between(min, _) => min.toDouble
    }
    val maximums = constraints.collect { case FieldConstraint.Between(_, max) => max.toDouble }
    val step = kind match
      case NumberKind.Integer => NumberStep.Fixed(1)
      case NumberKind.Decimal => NumberStep.Any
    NumberHints(minimums.maxOption, maximums.minOption, step)

/** Native number editing stays quiet; blur and Enter validate. Apply events to the current owner.
  * Initialize with `State.empty`; replace or clear with `state.reset(value)` so a same-wire reset
  * also replaces the native editor. Number wire parsing is locale-independent; the browser owns
  * localized display and editing.
  *
  * ```scala
  * import marcel.ui.{NumberHints, NumberInput, NumberStep}
  * enum QuantityMsg:
  *   case Changed(event: NumberInput.Event)
  * val state = NumberInput.State.empty
  * val control = NumberInput(
  *   state,
  *   QuantityMsg.Changed.apply,
  *   elemId = "quantity",
  *   hints = NumberHints(step = NumberStep.Any)
  * )
  * val cleared = state.reset()
  * ```
  */
object NumberInput:
  enum Event:
    case Ignored
    case Edited(draft: NumberDraft)
    case Validated(draft: NumberDraft)
  final case class State(
      draft: NumberDraft,
      shouldValidate: Boolean,
      private[marcel] val revision: InputRevision = InputRevision()
  ):
    /** Unchanged valid observations retain feedback; genuine editing makes it quiet. */
    def updated(event: Event): State = event match
      case Event.Ignored => this
      case Event.Edited(next) =>
        if next == draft && !next.hasBadInput then this
        else copy(draft = next, shouldValidate = false)
      case Event.Validated(next) => copy(draft = next, shouldValidate = true)

    /** Explicit replacement also discards native provisional text with identical wire. */
    def reset(value: Option[BigDecimal] = None): State =
      copy(draft = NumberDraft.fromValue(value), shouldValidate = false, revision = revision.next)
  object State:
    val empty: State = State(NumberDraft.empty, false)

  def apply[M](
      state: State,
      onInput: Event => M,
      elemId: String,
      hints: NumberHints = NumberHints(),
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      name: String = "",
      ariaLabel: String = "",
      placeholder: String = "",
      cls: String = ""
  ): Html[M] =
    val errors =
      if !state.shouldValidate then Nil
      else failures(state.draft.parse(), elemId, isRequired)
    div(
      render(
        state.draft,
        state.revision,
        onInput,
        elemId,
        if name.isEmpty then elemId else name,
        hints,
        isRequired,
        isDisabled,
        FormUi.fieldErrorAttrs(elemId, errors),
        ariaLabel,
        placeholder,
        cls
      ),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )

  private def failures(
      result: Either[NumberInputError, Option[BigDecimal]],
      field: String,
      isRequired: Boolean
  ): List[ValidationError.Field] =
    result match
      case Left(error) => List(error.atField(field))
      case Right(None) if isRequired =>
        List(ValidationError.Field(field, ValidationCode.RequiredFieldMissing))
      case Right(_) => Nil

  private[ui] def render[M](
      draft: NumberDraft,
      revision: InputRevision,
      onInput: Event => M,
      elemId: String,
      name: String,
      hints: NumberHints,
      isRequired: Boolean,
      isDisabled: Boolean,
      attrs: List[Attr[M]],
      ariaLabel: String = "",
      placeholder: String = "",
      cls: String = ""
  ): Html[M] =
    def observation(event: dom.Event): NumberDraft =
      val input = event.target.asInstanceOf[dom.HTMLInputElement]
      NumberDraft.fromNative(input.value, Internal.hasBadInput(input))
    def shouldIgnore(event: dom.Event): Boolean =
      val input = event.target.asInstanceOf[dom.HTMLInputElement]
      val expectedKey = s"$elemId-number-$revision"
      !input.isConnected || input.getAttribute("data-number-revision") != expectedKey
    val ownKey = s"$elemId-number-$revision"
    val hintAttrs = hints.min.toList.map(value => attribute("min", value.toString)) ++
      hints.max.toList.map(value => attribute("max", value.toString)) ++
      List(
        attribute(
          "step",
          hints.step match
            case NumberStep.Any => "any"
            case NumberStep.Fixed(value) => value.toString
        )
      )
    val control = Input.render(
      slot = "number-input",
      inputTypeWire = "number",
      placeholder = placeholder,
      name = name,
      elemId = elemId,
      disabled = isDisabled,
      required = isRequired,
      boundValue = Option.unless(draft.hasBadInput)(draft.raw),
      cls = cls,
      onInput = None,
      attrs = attrs ++ marcel.ui.Internal.nonEmptyAttr(ariaLabel)(
        attribute("aria-label", _)
      ) ++ hintAttrs ++ List(
        attribute("data-number-revision", ownKey),
        onEvent(
          "input",
          (event: dom.Event) =>
            onInput(if shouldIgnore(event) then Event.Ignored else Event.Edited(observation(event)))
        ),
        onEvent(
          "blur",
          (event: dom.Event) =>
            onInput(
              if shouldIgnore(event) then Event.Ignored else Event.Validated(observation(event))
            )
        ),
        onEvent(
          "invalid",
          (event: dom.Event) =>
            onInput(
              if shouldIgnore(event) then Event.Ignored else Event.Validated(observation(event))
            )
        ).noPreventDefault,
        onEvent(
          "keydown",
          (event: dom.KeyboardEvent) =>
            onInput(
              if shouldIgnore(event) || !Internal.isCommitKey(event)
              then Event.Ignored
              else Event.Validated(observation(event))
            )
        ).noPreventDefault.noStopPropagation,
        onEvent(
          "keyup",
          (event: dom.KeyboardEvent) =>
            onInput(
              if shouldIgnore(event) || !Internal.isEditKey(event)
              then Event.Ignored
              else Event.Edited(observation(event))
            )
        ).noPreventDefault.noStopPropagation
      )
    )
    span(_class := "contents")(control.setKey(ownKey)).setKey(s"$elemId-number")
