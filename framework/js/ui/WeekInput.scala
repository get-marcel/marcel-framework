package marcel.ui

import marcel.forms.{ValidationCode, ValidationError, WeekDraft}
import marcel.native.TemporalInputAction
import marcel.sync.InputRevision
import marcel.values.{YearWeek, YearWeekError}
import tyrian.*
import tyrian.Html.*

/** Native ISO week editor with translated errors and retained incomplete editing. Apply events to
  * the current State, or use FormUi.week and setWeekInput in command forms. Enter and blur
  * validate; reset replaces native editing state. Supplied attributes belong to the input inside a
  * stable span.contents wrapper. Accepted raw values render canonically.
  */
object WeekInput:
  /** `Edited` stays quiet; `Validated` shows errors; `Ignored` changes nothing. Apply events to the
    * current owner, including callbacks from an earlier render.
    */
  enum Event:
    case Ignored
    case Edited(draft: WeekDraft)
    case Validated(draft: WeekDraft)

  final case class State(
      draft: WeekDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    /** Replace the current value and native editing state. An omitted value clears the control. */
    def reset(value: Option[YearWeek] = None): State =
      copy(
        draft = WeekDraft.fromValue(value),
        shouldValidate = false,
        inputRevision = inputRevision.next
      )

    /** `Edited` keeps shown errors only when it repeats a draft without native bad input.
      * Validation preserves equivalent values and invalid state observed as empty. Editing and
      * reset can replace them.
      */
    def updated(event: Event): State =
      event match
        case Event.Ignored => this
        case Event.Edited(nextDraft) =>
          if nextDraft == draft && !nextDraft.hasBadInput then this
          else copy(draft = nextDraft, shouldValidate = false)
        case Event.Validated(nextDraft) =>
          copy(draft = draft.onValidation(nextDraft), shouldValidate = true)

  object State:
    val empty: State = State(WeekDraft.empty, shouldValidate = false)

  /** Parses an ISO `yyyy-Www` wire value.
    *
    * Empty input returns `Right(None)`. A malformed week returns `Left(YearWeekError.Invalid)`.
    * Parsing is locale-independent.
    */
  def parse(raw: String): Either[YearWeekError, Option[YearWeek]] =
    WeekDraft.Raw(raw).parse()

  def apply[M](
      value: State,
      onChange: Event => M,
      elemId: String,
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      name: String = "",
      ariaLabel: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val field = if name.nonEmpty then name else elemId
    val errors =
      if !value.shouldValidate then Nil
      else
        value.draft.parse() match
          case Left(error) => List(error.atField(field))
          case Right(None) if isRequired =>
            List(ValidationError.Field(field, ValidationCode.RequiredFieldMissing))
          case Right(_) => Nil
    div(
      render(
        value = value.draft,
        inputRevision = value.inputRevision,
        onChange = onChange,
        isRequired = isRequired,
        isDisabled = isDisabled,
        name = name,
        elemId = elemId,
        ariaLabel = ariaLabel,
        cls = cls,
        attrs = FormUi.fieldErrorAttrs(elemId, errors) ++ attrs
      ),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )

  private[ui] def render[M](
      value: WeekDraft,
      inputRevision: InputRevision,
      onChange: Event => M,
      isRequired: Boolean,
      isDisabled: Boolean,
      name: String,
      elemId: String,
      ariaLabel: String,
      cls: String,
      attrs: List[Attr[M]]
  ): Html[M] =
    val control = NativeTemporalInput.render(
      slot = "week-input",
      inputTypeWire = "week",
      boundValue = Option.unless(value.hasBadInput)(
        value.parse().fold(_ => value.raw, _.fold("")(_.toString))
      ),
      onChange = change =>
        onChange(change.action match
          case TemporalInputAction.Ignore => Event.Ignored
          case TemporalInputAction.Edit =>
            Event.Edited(WeekDraft.fromNative(change.raw, change.hasBadInput))
          case TemporalInputAction.Validate =>
            Event.Validated(WeekDraft.fromNative(change.raw, change.hasBadInput))
          case TemporalInputAction.Focus => Event.Ignored),
      name = name,
      elemId = elemId,
      isDisabled = isDisabled,
      isRequired = isRequired,
      shouldValidateOnBlur = true,
      shouldCaptureEditingOnFocus = false,
      shouldValidateOnEnter = true,
      shouldObserveNativeKeyUp = true,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = attrs
    )
    span(_class := "contents")(
      control.setKey(s"$elemId-week-$inputRevision")
    ).setKey(s"$elemId-week")
