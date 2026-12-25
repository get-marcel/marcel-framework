package marcel.ui

import java.time.LocalTime
import marcel.forms.{
  TimeControlKind,
  TimeDraft,
  TimeDraftError,
  TimeRules,
  ValidationCode,
  ValidationError
}
import marcel.native.TemporalInputAction
import marcel.schema.LocalTimeWire
import marcel.sync.InputRevision
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Native time control with a preserved draft and translated inline errors.
  *
  * Keep `State` in the page model and apply each `Event` to its current value. Partial native
  * editing stays quiet until Enter, blur, or native validation; a text fallback holds values the
  * browser cannot show, including nanoseconds. Initialize with `State.initial`, replace through the
  * current state's `reset`, and call `validate` to show feedback without replacing the editor.
  * Recheck current `TimeRules` before using a value.
  *
  * ```scala
  * import java.time.LocalTime
  * import marcel.forms.TimeRules
  *
  * case class Model(startsAt: TimeInput.State = TimeInput.State.initial())
  * enum Msg:
  *   case StartsAtChanged(event: TimeInput.Event)
  *
  * def update(model: Model, event: TimeInput.Event): Model =
  *   model.copy(startsAt = model.startsAt.updated(event))
  *
  * TimeInput(
  *   value = model.startsAt,
  *   onChange = Msg.StartsAtChanged.apply,
  *   elemId = "starts-at",
  *   rules = TimeRules(min = Some(LocalTime.of(8, 0))),
  *   isRequired = true
  * )
  * ```
  */
object TimeInput:
  final class Observation private[marcel] (
      private[marcel] val raw: String,
      private[marcel] val hasBadInput: Boolean,
      private[marcel] val controlKind: TimeControlKind,
      private[marcel] val renderedRules: TimeRules,
      private[marcel] val renderedRevision: InputRevision
  )

  object Observation:
    private[marcel] def apply(
        raw: String,
        hasBadInput: Boolean,
        controlKind: TimeControlKind,
        renderedRules: TimeRules,
        renderedRevision: InputRevision
    ): Observation =
      new Observation(raw, hasBadInput, controlKind, renderedRules, renderedRevision)

  /** Browser event reduced by the current standalone or Form owner. */
  enum Event:
    case Edited(observation: Observation)
    case Focused(observation: Observation)
    case Validated(observation: Observation)
    case Ignored

  final class State private (
      val draft: TimeDraft,
      val shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision
  ):
    private def present(nextDraft: TimeDraft, shouldShowErrors: Boolean): State =
      new State(nextDraft, shouldShowErrors, inputRevision)

    /** Replace the current editor, even for an equal draft, and hide validation feedback. */
    def reset(draft: TimeDraft = TimeDraft.empty): State =
      new State(draft, false, inputRevision.next)

    /** Show feedback for the current draft under the rules passed to the control. */
    def validate: State = present(draft, true)

    /** Apply an observation from the current editor; superseded observations leave it unchanged. */
    def updated(event: Event): State =
      if !isCurrent(event, inputRevision) then this
      else
        event match
          case Event.Ignored => this
          case Event.Edited(_) =>
            val updated = TimeInput.updatedDraft(draft, event)
            if updated.raw == draft.raw && updated.hasBadInput == draft.hasBadInput then
              present(updated, shouldValidate)
            else present(updated, false)
          case Event.Focused(_) =>
            present(TimeInput.updatedDraft(draft, event), shouldValidate)
          case Event.Validated(_) =>
            present(TimeInput.updatedDraft(draft, event), true)

    override def toString: String = s"State($draft,$shouldValidate)"

  object State:
    /** Initialize an editor once; use the current state's `reset` for replacement. */
    def initial(draft: TimeDraft = TimeDraft.empty): State =
      new State(draft, false, InputRevision())

  private[marcel] def isCurrent(event: Event, revision: InputRevision): Boolean =
    event match
      case Event.Ignored => true
      case Event.Edited(observation) => observation.renderedRevision == revision
      case Event.Focused(observation) => observation.renderedRevision == revision
      case Event.Validated(observation) => observation.renderedRevision == revision

  /** Parse strict ISO time without a UI step restriction. */
  def parse(raw: String): Either[TimeDraftError, Option[LocalTime]] =
    TimeDraft.fromRaw(raw).parse()

  private[marcel] def updatedDraft(current: TimeDraft, event: Event): TimeDraft =
    event match
      case Event.Ignored => current
      case Event.Edited(observation) =>
        TimeDraft.fromInput(
          observation.raw,
          observation.hasBadInput,
          observation.controlKind,
          TemporalInputAction.Edit,
          observation.renderedRules
        )
      case Event.Focused(observation) =>
        if observation.raw != current.raw || observation.hasBadInput != current.hasBadInput then
          current
        else
          TimeDraft.fromInput(
            current.raw,
            current.hasBadInput,
            observation.controlKind,
            TemporalInputAction.Focus,
            observation.renderedRules
          )
      case Event.Validated(observation) =>
        val isStaleEmptyDom =
          observation.raw.isEmpty && !observation.hasBadInput &&
            (current.hasBadInput || current.raw.nonEmpty)
        if isStaleEmptyDom then current
        else
          TimeDraft.fromInput(
            observation.raw,
            observation.hasBadInput,
            observation.controlKind,
            TemporalInputAction.Validate,
            observation.renderedRules
          )

  def apply[M](
      value: State,
      onChange: Event => M,
      elemId: String,
      rules: TimeRules = TimeRules(),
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
        value.draft.parse(rules) match
          case Left(error) => List(error.atField(field))
          case Right(None) if isRequired =>
            List(ValidationError.Field(field, ValidationCode.RequiredFieldMissing))
          case Right(_) => Nil
    div(
      render(
        value.draft,
        value.inputRevision,
        onChange,
        elemId,
        rules,
        isRequired,
        isDisabled,
        name,
        ariaLabel,
        cls,
        FormUi.fieldErrorAttrs(elemId, errors) ++ attrs
      ),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )

  private[ui] def render[M](
      value: TimeDraft,
      inputRevision: InputRevision,
      onChange: Event => M,
      elemId: String,
      rules: TimeRules,
      isRequired: Boolean,
      isDisabled: Boolean,
      name: String,
      ariaLabel: String,
      cls: String,
      attrs: List[Attr[M]]
  ): Html[M] =
    def isRuleAttr(name: String): Boolean =
      name.equalsIgnoreCase("min") || name.equalsIgnoreCase("max") || name.equalsIgnoreCase("step")
    val hasConflictingAttr = attrs.exists {
      case Attribute(name, _) => isRuleAttr(name)
      case NamedAttribute(name) => isRuleAttr(name)
      case property: Property => isRuleAttr(property.name)
      case _ => false
    }
    require(
      !hasConflictingAttr,
      "TimeInput attrs must not set min, max, or step; configure TimeRules instead"
    )
    val shouldUseTextInput = value match
      case TimeDraft.NativeEditing(_, _) | TimeDraft.NativeBadInput(_) => false
      case TimeDraft.Text(_) | TimeDraft.TextEditing(_) => true
      case TimeDraft.Native(_) => value.shouldUseTextInput || rules.needsTextInput
    val wasNativeDowngraded = value match
      case TimeDraft.TextEditing(_) => true
      case _ => false
    val shouldKeepNativeKey = !shouldUseTextInput || wasNativeDowngraded
    val renderedRules = value match
      case TimeDraft.NativeEditing(_, snapshot) => snapshot
      case TimeDraft.NativeBadInput(snapshot) => snapshot
      case _ => rules
    val typedAttrs =
      renderedRules.min.toList.map(bound => attribute("min", LocalTimeWire.format(bound))) ++
        renderedRules.max.toList.map(bound => attribute("max", LocalTimeWire.format(bound))) ++
        List(attribute("step", renderedRules.step.htmlValue))
    val nativeEditingValue = value match
      case TimeDraft.NativeEditing(raw, _) if raw.nonEmpty => List(attribute("value", raw))
      case _ => Nil
    val nativeStepBase =
      if renderedRules.min.isEmpty && renderedRules.step.nanoseconds.nonEmpty then
        List(attribute("min", "00:00"))
      else Nil
    val control = NativeTemporalInput.render(
      inputTypeWire = if shouldUseTextInput then "text" else "time",
      slot = "time-input",
      boundValue = Option.unless(value.shouldPreserveNativeDom)(value.raw),
      onChange = change =>
        val observation = Observation(
          change.raw,
          change.hasBadInput,
          if !change.isTextInput then TimeControlKind.Native
          else if shouldKeepNativeKey then TimeControlKind.NativeDowngradedToText
          else TimeControlKind.Text,
          renderedRules,
          inputRevision
        )
        onChange(change.action match
          case TemporalInputAction.Edit => Event.Edited(observation)
          case TemporalInputAction.Focus => Event.Focused(observation)
          case TemporalInputAction.Validate => Event.Validated(observation)
          case TemporalInputAction.Ignore => Event.Ignored)
      ,
      name = name,
      elemId = elemId,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldValidateOnBlur = true,
      shouldCaptureEditingOnFocus = true,
      shouldValidateOnEnter = true,
      shouldObserveNativeKeyUp = true,
      cls = cls,
      attrs = attrs ++ typedAttrs ++ nativeStepBase ++ nativeEditingValue
    )
    control.setKey(
      s"$elemId-${if shouldKeepNativeKey then "time-native" else "time-text"}-$inputRevision"
    )
