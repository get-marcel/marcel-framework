package marcel.ui

import java.time.{Instant, LocalDate, YearMonth}
import marcel.forms.{
  DateBounds,
  DateDraft,
  DateDraftError,
  DateTimeDraft,
  DateTimeDraftError,
  MonthBounds,
  MonthDraft,
  MonthDraftError,
  MonthWire,
  ValidationCode,
  ValidationError
}
import marcel.native.TemporalInputAction
import marcel.sync.InputRevision
import marcel.ui.Internal.{isNativeRequired, nonEmptyAttr}
import org.scalajs.dom
import tyrian.*
import tyrian.Html
import tyrian.Html.*

private[ui] object NativeTemporalInput:
  final case class Change(
      raw: String,
      hasBadInput: Boolean,
      action: TemporalInputAction,
      isTextInput: Boolean
  )

  private def nativeValue(event: dom.Event): (String, Boolean, Boolean) =
    val input = event.target.asInstanceOf[dom.HTMLInputElement]
    (input.value, Internal.hasBadInput(input), input.`type` == "text")

  def textGate[M](isText: Boolean, isRejected: Boolean): List[Attr[M]] =
    if isText && isRejected then List(attribute("pattern", "(?!)")) else Nil

  // Native required checks accept whitespace that the parser treats as empty.
  def shouldRejectSubmit[E, V](
      parsed: Either[E, Option[V]],
      isRequired: Boolean,
      raw: String
  ): Boolean =
    parsed match
      case Left(_) => true
      case Right(None) => isRequired && raw.nonEmpty
      case Right(Some(_)) => false

  def render[M](
      inputTypeWire: String,
      slot: String,
      boundValue: Option[String],
      onChange: Change => M,
      name: String,
      elemId: String,
      ariaLabel: String,
      isRequired: Boolean,
      isDisabled: Boolean,
      shouldValidateOnBlur: Boolean,
      shouldCaptureEditingOnFocus: Boolean,
      shouldValidateOnEnter: Boolean,
      shouldObserveNativeKeyUp: Boolean,
      cls: String,
      attrs: List[Attr[M]]
  ): Html[M] =
    val temporalAttrs: List[Attr[M]] = nonEmptyAttr(ariaLabel)(attribute("aria-label", _))
    Input.render(
      slot = slot,
      inputTypeWire = inputTypeWire,
      placeholder = "",
      name = name,
      elemId = elemId,
      disabled = isDisabled,
      required = isRequired,
      boundValue = boundValue,
      cls = cls,
      onInput = None,
      attrs = temporalAttrs ++ attrs ++ Option
        .when(shouldCaptureEditingOnFocus)(
          onEvent(
            "focus",
            (event: dom.Event) =>
              val (raw, hasBadInput, isTextInput) = nativeValue(event)
              onChange(Change(raw, hasBadInput, TemporalInputAction.Focus, isTextInput))
          )
        )
        .toList ++ Option
        .when(shouldValidateOnEnter)(
          onEvent(
            "keydown",
            (event: dom.KeyboardEvent) =>
              if Internal.isCommitKey(event) then
                val (raw, hasBadInput, isTextInput) = nativeValue(event)
                onChange(Change(raw, hasBadInput, TemporalInputAction.Validate, isTextInput))
              else onChange(Change("", false, TemporalInputAction.Ignore, false))
          ).noPreventDefault.noStopPropagation
        )
        .toList ++ Option
        .when(shouldObserveNativeKeyUp)(
          onEvent(
            "keyup",
            (event: dom.KeyboardEvent) =>
              if Internal.isEditKey(event) then
                val (raw, hasBadInput, isTextInput) = nativeValue(event)
                if isTextInput then onChange(Change("", false, TemporalInputAction.Ignore, false))
                else onChange(Change(raw, hasBadInput, TemporalInputAction.Edit, false))
              else onChange(Change("", false, TemporalInputAction.Ignore, false))
          ).noPreventDefault.noStopPropagation
        )
        .toList ++ List(
        onEvent(
          "input",
          (event: dom.Event) =>
            val (raw, hasBadInput, isTextInput) = nativeValue(event)
            onChange(Change(raw, hasBadInput, TemporalInputAction.Edit, isTextInput))
        ),
        onEvent(
          "invalid",
          (event: dom.Event) =>
            val (raw, hasBadInput, isTextInput) = nativeValue(event)
            onChange(Change(raw, hasBadInput, TemporalInputAction.Validate, isTextInput))
        ).noPreventDefault
      ) ++ Option
        .when(shouldValidateOnBlur)(
          onEvent(
            "blur",
            (event: dom.Event) =>
              val (raw, hasBadInput, isTextInput) = nativeValue(event)
              onChange(Change(raw, hasBadInput, TemporalInputAction.Validate, isTextInput))
          )
        )
        .toList
    )

/** Native date control with translated inline errors and preserved browser editing state.
  *
  * Apply each `Event` to the current `State`. Native editing stays quiet; Enter and blur show
  * current required, date, and bounds failures. Command forms render `FormUi.date`, apply events
  * with `setDateInput`, and configure `withDateBounds`, which submit rechecks. Keep input handling
  * free of side effects because browsers emit provisional values per keystroke. Initialize with
  * `State.empty`; clear the current state with `state.reset()` or restore a date with
  * `state.reset(Some(initialDate))`. Command forms use `form.reset`. The native input sits inside a
  * stable `span.contents`; supplied attributes and the accessible id belong to the input. Use
  * `DatePicker` when the design needs a custom calendar; native dates have no placeholder. Declare
  * `dueDate = copy("Due date")` in `app.Copy` and include it in `Copy.definitions` for the
  * accessible name below.
  *
  * ```scala
  * import marcel.core.AppTime
  * import marcel.forms.DateBounds
  * import app.Copy
  * import marcel.i18n.t
  *
  * case class Model(dueDate: DateInput.State = DateInput.State.empty)
  * enum Msg:
  *   case DueDateChanged(event: DateInput.Event)
  *
  * def update(model: Model, event: DateInput.Event): Model =
  *   model.copy(dueDate = model.dueDate.updated(event))
  *
  * val bounds = DateBounds(max = Some(AppTime.today()))
  * DateInput(
  *   model.dueDate,
  *   Msg.DueDateChanged.apply,
  *   elemId = "due-date",
  *   ariaLabel = t(Copy.dueDate),
  *   bounds = bounds
  * )
  * ```
  */
object DateInput:
  /** `Edited` stays quiet; `Validated` shows errors; `Ignored` changes nothing. Apply events to the
    * current owner, including callbacks from an earlier render.
    */
  enum Event:
    case Ignored
    case Edited(draft: DateDraft)
    case Validated(draft: DateDraft)

  final case class State(
      draft: DateDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    /** Replace the current value and native editing state. An omitted value clears the control. */
    def reset(value: Option[LocalDate] = None): State =
      copy(
        draft = DateDraft.fromValue(value),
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
    val empty: State = State(DateDraft.empty, shouldValidate = false)

  /** Parses a strict ISO `yyyy-MM-dd` wire value.
    *
    * Empty input returns `Right(None)`. A malformed or impossible day returns
    * `Left(DateDraftError.Invalid)`. Parsing is locale-independent.
    */
  def parse(raw: String): Either[DateDraftError, Option[LocalDate]] =
    DateDraft.fromRaw(raw).parse()

  def apply[M](
      value: State,
      onChange: Event => M,
      elemId: String,
      bounds: DateBounds = DateBounds(),
      required: Boolean = false,
      disabled: Boolean = false,
      name: String = "",
      ariaLabel: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val field = if name.nonEmpty then name else elemId
    val errors =
      if !value.shouldValidate then Nil
      else
        value.draft.parse(bounds) match
          case Left(error) => List(error.atField(field))
          case Right(None) if isNativeRequired(required, attrs) =>
            List(ValidationError.Field(field, ValidationCode.RequiredFieldMissing))
          case Right(_) => Nil
    div(
      render(
        value = value.draft,
        inputRevision = value.inputRevision,
        onChange = onChange,
        bounds = bounds,
        required = required,
        disabled = disabled,
        name = name,
        elemId = elemId,
        ariaLabel = ariaLabel,
        cls = cls,
        attrs = FormUi.fieldErrorAttrs(elemId, errors) ++ attrs
      ),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )

  private[ui] def render[M](
      value: DateDraft,
      inputRevision: InputRevision,
      onChange: Event => M,
      bounds: DateBounds,
      required: Boolean,
      disabled: Boolean,
      name: String,
      elemId: String,
      ariaLabel: String,
      cls: String,
      attrs: List[Attr[M]]
  ): Html[M] =
    val isText = value.isTextPresented || DateDraft.isNativeRangeExcluded(bounds)
    def observed(change: NativeTemporalInput.Change): DateDraft =
      if change.isTextInput then DateDraft.Text(change.raw)
      else DateDraft.fromNative(change.raw, change.hasBadInput)
    val control = NativeTemporalInput.render(
      slot = "date-input",
      inputTypeWire = if isText then InputType.Text.wire else "date",
      boundValue = Option.unless(value.hasBadInput)(
        if isText then value.raw
        else value.parse().fold(_ => value.raw, _.fold("")(_.toString))
      ),
      onChange = change =>
        onChange(change.action match
          case TemporalInputAction.Ignore => Event.Ignored
          case TemporalInputAction.Edit => Event.Edited(observed(change))
          case TemporalInputAction.Validate => Event.Validated(observed(change).committed)
          case TemporalInputAction.Focus => Event.Ignored),
      name = name,
      elemId = elemId,
      isDisabled = disabled,
      isRequired = required,
      shouldValidateOnBlur = true,
      shouldCaptureEditingOnFocus = false,
      shouldValidateOnEnter = true,
      shouldObserveNativeKeyUp = true,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = bounds.min.flatMap(DateDraft.nativeWire).toList.map(attribute("min", _)) ++
        bounds.max.flatMap(DateDraft.nativeWire).toList.map(attribute("max", _)) ++
        attrs ++ NativeTemporalInput.textGate(
          isText,
          NativeTemporalInput.shouldRejectSubmit(
            value.parse(bounds),
            isNativeRequired(required, attrs),
            value.raw
          )
        )
    )
    span(_class := "contents")(
      control.setKey(s"$elemId-date-$inputRevision")
    ).setKey(s"$elemId-date")

/** Native month control with translated errors and preserved browser editing state.
  *
  * Apply each `Event` to the current `State`. Editing stays quiet; Enter and blur check current
  * required, month and bounds rules. Command forms use `FormUi.month`, `setMonthInput` and
  * `withMonthBounds`; submit also checks the complete record. Initialize with `State.empty` and
  * replace the current native value with `state.reset()` or `state.reset(Some(initialMonth))`.
  * Command forms use `form.reset`. The input sits inside a stable `span.contents`; supplied
  * attributes and accessible id belong to the input. Browsers without native support use strict ISO
  * `yyyy-MM` text. Use two `Select`s or a `DatePicker` for a custom month choice.
  *
  * ```scala
  * import java.time.YearMonth
  * import marcel.core.AppTime
  * import marcel.forms.MonthBounds
  *
  * case class Model(competence: MonthInput.State = MonthInput.State.empty)
  * enum Msg:
  *   case CompetenceChanged(event: MonthInput.Event)
  *
  * def update(model: Model, event: MonthInput.Event): Model =
  *   model.copy(competence = model.competence.updated(event))
  *
  * val currentMonth = YearMonth.from(AppTime.today())
  * MonthInput(
  *   value = model.competence,
  *   onChange = Msg.CompetenceChanged.apply,
  *   bounds = MonthBounds(max = Some(currentMonth)),
  *   elemId = "competence"
  * )
  * ```
  */
object MonthInput:
  /** `Edited` stays quiet; `Validated` shows errors; `Ignored` changes nothing. Apply events to the
    * current owner, including callbacks from an earlier render.
    */
  enum Event:
    case Ignored
    case Edited(draft: MonthDraft)
    case Validated(draft: MonthDraft)

  final case class State(
      draft: MonthDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    /** Replace the current value and native editing state. An omitted value clears the control. */
    def reset(value: Option[YearMonth] = None): State =
      copy(
        draft = MonthDraft.fromValue(value),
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
    val empty: State = State(MonthDraft.empty, shouldValidate = false)

  /** Parses ISO `yyyy-MM` text, where a negative year or one past 9999 carries its sign, as in
    * `-0001-06` or `+10000-06`. A year past 9999 may also omit `+`, as month editors write
    * `10000-06`.
    *
    * Surrounding whitespace is ignored and blank input returns `Right(None)`. A malformed month
    * returns `Left(MonthDraftError.Invalid)`. Parsing is locale-independent.
    */
  def parse(raw: String): Either[MonthDraftError, Option[YearMonth]] =
    MonthDraft.fromRaw(raw).parse()

  def apply[M](
      value: State,
      onChange: Event => M,
      elemId: String,
      bounds: MonthBounds = MonthBounds(),
      required: Boolean = false,
      disabled: Boolean = false,
      name: String = "",
      ariaLabel: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val field = if name.nonEmpty then name else elemId
    val errors =
      if !value.shouldValidate then Nil
      else
        value.draft.parse(bounds) match
          case Left(error) => List(error.atField(field))
          case Right(None) if isNativeRequired(required, attrs) =>
            List(ValidationError.Field(field, ValidationCode.RequiredFieldMissing))
          case Right(_) => Nil
    div(
      render(
        value = value.draft,
        inputRevision = value.inputRevision,
        onChange = onChange,
        bounds = bounds,
        required = required,
        disabled = disabled,
        name = name,
        elemId = elemId,
        ariaLabel = ariaLabel,
        cls = cls,
        attrs = FormUi.fieldErrorAttrs(elemId, errors) ++ attrs
      ),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )

  private[ui] def render[M](
      value: MonthDraft,
      inputRevision: InputRevision,
      onChange: Event => M,
      bounds: MonthBounds,
      required: Boolean,
      disabled: Boolean,
      name: String,
      elemId: String,
      ariaLabel: String,
      cls: String,
      attrs: List[Attr[M]]
  ): Html[M] =
    val isText = value.isTextPresented || MonthWire.isNativeRangeExcluded(bounds)
    def observed(change: NativeTemporalInput.Change): MonthDraft =
      if change.isTextInput then MonthDraft.Text(change.raw)
      else MonthDraft.fromNative(change.raw, change.hasBadInput)
    val control = NativeTemporalInput.render(
      slot = "month-input",
      inputTypeWire = if isText then InputType.Text.wire else "month",
      boundValue = Option.unless(value.hasBadInput)(
        if isText then value.raw
        else value.parse().fold(_ => value.raw, _.flatMap(MonthWire.native).getOrElse(""))
      ),
      onChange = change =>
        onChange(change.action match
          case TemporalInputAction.Ignore => Event.Ignored
          case TemporalInputAction.Edit => Event.Edited(observed(change))
          case TemporalInputAction.Validate => Event.Validated(observed(change).committed)
          case TemporalInputAction.Focus => Event.Ignored),
      name = name,
      elemId = elemId,
      isDisabled = disabled,
      isRequired = required,
      shouldValidateOnBlur = true,
      shouldCaptureEditingOnFocus = false,
      shouldValidateOnEnter = true,
      shouldObserveNativeKeyUp = true,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = bounds.min.flatMap(MonthWire.native).toList.map(attribute("min", _)) ++
        bounds.max.flatMap(MonthWire.native).toList.map(attribute("max", _)) ++
        attrs ++ NativeTemporalInput.textGate(
          isText,
          NativeTemporalInput.shouldRejectSubmit(
            value.parse(bounds),
            isNativeRequired(required, attrs),
            value.raw
          )
        )
    )
    span(_class := "contents")(
      control.setKey(s"$elemId-month-$inputRevision")
    ).setKey(s"$elemId-month")

/** Native date-and-time control for an `Instant`, entered and shown as local date and time in
  * `AppTime.zone`, with translated inline errors and preserved browser editing state.
  *
  * Apply each `Event` to the current `State`. Native editing stays quiet; Enter and blur show
  * current required and date-time failures. Command forms render `FormUi.dateTime` and apply events
  * with `setDateTimeInput`. Initialize with `State.empty`; clear with `state.reset()` or restore an
  * instant with `state.reset(Some(startsAt))`. The native input sits inside a stable
  * `span.contents`; supplied attributes and the accessible id belong to the input.
  *
  * ```scala
  * case class Model(startsAt: DateTimeInput.State = DateTimeInput.State.empty)
  * enum Msg:
  *   case StartsAtChanged(event: DateTimeInput.Event)
  *
  * def update(model: Model, event: DateTimeInput.Event): Model =
  *   model.copy(startsAt = model.startsAt.updated(event))
  *
  * DateTimeInput(model.startsAt, Msg.StartsAtChanged.apply, "starts-at", isRequired = true)
  * ```
  */
object DateTimeInput:
  /** `Edited` stays quiet; `Validated` shows errors; `Ignored` changes nothing. Apply events to the
    * current owner, including callbacks from an earlier render.
    */
  enum Event:
    case Ignored
    case Edited(draft: DateTimeDraft)
    case Validated(draft: DateTimeDraft)

  final case class State(
      draft: DateTimeDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    /** Replace the current value and native editing state. An omitted value clears the control. */
    def reset(value: Option[Instant] = None): State =
      copy(
        draft = DateTimeDraft.fromValue(value),
        shouldValidate = false,
        inputRevision = inputRevision.next
      )

    /** `Edited` keeps shown errors only when it repeats a draft without native bad input.
      * Validation preserves equivalent instants and invalid state observed as empty. Editing and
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
    val empty: State = State(DateTimeDraft.empty, shouldValidate = false)

  /** Parses a local `yyyy-MM-ddTHH:mm[:ss[.SSS]]` value in `AppTime.zone`.
    *
    * Empty input returns `Right(None)`. A malformed, impossible or sub-millisecond value, or an
    * instant outside the writer's date-time sanity bounds (`FieldSanity.checkDateTimeMs`), returns
    * `Left(DateTimeDraftError.Invalid)`.
    */
  def parse(raw: String): Either[DateTimeDraftError, Option[Instant]] =
    DateTimeDraft.fromRaw(raw).parse()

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
      value: DateTimeDraft,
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
      slot = "date-time-input",
      inputTypeWire = "datetime-local",
      boundValue = Option.unless(value.hasBadInput)(
        value.parse().fold(_ => value.raw, DateTimeDraft.fromValue(_).raw)
      ),
      onChange = change =>
        onChange(change.action match
          case TemporalInputAction.Ignore | TemporalInputAction.Focus => Event.Ignored
          case TemporalInputAction.Edit =>
            Event.Edited(DateTimeDraft.fromNative(change.raw, change.hasBadInput))
          case TemporalInputAction.Validate =>
            Event.Validated(DateTimeDraft.fromNative(change.raw, change.hasBadInput))),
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
      attrs = attribute("step", "any") :: attrs
    )
    span(_class := "contents")(
      control.setKey(s"$elemId-date-time-$inputRevision")
    ).setKey(s"$elemId-date-time")
