package marcel.ui

import cats.data.NonEmptyList
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import marcel.forms.{FormPath, FormSchema}
import marcel.page.{CommandFormHandle, FieldChoices, FieldFeedback, ShownConflicts}
import marcel.forms.{
  DateBounds,
  DraftKey,
  FileContent,
  FieldDraft,
  IntervalEndpoint,
  MonthBounds,
  SingleDraft,
  TimeRules,
  ValidationError
}
import marcel.native.DurationText
import marcel.schema.FormField
import marcel.sync.InputRevision
import marcel.values.{
  DateInterval,
  DateTimeInterval,
  DurationUnit,
  HexColor,
  MonthInterval,
  MoneyCents,
  NonNegativeDuration,
  PhoneNumber,
  PositiveDuration,
  TimeOfDayInterval,
  YearWeek
}
import marcel.i18n.{EnumCopy, FrameworkCopy, I18n, Locale, enumCopy, t}
import marcel.ui.Internal.{boolAttr, isDisplaying, nativeInvalidListener, nonEmptyAttr, value}
import scala.annotation.{implicitNotFound, unused}
import scala.deriving.Mirror
import scala.util.NotGiven
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** A command-form field of type `B` takes select choices of type `C`: its own value type, or the
  * type inside its `Option`. A choice matches the value `setValue` sets on the field.
  */
@implicitNotFound(
  "A select for a ${B} field cannot take SelectOption[${C}] choices. Choices need the field's value type, or the type inside its Option, and that type needs a FormField with a single draft; label the blank entry with placeholder"
)
sealed trait SelectChoice[B, C]:
  private[marcel] def toWire(choice: C, locale: Locale): String

  private[marcel] def wires(
      choices: NonEmptyList[SelectOption[C]],
      locale: Locale
  ): NonEmptyList[SelectOption[String]] =
    choices.map(option =>
      val wire = toWire(option.value, locale)
      require(
        wire.nonEmpty,
        "A select choice needs a non-empty value; label the blank with placeholder"
      )
      require(
        wire == wire.strip,
        s"A select choice's value cannot have surrounding whitespace: '$wire'"
      )
      SelectOption(wire, option.label, option.disabled)
    )

object SelectChoice:
  given value[C](using
      field: FormField[C],
      isSingleDraft: SingleDraft[C],
      isNotOptional: NotGiven[C <:< Option[?]]
  ): SelectChoice[C, C] = of(field)

  given optional[C](using
      field: FormField[C],
      isSingleDraft: SingleDraft[C],
      isNotOptional: NotGiven[C <:< Option[?]]
  ): SelectChoice[Option[C], C] = of(field)

  private def of[B, C](field: FormField[C]): SelectChoice[B, C] = new SelectChoice[B, C]:
    private[marcel] def toWire(choice: C, locale: Locale): String =
      field.draft(choice, locale) match
        case FieldDraft.Text(raw) => raw
        case _: FieldDraft.Interval =>
          throw IllegalStateException("SingleDraft admits no interval field")

/** A command-form field of type `B` holds a Scala 3 enum, directly or inside an `Option`. */
@implicitNotFound(
  "FormUi.enumChoices takes a field typed as a Scala 3 enum or an Option of one, not ${B}"
)
sealed trait EnumField[B]:
  type Value
  private[ui] def choices: NonEmptyList[SelectOption[Value]]

object EnumField:
  type Of[B, V] = EnumField[B] { type Value = V }

  inline given direct[E <: scala.reflect.Enum](using Mirror.SumOf[E]): Of[E, E] =
    of(enumCopy[E])

  given optional[E](using field: EnumField[E]): Of[Option[E], field.Value] =
    new EnumField[Option[E]]:
      type Value = field.Value
      private[ui] def choices: NonEmptyList[SelectOption[Value]] = field.choices

  private def of[E](copy: EnumCopy[E]): Of[E, E] =
    new EnumField[E]:
      type Value = E
      private[ui] def choices: NonEmptyList[SelectOption[E]] =
        copy.nonEmptyCases.map(value =>
          SelectOption(value, I18n.current.enumLabel(copy.enumName, copy.caseName(value)))
        )

/** Bind command-form drafts, field identity, accessible errors and submitting state.
  *
  * Form text controls display a configured String default when no raw draft is stored. Explicit
  * empty and invalid drafts win. Rendering leaves draft, reset seeds and validation state
  * unchanged. Apply `input`, `phone` and `textarea` observations with the current form's
  * `setInput`. Programmatic `setDraft`/`setValue` and `reset` replace the editor.
  *
  * Money observations also use `setInput`; typed money initialization uses `setValue`.
  * `fieldErrors` renders a linked assertive alert, or a description only for screen readers when
  * another field of the same refusal shows the message; `formErrors` announces form-level feedback.
  * `sliderPath` includes its own field alert and takes `setSliderInput` observations.
  * `submitButton` ignores clicks and sets `aria-busy` while submitting, with a spinner and the
  * supplied busy label. Submitting keeps the keyboard focus, and a refusal moves it to the first
  * field with an error. Color, file, slider and select controls are disabled while submitting, so
  * they lose the focus and get it back afterwards. On the other controls,
  * `shouldDisableWhenSubmitting = true` means read-only, not disabled; `false` keeps the control
  * editable while the form submits.
  *
  * ```scala
  * Html.form(onSubmit(Msg.SubmitNewItem))(
  *   FormUi.input(
  *     m.newItem,
  *     _.name,
  *     placeholder = "Name",
  *     isRequired = true,
  *     onInput = Msg.SetNewItem("name", _)
  *   ),
  *   FormUi.fieldErrors(m.newItem, _.name),
  *   FormUi.formErrors(m.newItem),
  *   FormUi.submitButton(m.newItem, idle = "Save", busy = "Saving…")
  * )
  * ```
  */
object FormUi:
  type DurationValue =
    PositiveDuration | NonNegativeDuration | Option[PositiveDuration] | Option[NonNegativeDuration]

  /** Bind a typed color selection. Forward both results of currentForm.updateColorInput. The form
    * owns raw/default/reset values and validation; render fieldErrors for its alert.
    */
  def colorPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, HexColor | Option[HexColor]],
      onChange: ColorInput.Event => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      isReadOnly: Boolean = false,
      ariaLabel: String = "",
      cls: String = ""
  )(using FormSchema[A]): Html[M] =
    ColorInput.render(
      form.colorInputState(field.name),
      onChange,
      fieldId(field.name, elemId),
      isDisabled || form.isFieldLocked(),
      isReadOnly,
      ariaLabel,
      cls,
      form.errorsOf(field)
    )

  inline def color[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => HexColor | Option[HexColor],
      onChange: ColorInput.Event => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      isReadOnly: Boolean = false,
      ariaLabel: String = "",
      cls: String = ""
  )(using FormSchema[A]): Html[M] =
    colorPath(
      form,
      FormPath.select(selector),
      onChange,
      elemId,
      isDisabled,
      isReadOnly,
      ariaLabel,
      cls
    )

  /** Bind a numeric schema field; throws for any other field or a slider field. The schema owns
    * required, bounds and whole-number rules; the input shows them only as native hints. Apply
    * events with `currentForm.setNumberInput(field, event)`.
    */
  def numberPath[M, A, B](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, B],
      onInput: NumberInput.Event => M,
      elemId: String = "",
      name: String = "",
      isDisabled: Boolean = false,
      ariaLabel: String = "",
      placeholder: String = "",
      cls: String = ""
  )(using FormSchema[A], SingleDraft[B]): Html[M] =
    val controlId = fieldId(field.name, elemId)
    val (definition, constraints) = form.numberField(field.name)
    NumberInput.render(
      form.handle.numberDraftOf(field.name),
      form.handle.inputRevisions.current(field.name),
      onInput,
      controlId,
      fieldNameOr(name, field.name),
      NumberHints.of(definition.kind, constraints),
      definition.required,
      isDisabled,
      lockAttrs(form) ++ fieldErrorAttrs(controlId, form.errorsOf(field)),
      ariaLabel,
      placeholder,
      cls
    )

  /** Binds a registered file field. The form owns required/optional, errors and the submit gate. */
  def filePath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, FileContent | Option[FileContent]],
      onChange: FileInput.Event => M,
      elemId: String = "",
      acceptHint: String = ""
  )(using schema: FormSchema[A]): Html[M] =
    FileInput.render(
      form.fileInputState(field.name),
      fieldId(field.name, elemId),
      onChange,
      isRequired = schema.form
        .field(field.name)
        .getOrElse(throw IllegalArgumentException(s"Unknown field: ${field.name}"))
        .required,
      isDisabled = form.isFieldLocked(),
      acceptHint = acceptHint,
      name = field.name,
      feedback = form.feedbackOf(field)
    )

  inline def file[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => FileContent | Option[FileContent],
      onChange: FileInput.Event => M,
      elemId: String = "",
      acceptHint: String = ""
  )(using FormSchema[A]): Html[M] =
    filePath(form, FormPath.select(selector), onChange, elemId, acceptHint)

  inline def number[M, A, B](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => B,
      onInput: NumberInput.Event => M,
      elemId: String = "",
      name: String = "",
      isDisabled: Boolean = false,
      ariaLabel: String = "",
      placeholder: String = "",
      cls: String = ""
  )(using FormSchema[A], SingleDraft[B]): Html[M] =
    numberPath(
      form,
      FormPath.select(selector),
      onInput,
      elemId,
      name,
      isDisabled,
      ariaLabel,
      placeholder,
      cls
    )

  /** Render the stored draft or a missing String field's configured default. Explicit empty and
    * invalid drafts stay visible and are validated by the form.
    *
    * The browser's `invalid` event reaches `onInput` as a validation observation, which `setInput`
    * applies as this field's check; the browser's own message still appears. When only the browser
    * knows the failed rule, such as a `pattern` in `attrs`, the field shows a translated error for
    * that rule until the input stops rejecting its text. The browser blocks native submit while its
    * constraints fail. Programmatic `submit` uses the schema. An `invalid` listener in `attrs`
    * replaces the forwarding and owns that field's feedback and accessibility.
    */
  def inputPath[M, A, B](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, B],
      inputType: InputType = InputType.Text,
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A], SingleDraft[B]): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    val revision = form.handle.inputRevisions.current(fieldName)
    val draft = form.handle.textDraftOf(fieldName)
    val control = Input.render[M](
      slot = "input",
      inputTypeWire = inputType.wire,
      placeholder = placeholder,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      disabled = isDisabled,
      required = isRequired,
      boundValue = Some(draft),
      cls = cls,
      onInput = Some(raw => onInput(Input.Observation(raw))),
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        observedAttrs(form, id, errors, revision, draft, draft, onInput, attrs)
    )

    keyedObserved(form, fieldName, id, revision, draft, draft, control, onInput)

  /** Bind a registered Double field with one translated linked alert. Apply its observation with
    * `currentForm.setSliderInput(field, observation)`.
    */
  def sliderPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, Double],
      onInput: SliderObservation => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val id = fieldId(field.name, elemId)
    val feedback = form.feedbackOf(field)
    val selection = form.sliderSelection(field)
    div(
      Slider.render(
        selection.rules,
        selection.displayValue,
        onInput,
        id,
        field.name,
        isDisabled || form.isFieldLocked(),
        cls,
        fieldErrorAttrs(id, feedback.all) ++ attrs
      ),
      feedbackList(feedback, fieldErrorId(id), "", slot = "field-errors")
    )

  inline def slider[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => Double,
      onInput: SliderObservation => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    sliderPath(form, FormPath.select(selector), onInput, elemId, isDisabled, cls, attrs)

  /** Bind a date field without losing native incomplete or impossible editing state. */
  def datePath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, LocalDate | Option[LocalDate]],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    val draft = form.handle.dateDraftOf(fieldName)
    val bounds = form.handle.dateBoundsOf(fieldName)
    DateInput.render(
      value = draft,
      inputRevision = form.handle.inputRevisions.current(fieldName),
      onChange = onInput,
      bounds = bounds,
      required = isRequired,
      disabled = isDisabled,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        fieldErrorAttrs(id, errors) ++ attrs
    )

  inline def date[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => LocalDate | Option[LocalDate],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    datePath(
      form = form,
      field = FormPath.select(selector),
      elemId = elemId,
      name = name,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind an `Instant` field as local date and time in `AppTime.zone`, without losing native
    * incomplete or impossible editing state. Apply events with `currentForm.setDateTimeInput`.
    */
  def dateTimePath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, Instant | Option[Instant]],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateTimeInput.Event => M,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    DateTimeInput.render(
      value = form.handle.dateTimeDraftOf(fieldName),
      inputRevision = form.handle.inputRevisions.current(fieldName),
      onChange = onInput,
      isRequired = isRequired,
      isDisabled = isDisabled,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        fieldErrorAttrs(id, form.errorsOf(field)) ++ attrs
    )

  inline def dateTime[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => Instant | Option[Instant],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateTimeInput.Event => M,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    dateTimePath(
      form = form,
      field = FormPath.select(selector),
      elemId = elemId,
      name = name,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind a month field without losing native incomplete or impossible editing state. */
  def monthPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, YearMonth | Option[YearMonth]],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: MonthInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    MonthInput.render(
      value = form.handle.monthDraftOf(fieldName),
      inputRevision = form.handle.inputRevisions.current(fieldName),
      onChange = onInput,
      bounds = form.handle.monthBoundsOf(fieldName),
      required = isRequired,
      disabled = isDisabled,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        fieldErrorAttrs(id, errors) ++ attrs
    )

  inline def month[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => YearMonth | Option[YearMonth],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: MonthInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    monthPath(
      form = form,
      field = FormPath.select(selector),
      elemId = elemId,
      name = name,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind a week field without losing native incomplete or impossible editing state. */
  def weekPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, YearWeek | Option[YearWeek]],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: WeekInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    WeekInput.render(
      value = form.handle.weekDraftOf(fieldName),
      inputRevision = form.handle.inputRevisions.current(fieldName),
      onChange = onInput,
      isRequired = isRequired,
      isDisabled = isDisabled,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        fieldErrorAttrs(id, errors) ++ attrs
    )

  inline def week[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => YearWeek | Option[YearWeek],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: WeekInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    weekPath(
      form = form,
      field = FormPath.select(selector),
      elemId = elemId,
      name = name,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind a time editor inside a stable `span.contents`; supplied attrs and field identity belong
    * to the input. Read defaults from the form's schema without creating a raw draft. Apply events
    * with the current form's `setTimeInput`.
    */
  def timePath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, LocalTime | Option[LocalTime]],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: TimeInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    val control = TimeInput.render(
      value = form.handle.timeDraftOf(fieldName),
      inputRevision = form.handle.inputRevisions.current(fieldName),
      onChange = onInput,
      elemId = id,
      rules = form.handle.timeRulesOf(fieldName),
      isRequired = isRequired,
      isDisabled = isDisabled,
      name = fieldNameOr(name, fieldName),
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        fieldErrorAttrs(id, errors) ++ attrs
    )
    span(_class := "contents")(control).setKey(s"$id-time-field")

  inline def time[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => LocalTime | Option[LocalTime],
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: TimeInput.Event => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    timePath(
      form = form,
      field = FormPath.select(selector),
      elemId = elemId,
      name = name,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind a `DateTimeInterval` as local start and end date-times with one field error. */
  def dateTimeIntervalPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, DateTimeInterval | Option[DateTimeInterval]],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateTimeIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    intervalField(
      form,
      field.name,
      label,
      elemId,
      isDisabled,
      shouldDisableWhenSubmitting,
      cls,
      endpointBasis = "basis-56",
      keyOf = summon[FormSchema[A]].form.endpointKey(field.name, _)
    ) { control =>
      DateTimeInput.render(
        value = form.handle.dateTimeDraftOf(control.key.toString),
        inputRevision = form.handle.inputRevisions.current(control.key.toString),
        onChange = event => onInput(control.event(event)),
        isRequired = isRequired,
        isDisabled = control.isDisabled,
        name = control.key.toString,
        elemId = control.elemId,
        ariaLabel = control.ariaLabel,
        cls = "",
        attrs = control.attrs
      )
    }

  inline def dateTimeInterval[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => DateTimeInterval | Option[DateTimeInterval],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateTimeIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    dateTimeIntervalPath(
      form = form,
      field = FormPath.select(selector),
      label = label,
      elemId = elemId,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput
    )

  /** Bind a `DateInterval.Inclusive` or `DateInterval.Exclusive` as its start day and the end day
    * its type names, with one field error.
    */
  def dateIntervalPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, DateInterval | Option[DateInterval]],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    intervalField(
      form,
      field.name,
      label,
      elemId,
      isDisabled,
      shouldDisableWhenSubmitting,
      cls,
      endpointBasis = "basis-44",
      keyOf = summon[FormSchema[A]].form.endpointKey(field.name, _)
    ) { control =>
      DateInput.render(
        value = form.handle.dateDraftOf(control.key.toString),
        inputRevision = form.handle.inputRevisions.current(control.key.toString),
        onChange = event => onInput(control.event(event)),
        bounds = DateBounds(),
        required = isRequired,
        disabled = control.isDisabled,
        name = control.key.toString,
        elemId = control.elemId,
        ariaLabel = control.ariaLabel,
        cls = "",
        attrs = control.attrs
      )
    }

  inline def dateInterval[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => DateInterval | Option[DateInterval],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: DateIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    dateIntervalPath(
      form = form,
      field = FormPath.select(selector),
      label = label,
      elemId = elemId,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput
    )

  /** Bind a `MonthInterval.Inclusive` or `MonthInterval.Exclusive` as its start month and the end
    * month its type names, with one field error.
    */
  def monthIntervalPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, MonthInterval | Option[MonthInterval]],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: MonthIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    intervalField(
      form,
      field.name,
      label,
      elemId,
      isDisabled,
      shouldDisableWhenSubmitting,
      cls,
      endpointBasis = "basis-52",
      keyOf = summon[FormSchema[A]].form.endpointKey(field.name, _)
    ) { control =>
      MonthInput.render(
        value = form.handle.monthDraftOf(control.key.toString),
        inputRevision = form.handle.inputRevisions.current(control.key.toString),
        onChange = event => onInput(control.event(event)),
        bounds = MonthBounds(),
        required = isRequired,
        disabled = control.isDisabled,
        name = control.key.toString,
        elemId = control.elemId,
        ariaLabel = control.ariaLabel,
        cls = "",
        attrs = control.attrs
      )
    }

  inline def monthInterval[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => MonthInterval | Option[MonthInterval],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: MonthIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    monthIntervalPath(
      form = form,
      field = FormPath.select(selector),
      label = label,
      elemId = elemId,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput
    )

  /** Bind a `TimeOfDayInterval`, hinting when it ends the next day, with one field error. */
  def timeOfDayIntervalPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, TimeOfDayInterval | Option[TimeOfDayInterval]],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: TimeOfDayIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    def keyOf(endpoint: IntervalEndpoint) =
      summon[FormSchema[A]].form.endpointKey(field.name, endpoint)
    def timeOf(endpoint: IntervalEndpoint) = form.handle.timeDraftOf(keyOf(endpoint).toString)
    val endsNextDay =
      (timeOf(IntervalEndpoint.Start).parse(), timeOf(IntervalEndpoint.End).parse()) match
        case (Right(Some(start)), Right(Some(end))) =>
          TimeOfDayInterval.exclusive(start, end).exists(_.crossesMidnight)
        case _ => false
    intervalField(
      form,
      field.name,
      label,
      elemId,
      isDisabled,
      shouldDisableWhenSubmitting,
      cls,
      endpointBasis = "basis-32",
      keyOf = keyOf,
      hint = Option.when(endsNextDay)(t(FrameworkCopy.intervalEndsNextDay))
    ) { control =>
      TimeInput.render(
        value = form.handle.timeDraftOf(control.key.toString),
        inputRevision = form.handle.inputRevisions.current(control.key.toString),
        onChange = event => onInput(control.event(event)),
        elemId = control.elemId,
        rules = TimeRules(),
        isRequired = isRequired,
        isDisabled = control.isDisabled,
        name = control.key.toString,
        ariaLabel = control.ariaLabel,
        cls = "",
        attrs = control.attrs
      )
    }

  inline def timeOfDayInterval[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => TimeOfDayInterval | Option[TimeOfDayInterval],
      label: String,
      elemId: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: TimeOfDayIntervalInput.Event => M
  )(using FormSchema[A]): Html[M] =
    timeOfDayIntervalPath(
      form = form,
      field = FormPath.select(selector),
      label = label,
      elemId = elemId,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput
    )

  private def intervalField[M](
      form: CommandFormHandle[?, ?, ?],
      fieldName: String,
      label: String,
      elemId: String,
      isDisabled: Boolean,
      shouldDisableWhenSubmitting: Boolean,
      cls: String,
      endpointBasis: String,
      keyOf: IntervalEndpoint => DraftKey,
      hint: Option[String] = None
  )(control: IntervalInput.EndpointControl[M] => Html[M]): Html[M] =
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(fieldName)
    val describedBy =
      (Option.when(errors.nonEmpty)(fieldErrorId(id)) ++ hint.map(_ => IntervalInput.hintId(id)))
        .mkString(" ")
    val attrs: List[Attr[M]] =
      lockAttrs(form, shouldDisableWhenSubmitting) ++
        Option.when(errors.nonEmpty)(attribute("aria-invalid", "true")).toList ++
        nonEmptyAttr(describedBy)(attribute("aria-describedby", _))
    IntervalInput.render(id, label, cls, endpointBasis, keyOf, hint, isDisabled, attrs)(control)

  inline def input[M, A, B](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => B,
      inputType: InputType = InputType.Text,
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A], SingleDraft[B]): Html[M] =
    inputPath(
      form = form,
      field = FormPath.select(selector),
      inputType = inputType,
      placeholder = placeholder,
      elemId = elemId,
      name = name,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Uses the phone keypad; the field's `PhoneNumber` constraint validates text on submit and on
    * the native `invalid` event, as in `inputPath`.
    *
    * ```scala
    * FormUi.phone(model.book, _.customerPhone, elemId = "phone", onInput = Msg.PhoneChanged.apply)
    * ```
    */
  def phonePath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, PhoneNumber | Option[PhoneNumber]],
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    inputPath(
      form = form,
      field = field,
      inputType = InputType.Tel,
      placeholder = placeholder,
      elemId = elemId,
      name = name,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  inline def phone[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => PhoneNumber | Option[PhoneNumber],
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A]): Html[M] =
    phonePath(
      form = form,
      field = FormPath.select(selector),
      placeholder = placeholder,
      elemId = elemId,
      name = name,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind a localized money draft without discarding invalid or incomplete text. The form's locale
    * controls parsing at submit; apply observations, including the browser's `invalid` check as in
    * `inputPath`, with `currentForm.setInput`. A raw draft `"1990"` means 1,990 major units;
    * initialize typed cents with `form.setValue`.
    *
    * ```scala
    * FormUi.money(
    *   model.createProduct,
    *   _.price,
    *   elemId = "price",
    *   isRequired = true,
    *   onInput = observation => Msg.PriceChanged(observation)
    * )
    * ```
    */
  def moneyPath[M, A, Currency <: String & Singleton](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, MoneyCents[Currency] | Option[MoneyCents[Currency]]],
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    val revision = form.handle.inputRevisions.current(fieldName)
    val draft = form.valueOf(field)
    val control = MoneyInput.render[M](
      value = draft,
      onInput = raw => onInput(Input.Observation(raw)),
      placeholder = placeholder,
      isRequired = isRequired,
      isDisabled = isDisabled,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        observedAttrs(form, id, errors, revision, draft, draft, onInput, attrs)
    )

    keyedObserved(form, fieldName, id, revision, draft, draft, control, onInput)

  inline def money[M, A, Currency <: String & Singleton](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => MoneyCents[Currency] | Option[MoneyCents[Currency]],
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    moneyPath(
      form = form,
      field = FormPath.select(selector),
      placeholder = placeholder,
      elemId = elemId,
      name = name,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind a duration typed as a number in `unit`, decimals allowed in the form's locale: `1,5`
    * hours in pt-BR is 90 minutes, rounded to whole milliseconds. The label names the unit. A
    * stored value or draft in another unit shows converted. Apply observations, including the
    * browser's `invalid` check as in `inputPath`, with `currentForm.setDurationInput`; initialize
    * typed values with `form.setValue`.
    *
    * ```scala
    * FormUi.duration(
    *   model.createService,
    *   _.length,
    *   DurationUnit.Minutes,
    *   elemId = "length",
    *   isRequired = true,
    *   onInput = Msg.LengthChanged.apply
    * )
    * ```
    */
  def durationPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, DurationValue],
      unit: DurationUnit,
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field.name)
    val revision = form.handle.inputRevisions.current(fieldName)
    val draft = form.valueOf(fieldName)
    val shown = DurationText.shown(draft, unit, form.handle.locale)
    val control = Input.render[M](
      slot = "duration-input",
      inputTypeWire = InputType.Text.wire,
      placeholder = placeholder,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      disabled = isDisabled,
      required = isRequired,
      boundValue = Some(shown),
      cls = cls,
      onInput = Some(raw => onInput(Input.Observation(DurationText.draft(raw, unit)))),
      attrs = List(attribute("inputmode", "decimal")) ++
        nonEmptyAttr(ariaLabel)(attribute("aria-label", _)) ++
        lockAttrs(form, shouldDisableWhenSubmitting) ++
        observedAttrs(form, id, errors, revision, draft, shown, onInput, attrs)
    )

    keyedObserved(form, fieldName, id, revision, draft, shown, control, onInput)

  inline def duration[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => DurationValue,
      unit: DurationUnit,
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      ariaLabel: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    durationPath(
      form = form,
      field = FormPath.select(selector),
      unit = unit,
      placeholder = placeholder,
      elemId = elemId,
      name = name,
      ariaLabel = ariaLabel,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Render the stored draft or a missing String field's configured default without parsing sibling
    * fields. Explicit empty and invalid drafts stay visible.
    *
    * The native `invalid` event reaches `onInput` as a validation observation for the form's
    * `setInput`, and the browser can still report the failure. An `invalid` listener in `attrs`
    * replaces only this forwarding.
    */
  def textareaPath[M, A, B](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, B],
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      rows: Option[Int] = None,
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A], SingleDraft[B]): Html[M] =
    val fieldName = field.name
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    val revision = form.handle.inputRevisions.current(fieldName)
    val draft = form.handle.textDraftOf(fieldName)
    val control = Textarea.render[M](
      placeholder = placeholder,
      name = fieldNameOr(name, fieldName),
      elemId = id,
      rows = rows,
      isRequired = isRequired,
      isDisabled = isDisabled,
      value = draft,
      cls = cls,
      onInput = Some(raw => onInput(Input.Observation(raw))),
      attrs = lockAttrs(form, shouldDisableWhenSubmitting) ++
        observedAttrs(form, id, errors, revision, draft, draft, onInput, attrs)
    )

    keyedObserved(form, fieldName, id, revision, draft, draft, control, onInput)

  inline def textarea[M, A, B](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => B,
      placeholder: String = "",
      elemId: String = "",
      name: String = "",
      rows: Option[Int] = None,
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      shouldDisableWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Input.Observation => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A], SingleDraft[B]): Html[M] =
    textareaPath(
      form = form,
      field = FormPath.select(selector),
      placeholder = placeholder,
      elemId = elemId,
      name = name,
      rows = rows,
      isRequired = isRequired,
      isDisabled = isDisabled,
      shouldDisableWhenSubmitting = shouldDisableWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Bind a Select to the form's raw draft or schema default. Apply its result with
    * `CommandFormHandle.setSelectInput` so rejected selections block parsing and submission.
    * `required` sets native validation. The browser's rejection of a blank choice reaches `onInput`
    * as a validation observation. An `invalid` listener in `attrs` replaces that forwarding. The
    * native `select` sits in a `display: contents` wrapper. Pass native attributes in `attrs`.
    *
    * The field's value, its draft or else its schema default, is one of the enabled choices or
    * blank. A value missing from them or disabled there shows as a rejected selection labelled like
    * the blank. Pass the same choices to `CommandFormHandle.submit`. It and a required field's
    * browser rejection refuse such a value with `INVALID_SELECT_VALUE` until the user chooses
    * again. Label the blank with `placeholder`: it is disabled for a required field and clears an
    * optional one unless `canClear` is false. A choice whose draft text is empty, such as `""` or
    * `RefTo("")`, or has surrounding whitespace throws `IllegalArgumentException`.
    *
    * ```scala
    * FormUi.select(
    *   form,
    *   _.assigneeId,
    *   others.map(member => SelectOption(member.userId, member.name)),
    *   placeholder = Some("Choose a team member"),
    *   onInput = Msg.AssigneeChosen(_)
    * )
    * ```
    */
  def selectPath[M, A, B, C](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, B],
      choices: NonEmptyList[SelectOption[C]],
      placeholder: Option[String] = None,
      canClear: Boolean = true,
      size: SelectSize = SelectSize.Default,
      elemId: String = "",
      name: String = "",
      required: Boolean = false,
      disabled: Boolean = false,
      disabledWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Select.Observation[String] => M,
      attrs: List[Attr[M]] = Nil
  )(using formSchema: FormSchema[A], choice: SelectChoice[B, C]): Html[M] =
    val fieldName = field.name
    val wires = choice.wires(choices, form.handle.locale)
    val id = fieldId(fieldName, elemId)
    val errors = form.errorsOf(field)
    val revision = form.handle.inputRevisions.current(fieldName)
    val schemaField = formSchema.form
      .field(fieldName)
      .getOrElse(
        throw new IllegalArgumentException(s"Unknown form field: $fieldName")
      )
    val raw = form.handle.draftOrDefault(fieldName)
    val isRejected = form.handle.rejectedSelectFields.contains(fieldName)
    val isShown = FieldChoices[A](fieldName, wires).canHold(raw) ||
      form.handle.isUntouchedRowField(fieldName)
    val state: Select.State[String] =
      if isRejected || !isShown then Left(SelectError.InvalidSelection)
      else Right(Option.when(raw.nonEmpty)(raw))
    val shown = state.toOption.flatten.getOrElse("")
    val emptyLabel = Option.unless(schemaField.required || !canClear)(
      placeholder.getOrElse(t(FrameworkCopy.selectPlaceholder))
    )
    val control = Select.control(
      options = wires.toList,
      state = state,
      elemId = id,
      onChange = choice => onInput(Select.Observation(choice)),
      size = size,
      name = fieldNameOr(name, fieldName),
      disabled = disabled || form.isFieldLocked(disabledWhenSubmitting),
      required = required,
      emptyLabel = emptyLabel,
      placeholderLabel = placeholder,
      unavailableLabel = None,
      cls = cls,
      attrs = fieldErrorAttrs(
        id,
        errors,
        Option
          .when(!isRejected && shown.isEmpty)(
            nativeInvalidListener((_, _) => onInput(Select.Observation.missing(revision)))
          )
          .toList ++ attrs
      )
    )
    val acceptance = Option.when(form.handle.hasNativeError(fieldName))(
      NativeAcceptance
        .watch(shown, onInput(Select.Observation.accepted(revision)))
        .setKey(s"$id-acceptance-$revision")
    )
    span(_class := "contents")((control.setKey(s"$id-select") :: acceptance.toList)*)

  inline def select[M, A, B, C](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => B,
      choices: NonEmptyList[SelectOption[C]],
      placeholder: Option[String] = None,
      canClear: Boolean = true,
      size: SelectSize = SelectSize.Default,
      elemId: String = "",
      name: String = "",
      required: Boolean = false,
      disabled: Boolean = false,
      disabledWhenSubmitting: Boolean = true,
      cls: String = "",
      onInput: Select.Observation[String] => M,
      attrs: List[Attr[M]] = Nil
  )(using FormSchema[A], SelectChoice[B, C]): Html[M] =
    selectPath(
      form = form,
      field = FormPath.select(selector),
      choices = choices,
      placeholder = placeholder,
      canClear = canClear,
      size = size,
      elemId = elemId,
      name = name,
      required = required,
      disabled = disabled,
      disabledWhenSubmitting = disabledWhenSubmitting,
      cls = cls,
      onInput = onInput,
      attrs = attrs
    )

  /** Every case of an enum field, or of an optional one, as typed choices with translated labels.
    *
    * ```scala
    * FormUi.select(
    *   form,
    *   _.status,
    *   FormUi.enumChoices(form, _.status),
    *   onInput = Msg.StatusChosen(_)
    * )
    * ```
    */
  inline def enumChoices[A, B](
      @unused form: CommandFormHandle[?, ?, A],
      inline selector: A => B
  )(using field: EnumField[B]): NonEmptyList[SelectOption[field.Value]] =
    val _ = FormPath.select(selector)
    field.choices

  def fieldErrorsPath[M, A, B](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, B],
      elemId: String = "",
      cls: String = ""
  ): Html[M] =
    feedbackList(
      form.feedbackOf(field),
      fieldErrorId(fieldId(field.name, elemId)),
      cls,
      slot = "field-errors"
    )

  inline def fieldErrors[M, A, B](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => B,
      elemId: String = "",
      cls: String = ""
  ): Html[M] =
    fieldErrorsPath(form, FormPath.select(selector), elemId, cls)

  /** Draws `form.formErrors`. The shell then gives no other notice of an open edit conflict. */
  def formErrors[M, A](
      form: CommandFormHandle[?, ?, A],
      elemId: String = "",
      cls: String = ""
  ): Html[M] =
    form.openEditConflict.foreach(ShownConflicts.show)
    errorsList(form.formErrors, elemId, cls, slot = "form-errors")

  def submitButton[M, A](
      form: CommandFormHandle[?, ?, A],
      idle: String,
      busy: String,
      variant: ButtonVariant = ButtonVariant.Default,
      size: ButtonSize = ButtonSize.Default,
      elemId: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    Button(
      variant = variant,
      size = size,
      buttonType = ButtonType.Submit,
      busy = form.submitting,
      elemId = elemId,
      cls = cls,
      attrs = attrs
    )(
      (if form.submitting then List(Spinner[M](size = SpinnerSize.Sm, cls = "mr-2"), text(busy))
       else List(text(idle)))*
    )

  // A disabled control loses the focus, so a text control locks as read-only.
  private def lockAttrs[M](
      form: CommandFormHandle[?, ?, ?],
      shouldDisableWhenSubmitting: Boolean = true
  ): List[Attr[M]] =
    val isLocked = form.isFieldLocked(shouldDisableWhenSubmitting)
    boolAttr(isLocked, "readonly") ++ boolAttr(isLocked, "aria-disabled", "true")

  private def fieldNameOr(name: String, fieldName: String): String =
    if name.nonEmpty then name else fieldName

  private def fieldId(fieldName: String, elemId: String): String =
    if elemId.nonEmpty then elemId else fieldName

  private def fieldErrorId(id: String): String =
    s"$id-error"

  private[ui] def fieldErrorAttrs[M](
      id: String,
      errors: List[ValidationError],
      attrs: List[Attr[M]] = Nil
  ): List[Attr[M]] =
    Internal.withFieldError(fieldErrorId(id), errors.nonEmpty, attrs)

  private def observedAttrs[M](
      form: CommandFormHandle[?, ?, ?],
      id: String,
      errors: List[ValidationError],
      revision: InputRevision,
      renderedDraft: String,
      displayedText: String,
      onInput: Input.Observation => M,
      attrs: List[Attr[M]]
  ): List[Attr[M]] =
    val forwarding = nativeInvalidListener[M]((rejection, control) =>
      onInput(
        Input.Observation.rejected(
          rejection,
          revision,
          control.value,
          renderedDraft,
          control.isDisplaying(displayedText)
        )
      )
    )
    // focusout leaves the app's own onBlur in attrs in place
    val settling = Option.when(form.handle.isEditForm)(
      onEvent("focusout", (_: Tyrian.Event) => onInput(Input.Observation.blurred))
    )
    fieldErrorAttrs(id, errors, forwarding :: settling.toList ++ attrs)

  private def keyedObserved[M](
      form: CommandFormHandle[?, ?, ?],
      fieldName: String,
      id: String,
      revision: InputRevision,
      draft: String,
      displayedText: String,
      control: Html[M],
      onInput: Input.Observation => M
  ): Html[M] =
    val acceptance = Option.when(form.handle.hasNativeError(fieldName))(
      NativeAcceptance.watch(displayedText, onInput(Input.Observation.accepted(revision, draft)))
    )
    Input.keyed(control, id, revision, acceptance)

  private[ui] def errorsList[M](
      errors: List[ValidationError],
      elemId: String,
      cls: String,
      slot: String = "field-errors"
  ): Html[M] =
    feedbackList(FieldFeedback(errors, silent = Nil), elemId, cls, slot)

  private def feedbackList[M](
      feedback: FieldFeedback,
      elemId: String,
      cls: String,
      slot: String
  ): Html[M] =
    val built =
      List(
        _class := ClassNames(s"mt-1 text-body text-destructive $cls"),
        attribute("data-slot", slot)
      ) ++ nonEmptyAttr(elemId)(id := _)
    val alert = List(attribute("role", "alert"), attribute("aria-live", "assertive"))
    val spoken = feedback.spoken.map(error => p(text(errorMessage(error))))

    if feedback.silent.isEmpty then div(built ++ alert*)(spoken*)
    else
      div(built*)(
        Option.when(spoken.nonEmpty)(div(alert*)(spoken*)).toList ++
          feedback.silent.map(error => p(_class := "sr-only")(text(errorMessage(error))))*
      )

  /** What the user reads under a field. The message the error CARRIES, not one rebuilt from the
    * code: a server rejection brings the app's own wording, and only the code is left to render
    * when nothing better exists (which the code's own template already covers).
    */
  private def errorMessage(error: ValidationError): String =
    marcel.i18n.t(error.message)
