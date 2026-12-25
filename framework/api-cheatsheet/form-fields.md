# Framework API cheat-sheet: form-fields (GENERATED — do not edit by hand)

_FormUi: command-form fields bound to a CommandFormHandle, with errors and submit_

Import: `import marcel.ui.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/js/ui/FormUi.scala`
_marcel.ui form components_

```scala
package marcel.ui

sealed trait SelectChoice[B, C]
object SelectChoice:
  given value[C](using
      field: FormField[C],
      isSingleDraft: SingleDraft[C],
      isNotOptional: NotGiven[C <:< Option[?]]
  ): SelectChoice[C, C]
  given optional[C](using
      field: FormField[C],
      isSingleDraft: SingleDraft[C],
      isNotOptional: NotGiven[C <:< Option[?]]
  ): SelectChoice[Option[C], C]
sealed trait EnumField[B]:
  type Value
object EnumField:
  type Of[B, V] = EnumField[B] { type Value = V }
  inline given direct[E <: scala.reflect.Enum](using Mirror.SumOf[E]): Of[E, E]
  given optional[E](using field: EnumField[E]): Of[Option[E], field.Value]
object FormUi:
  type DurationValue =
    PositiveDuration | NonNegativeDuration | Option[PositiveDuration] | Option[NonNegativeDuration]
  def colorPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, HexColor | Option[HexColor]],
      onChange: ColorInput.Event => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      isReadOnly: Boolean = false,
      ariaLabel: String = "",
      cls: String = ""
  )(using FormSchema[A]): Html[M]
  inline def color[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => HexColor | Option[HexColor],
      onChange: ColorInput.Event => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      isReadOnly: Boolean = false,
      ariaLabel: String = "",
      cls: String = ""
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A], SingleDraft[B]): Html[M]
  def filePath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, FileContent | Option[FileContent]],
      onChange: FileInput.Event => M,
      elemId: String = "",
      acceptHint: String = ""
  )(using schema: FormSchema[A]): Html[M]
  inline def file[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => FileContent | Option[FileContent],
      onChange: FileInput.Event => M,
      elemId: String = "",
      acceptHint: String = ""
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A], SingleDraft[B]): Html[M]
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
  )(using FormSchema[A], SingleDraft[B]): Html[M]
  def sliderPath[M, A](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, Double],
      onInput: SliderObservation => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
  inline def slider[M, A](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => Double,
      onInput: SliderObservation => M,
      elemId: String = "",
      isDisabled: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  ): Html[M]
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
  ): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A], SingleDraft[B]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  )(using FormSchema[A]): Html[M]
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
  ): Html[M]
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
  ): Html[M]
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
  ): Html[M]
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
  ): Html[M]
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
  )(using FormSchema[A], SingleDraft[B]): Html[M]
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
  )(using FormSchema[A], SingleDraft[B]): Html[M]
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
  )(using formSchema: FormSchema[A], choice: SelectChoice[B, C]): Html[M]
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
  )(using FormSchema[A], SelectChoice[B, C]): Html[M]
  inline def enumChoices[A, B](
      @unused form: CommandFormHandle[?, ?, A],
      inline selector: A => B
  )(using field: EnumField[B]): NonEmptyList[SelectOption[field.Value]]
  def fieldErrorsPath[M, A, B](
      form: CommandFormHandle[?, ?, A],
      field: FormPath[A, B],
      elemId: String = "",
      cls: String = ""
  ): Html[M]
  inline def fieldErrors[M, A, B](
      form: CommandFormHandle[?, ?, A],
      inline selector: A => B,
      elemId: String = "",
      cls: String = ""
  ): Html[M]
  def formErrors[M, A](
      form: CommandFormHandle[?, ?, A],
      elemId: String = "",
      cls: String = ""
  ): Html[M]
  def submitButton[M, A](
      form: CommandFormHandle[?, ?, A],
      idle: String,
      busy: String,
      variant: ButtonVariant = ButtonVariant.Default,
      size: ButtonSize = ButtonSize.Default,
      elemId: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
```

