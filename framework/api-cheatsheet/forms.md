# Framework API cheat-sheet: forms (GENERATED — do not edit by hand)

_Command forms: CommandFormHandle, the state every FormUi field reads and updates_

Import: `import marcel.page.*`, `import marcel.forms.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/js/page/CommandFormHandle.scala`
_CommandFormHandle — a command form's values, errors and submit_

```scala
package marcel.page

final case class CommandFormHandle[S, AuthContext, A](
    spec: CommandSpec[S, AuthContext, A, Any],
    handle: FormHandle[A],
    lastReqId: Option[ClientReqId] = None,
    resetOnConfirm: Boolean = false,
    pendingEdits: Option[Map[String, String]] = None,
    confirmed: Boolean = false,
    private[marcel] val sliderRegistrations: Map[String, SliderRegistration] = Map.empty,
    private[marcel] val fileInputs: Map[String, FileInput.State] = Map.empty,
    private[marcel] val colorInputOwner: Option[ColorInput.Owner],
    private[marcel] val colorEditors: Map[String, ColorInput.Editor] = Map.empty,
    private[marcel] val submission: Option[CommandFormHandle.Submission[A]] = None,
    private[marcel] val editConflict: Option[EditConflict] = None,
    private[marcel] val fieldRefusal: Option[FieldRefusal] = None
):
  inline def editing[Shape](
      inline field: A => Patch[Shape],
      ref: RefTo[PatchShape.EntityOf[Shape]]
  ): CommandFormHandle[S, AuthContext, A]
  def bind(db: TypedDb[S])(using
      formSchema: FormSchema[A]
  ): SliceOne[CommandFormHandle[S, AuthContext, A]]
  def conflict: Option[Conflict[A]]
  def conflictMessage: Option[Message]
  def useCurrent[B](field: FormPath[A, B])(using
      formSchema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  inline def useCurrent[B](inline selector: A => B)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  def updateColorInput(
      field: FormPath[A, HexColor | Option[HexColor]],
      event: ColorInput.Event
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  inline def updateColorInput(
      inline selector: A => HexColor | Option[HexColor],
      event: ColorInput.Event
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  def withFileInput(field: FormPath[A, FileContent | Option[FileContent]])(using
      schema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  inline def withFileInput(inline selector: A => FileContent | Option[FileContent])(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  def updateFileInput(
      field: FormPath[A, FileContent | Option[FileContent]],
      event: FileInput.Event
  )(using schema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def updateFileInput(
      inline selector: A => FileContent | Option[FileContent],
      event: FileInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def clearOnConfirm: CommandFormHandle[S, AuthContext, A]
  def edits: Map[String, String]
  def errors: Map[String, List[ValidationError]]
  def formErrors: List[ValidationError]
  def submitting: Boolean
  def valueOf(field: String): String
  def valueOf[B](field: FormPath[A, B])(using SingleDraft[B]): String
  inline def valueOf[B](inline selector: A => B)(using SingleDraft[B]): String
  def errorsOf(field: String): List[ValidationError]
  def errorsOf[B](field: FormPath[A, B]): List[ValidationError]
  inline def errorsOf[B](inline selector: A => B): List[ValidationError]
  def setInput(
      field: String,
      observation: Input.Observation
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setInput[B](
      field: FormPath[A, B],
      observation: Input.Observation
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A]
  inline def setInput[B](
      inline selector: A => B,
      observation: Input.Observation
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A]
  def setDurationInput(
      field: FormPath[A, FormUi.DurationValue],
      observation: Input.Observation
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setDurationInput(
      inline selector: A => FormUi.DurationValue,
      observation: Input.Observation
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setDraft(field: String, raw: String): CommandFormHandle[S, AuthContext, A]
  def setDraft[B](field: FormPath[A, B], raw: String)(using
      SingleDraft[B]
  ): CommandFormHandle[S, AuthContext, A]
  inline def setDraft[B](
      inline selector: A => B,
      raw: String
  )(using SingleDraft[B]): CommandFormHandle[S, AuthContext, A]
  def setDateInput(
      field: FormPath[A, LocalDate | Option[LocalDate]],
      event: DateInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setDateInput(
      inline selector: A => LocalDate | Option[LocalDate],
      event: DateInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setDateTimeInput(
      field: FormPath[A, Instant | Option[Instant]],
      event: DateTimeInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setDateTimeInput(
      inline selector: A => Instant | Option[Instant],
      event: DateTimeInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def withDateBounds(
      field: FormPath[A, LocalDate | Option[LocalDate]],
      bounds: DateBounds
  ): CommandFormHandle[S, AuthContext, A]
  inline def withDateBounds(
      inline selector: A => LocalDate | Option[LocalDate],
      bounds: DateBounds
  ): CommandFormHandle[S, AuthContext, A]
  def setMonthInput(
      field: FormPath[A, YearMonth | Option[YearMonth]],
      event: MonthInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setMonthInput(
      inline selector: A => YearMonth | Option[YearMonth],
      event: MonthInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setWeekInput(
      field: FormPath[A, YearWeek | Option[YearWeek]],
      event: WeekInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setWeekInput(
      inline selector: A => YearWeek | Option[YearWeek],
      event: WeekInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def withMonthBounds(
      field: FormPath[A, YearMonth | Option[YearMonth]],
      bounds: MonthBounds
  ): CommandFormHandle[S, AuthContext, A]
  inline def withMonthBounds(
      inline selector: A => YearMonth | Option[YearMonth],
      bounds: MonthBounds
  ): CommandFormHandle[S, AuthContext, A]
  def setTimeInput(
      field: FormPath[A, LocalTime | Option[LocalTime]],
      event: TimeInput.Event
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setTimeInput(
      inline selector: A => LocalTime | Option[LocalTime],
      event: TimeInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setDateTimeIntervalInput(
      field: FormPath[A, DateTimeInterval | Option[DateTimeInterval]],
      event: DateTimeIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setDateTimeIntervalInput(
      inline selector: A => DateTimeInterval | Option[DateTimeInterval],
      event: DateTimeIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setDateIntervalInput(
      field: FormPath[A, DateInterval | Option[DateInterval]],
      event: DateIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setDateIntervalInput(
      inline selector: A => DateInterval | Option[DateInterval],
      event: DateIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setMonthIntervalInput(
      field: FormPath[A, MonthInterval | Option[MonthInterval]],
      event: MonthIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setMonthIntervalInput(
      inline selector: A => MonthInterval | Option[MonthInterval],
      event: MonthIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setTimeOfDayIntervalInput(
      field: FormPath[A, TimeOfDayInterval | Option[TimeOfDayInterval]],
      event: TimeOfDayIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  inline def setTimeOfDayIntervalInput(
      inline selector: A => TimeOfDayInterval | Option[TimeOfDayInterval],
      event: TimeOfDayIntervalInput.Event
  )(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def setSelectInput[B](
      field: FormPath[A, B],
      observation: Select.Observation[String]
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A]
  inline def setSelectInput[B](
      inline selector: A => B,
      observation: Select.Observation[String]
  )(using FormSchema[A], SingleDraft[B]): CommandFormHandle[S, AuthContext, A]
  def withTimeRules(
      field: FormPath[A, LocalTime | Option[LocalTime]],
      rules: TimeRules
  ): CommandFormHandle[S, AuthContext, A]
  inline def withTimeRules(
      inline selector: A => LocalTime | Option[LocalTime],
      rules: TimeRules
  ): CommandFormHandle[S, AuthContext, A]
  def setValue[B, V](field: FormPath[A, B], value: V)(using
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A]
  inline def setValue[B, V](inline selector: A => B, value: V)(using
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A]
  def chooseValue[B, V](field: FormPath[A, B], value: V)(using
      FormSchema[A],
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A]
  inline def chooseValue[B, V](inline selector: A => B, value: V)(using
      FormSchema[A],
      V <:< B,
      FormField[B]
  ): CommandFormHandle[S, AuthContext, A]
  def registerSlider(
      field: FormPath[A, Double],
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  )(using
      formSchema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  inline def registerSlider(
      inline selector: A => Double,
      rules: SliderRules,
      evaluator: SliderRangeEvaluator
  )(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  def withSliderRules(
      field: FormPath[A, Double],
      rules: SliderRules
  ): CommandFormHandle[S, AuthContext, A]
  inline def withSliderRules(
      inline selector: A => Double,
      rules: SliderRules
  ): CommandFormHandle[S, AuthContext, A]
  def sliderSelection(field: FormPath[A, Double]): SliderSelection
  def sliderResult(field: FormPath[A, Double]): Either[SliderError, Double]
  def setSliderInput(
      field: FormPath[A, Double],
      observation: SliderObservation
  ): CommandFormHandle[S, AuthContext, A]
  inline def setSliderInput(
      inline selector: A => Double,
      observation: SliderObservation
  ): CommandFormHandle[S, AuthContext, A]
  def setNumberInput[B](field: FormPath[A, B], event: NumberInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  inline def setNumberInput[B](inline selector: A => B, event: NumberInput.Event)(using
      FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
  def withErrors(errors: List[ValidationError]): CommandFormHandle[S, AuthContext, A]
  def clearErrors: CommandFormHandle[S, AuthContext, A]
  def reset: CommandFormHandle[S, AuthContext, A]
  def parse(using formSchema: FormSchema[A]): Either[List[ValidationError], A]
  def validate(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def submit(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  def submit(
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  def hasEdits(using FormSchema[A]): Boolean
  inline def submit[B, C](inline selector: A => B, choices: NonEmptyList[SelectOption[C]])(using
      FormSchema[A],
      SelectChoice[B, C]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  inline def submit[B, C](
      inline selector: A => B,
      choices: NonEmptyList[SelectOption[C]],
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  )(using
      FormSchema[A],
      SelectChoice[B, C]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  def submit(choices: NonEmptyList[FieldChoices[A]])(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  def submit(
      choices: NonEmptyList[FieldChoices[A]],
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  )(using
      FormSchema[A]
  ): (CommandFormHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext])
  def choicesFor[B, C](field: FormPath[A, B], choices: NonEmptyList[SelectOption[C]])(using
      choice: SelectChoice[B, C]
  ): FieldChoices[A]
  inline def choicesFor[B, C](inline selector: A => B, choices: NonEmptyList[SelectOption[C]])(using
      SelectChoice[B, C]
  ): FieldChoices[A]
  def confirm(clientReqId: ClientReqId): CommandFormHandle[S, AuthContext, A]
  def resetAfter(clientReqId: ClientReqId): CommandFormHandle[S, AuthContext, A]
  def reject(
      clientReqId: ClientReqId,
      errors: List[OperationError]
  ): CommandFormHandle[S, AuthContext, A]
  def fail(
      clientReqId: ClientReqId,
      code: String = FrameworkErrors.CommandHttpError,
      message: Message = Message(FrameworkCopy.commandHttpError)
  ): CommandFormHandle[S, AuthContext, A]
  def clearConfirmed: CommandFormHandle[S, AuthContext, A]
final class FieldChoices[A] private (...)
object CommandFormHandle:
  def unapply[S, AuthContext, A](form: CommandFormHandle[S, AuthContext, A])
  def apply[S, AuthContext, A](
      spec: CommandSpec[S, AuthContext, A, Any],
      handle: FormHandle[A]
  )(using formSchema: FormSchema[A]): CommandFormHandle[S, AuthContext, A]
  def from[S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])(using
      formSchema: FormSchema[A]
  ): CommandFormHandle[S, AuthContext, A]
extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def form(using FormSchema[A]): CommandFormHandle[S, AuthContext, A]
```

## `framework/shared/forms/FormPath.scala`
_FormPath — a typed path to one command-form field_

```scala
package marcel.forms

final case class FormPath[-A, +B](name: String)
object FormPath:
  inline def select[A, B](inline selector: A => B): FormPath[A, B]
  def within[A]: Within[A]
  final class Within[A] private[FormPath] (...):
    inline def apply[S](inline patch: A => Patch[S])[B](inline shapeField: S => B): FormPath[A, B]
  inline def field[A, B](inline selector: A => B): FormPath[A, B]
```

## `framework/shared/forms/FormSchema.scala`
_FormSchema — the form a command's args derive_

```scala
package marcel.forms

trait FormSchema[A]:
  def form: SchemaForm
  def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], A]
object FormSchema extends LowPriorityFormSchema:
  final class Impl[A] private[marcel] (...) extends FormSchema[A]:
    def this(form: SchemaForm, decoder: Decoder[A], validator: MarcelValidator[A])
    def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], A]
  def apply[A](using formSchema: FormSchema[A]): SchemaForm
  given entity[A](using entityDef: EntityDef[A]): FormSchema[A] with
    def form: SchemaForm
    def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], A]
trait LowPriorityFormSchema:
  inline given product[A](using
      mirror: Mirror.ProductOf[A],
      decoder: Decoder[A],
      validator: MarcelValidator[A]
  ): FormSchema[A]
```

