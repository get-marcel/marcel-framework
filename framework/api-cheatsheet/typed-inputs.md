# Framework API cheat-sheet: typed-inputs (GENERATED — do not edit by hand)

_marcel.ui typed inputs: number, date, month, week, date-time, money, time, color, file and intervals_

Import: `import marcel.ui.*`, `import marcel.forms.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/js/ui/NumberInput.scala`
_marcel.ui typed native numeric editing_

```scala
package marcel.ui

enum NumberStep:
  case Any
  case Fixed(value: Double)
final case class NumberHints(
    min: Option[Double] = None,
    max: Option[Double] = None,
    step: NumberStep = NumberStep.Fixed(1)
)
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
    def updated(event: Event): State
    def reset(value: Option[BigDecimal] = None): State
  object State:
    val empty: State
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
  ): Html[M]
```

## `framework/shared/forms/NumberDraft.scala`
_NumberDraft — native editing evidence and optional number parsing_

```scala
package marcel.forms

enum NumberInputError:
  case Invalid
  def atField(field: String): ValidationError.Field
enum NumberDraft:
  case Raw(text: String)
  case NativeBadInput
  def raw: String
  def hasBadInput: Boolean
  def parse(): Either[NumberInputError, Option[BigDecimal]]
object NumberDraft:
  val empty: NumberDraft
  def fromValue(value: Option[BigDecimal]): NumberDraft
  def fromNative(raw: String, hasBadInput: Boolean): NumberDraft
```

## `framework/js/ui/DateInput.scala`
_marcel.ui typed date, month and date-time inputs_

```scala
package marcel.ui

object DateInput:
  enum Event:
    case Ignored
    case Edited(draft: DateDraft)
    case Validated(draft: DateDraft)
  final case class State(
      draft: DateDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    def reset(value: Option[LocalDate] = None): State
    def updated(event: Event): State
  object State:
    val empty: State
  def parse(raw: String): Either[DateDraftError, Option[LocalDate]]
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
  ): Html[M]
object MonthInput:
  enum Event:
    case Ignored
    case Edited(draft: MonthDraft)
    case Validated(draft: MonthDraft)
  final case class State(
      draft: MonthDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    def reset(value: Option[YearMonth] = None): State
    def updated(event: Event): State
  object State:
    val empty: State
  def parse(raw: String): Either[MonthDraftError, Option[YearMonth]]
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
  ): Html[M]
object DateTimeInput:
  enum Event:
    case Ignored
    case Edited(draft: DateTimeDraft)
    case Validated(draft: DateTimeDraft)
  final case class State(
      draft: DateTimeDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    def reset(value: Option[Instant] = None): State
    def updated(event: Event): State
  object State:
    val empty: State
  def parse(raw: String): Either[DateTimeDraftError, Option[Instant]]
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
  ): Html[M]
```

## `framework/js/ui/WeekInput.scala`
_marcel.ui typed ISO week input_

```scala
package marcel.ui

object WeekInput:
  enum Event:
    case Ignored
    case Edited(draft: WeekDraft)
    case Validated(draft: WeekDraft)
  final case class State(
      draft: WeekDraft,
      shouldValidate: Boolean,
      private[marcel] val inputRevision: InputRevision = InputRevision()
  ):
    def reset(value: Option[YearWeek] = None): State
    def updated(event: Event): State
  object State:
    val empty: State
  def parse(raw: String): Either[YearWeekError, Option[YearWeek]]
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
  ): Html[M]
```

## `framework/shared/forms/WeekDraft.scala`
_WeekDraft — native editing evidence and optional week parsing_

```scala
package marcel.forms

enum WeekDraft:
  case Raw(text: String)
  case NativeBadInput
  def raw: String
  def hasBadInput: Boolean
  def parse(): Either[YearWeekError, Option[YearWeek]]
object WeekDraft:
  val empty: WeekDraft
  def fromValue(value: Option[YearWeek]): WeekDraft
```

## `framework/js/ui/MoneyInput.scala`
_marcel.ui typed locale-aware money input_

```scala
package marcel.ui

object MoneyInput:
  def apply[M](
      value: Input.Value,
      onInput: Input.Observation => M,
      elemId: String,
      placeholder: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      name: String = "",
      ariaLabel: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
```

## `framework/js/ui/TimeInput.scala`
_marcel.ui typed local-time input_

```scala
package marcel.ui

object TimeInput:
  final class Observation private[marcel] (...)
  enum Event:
    case Edited(observation: Observation)
    case Focused(observation: Observation)
    case Validated(observation: Observation)
    case Ignored
  final class State private (...):
    def reset(draft: TimeDraft = TimeDraft.empty): State
    def validate: State
    def updated(event: Event): State
  object State:
    def initial(draft: TimeDraft = TimeDraft.empty): State
  def parse(raw: String): Either[TimeDraftError, Option[LocalTime]]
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
  ): Html[M]
```

## `framework/js/ui/ColorInput.scala`
_marcel.ui typed color selection with explicit confirmation_

```scala
package marcel.ui

object ColorInput:
  final class Event private[ColorInput] (...)
  final class State private[ColorInput] (...):
    def raw: String
    def result: Either[HexColorError, Option[HexColor]]
    def validate: State
    def reset(value: Option[HexColor] = None): State
    def resetDraft(raw: String): State
    def updated(event: Event): (State, Cmd[IO, Nothing])
  object State:
    def initial(value: Option[HexColor] = None): State
    def fromDraft(raw: String): State
  def apply[M](
      value: State,
      onChange: Event => M,
      elemId: String,
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      isReadOnly: Boolean = false,
      ariaLabel: String = "",
      cls: String = ""
  ): Html[M]
```

## `framework/shared/forms/FileContent.scala`
_FileContent — known readable bytes for typed commands_

```scala
package marcel.forms

final case class FileContent(fileName: String, mediaType: Option[String], bytes: Vector[Byte])
    derives MarcelCodec
object FileContent:
  given FormField[FileContent] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
    def draft(value: FileContent, _locale: Locale): FieldDraft
```

## `framework/shared/forms/FileInputError.scala`
_FileInputError — structured selection and reading failures_

```scala
package marcel.forms

enum FileInputError derives EnumCodec:
  case Missing, Reading, Unreadable, TooMany, InvalidContent
  def atField(field: String): ValidationError.Field
```

## `framework/js/ui/FileInput.scala`
_marcel.ui single-file selection and reading_

```scala
package marcel.ui

object FileInput:
  enum Event derives MarcelCodec:
    case Changed(count: Int)
    case Read(owner: String, content: FileContent)
    case ReadFailed(owner: String, error: FileInputError)
    case Clear, Validate
  final class State private (...):
    def result(isRequired: Boolean): Either[FileInputError, Option[FileContent]]
    def updated(event: Event): State
    def validate: State
    def reset(content: Option[FileContent] = None): State
  object State:
    def empty: State
    def initial(content: Option[FileContent]): State
  def apply[M](
      state: State,
      elemId: String,
      onChange: Event => M,
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      acceptHint: String = "",
      name: String = ""
  ): Html[M]
```

## `framework/shared/forms/intervalForm.scala`
_IntervalEndpoint, IntervalEnd and the drafts an interval field edits_

```scala
package marcel.forms

enum IntervalEndpoint:
  case Start, End
sealed trait FieldDraft
object FieldDraft:
  final case class Text(raw: String) extends FieldDraft
sealed trait SingleDraft[B]
object SingleDraft:
  given [B](using NotGiven[B <:< (OwnInput | Option[OwnInput])]): SingleDraft[B]
```

## `framework/js/ui/IntervalInput.scala`
_marcel.ui typed interval inputs: two endpoint controls per field_

```scala
package marcel.ui

final case class IntervalInputEvent[+E](endpoint: IntervalEndpoint, input: E)
object DateTimeIntervalInput:
  type Event = IntervalInputEvent[DateTimeInput.Event]
object DateIntervalInput:
  type Event = IntervalInputEvent[DateInput.Event]
object MonthIntervalInput:
  type Event = IntervalInputEvent[MonthInput.Event]
object TimeOfDayIntervalInput:
  type Event = IntervalInputEvent[TimeInput.Event]
```

