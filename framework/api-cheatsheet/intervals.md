# Framework API cheat-sheet: intervals (GENERATED — do not edit by hand)

_Intervals: DateTimeInterval, DateInterval, MonthInterval, TimeOfDayInterval_

Import: `import marcel.values.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/values/intervals.scala`
_DateTimeInterval, DateInterval, MonthInterval, TimeOfDayInterval: contains, overlaps, encloses_

```scala
package marcel.values

enum IntervalError(val code: ValidationCode[EmptyTuple]):
  case EndNotAfterStart extends IntervalError(...)
  case TimeOfDayIntervalEmpty extends IntervalError(...)
  case DateIntervalLastBeforeFirst extends IntervalError(...)
  case MonthIntervalLastBeforeFirst
      extends IntervalError(...)
enum IntervalEnd:
  case Inclusive
  case Exclusive
object IntervalEnd:
  given Encoder[IntervalEnd]
  given Decoder[IntervalEnd]
final case class DateTimeInterval private[marcel] (...):
  def duration: Duration
  def contains(instant: Instant): Boolean
  def overlaps(other: DateTimeInterval): Boolean
  def encloses(other: DateTimeInterval): Boolean
object DateTimeInterval:
  def exclusive(start: Instant, end: Instant): Either[IntervalError, DateTimeInterval]
  def starting(start: Instant, length: PositiveDuration): DateTimeInterval
  given Encoder[DateTimeInterval]
  given Decoder[DateTimeInterval]
  given Ordering[DateTimeInterval]
sealed trait DateInterval:
  def start: LocalDate
  def end: LocalDate
  def last: LocalDate = …
  def count: Long = …
  def contains(date: LocalDate): Boolean = …
  def overlaps(other: DateInterval): Boolean = …
  def encloses(other: DateInterval): Boolean = …
  def dates: LazyList[LocalDate] = …
  def toInterval: DateTimeInterval = …
object DateInterval:
  final case class Inclusive private[marcel] (...) extends DateInterval
  object Inclusive:
    def of(first: LocalDate, last: LocalDate): Either[IntervalError, Inclusive]
    given Encoder[Inclusive]
    given Decoder[Inclusive]
  final case class Exclusive private[marcel] (...) extends DateInterval
  object Exclusive:
    def of(start: LocalDate, end: LocalDate): Either[IntervalError, Exclusive]
    given Encoder[Exclusive]
    given Decoder[Exclusive]
  given encoder: Encoder[DateInterval]
sealed trait MonthInterval:
  def start: YearMonth
  def end: YearMonth
  def last: YearMonth = …
  def count: Long = …
  def contains(month: YearMonth): Boolean = …
  def overlaps(other: MonthInterval): Boolean = …
  def encloses(other: MonthInterval): Boolean = …
object MonthInterval:
  final case class Inclusive private[marcel] (...) extends MonthInterval
  object Inclusive:
    def of(first: YearMonth, last: YearMonth): Either[IntervalError, Inclusive]
    given Encoder[Inclusive]
    given Decoder[Inclusive]
  final case class Exclusive private[marcel] (...) extends MonthInterval
  object Exclusive:
    def of(start: YearMonth, end: YearMonth): Either[IntervalError, Exclusive]
    given Encoder[Exclusive]
    given Decoder[Exclusive]
  given encoder: Encoder[MonthInterval]
final case class TimeOfDayInterval private[marcel] (...):
  def crossesMidnight: Boolean
  def contains(time: LocalTime): Boolean
  def overlaps(other: TimeOfDayInterval): Boolean
  def encloses(other: TimeOfDayInterval): Boolean
  def on(date: LocalDate): DateTimeInterval
object TimeOfDayInterval:
  def exclusive(start: LocalTime, end: LocalTime): Either[IntervalError, TimeOfDayInterval]
  given Encoder[TimeOfDayInterval]
  given Decoder[TimeOfDayInterval]
```

