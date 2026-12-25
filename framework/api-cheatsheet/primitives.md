# Framework API cheat-sheet: primitives (GENERATED — do not edit by hand)

_Domain primitives: NonEmptyString, MoneyCents, BoundedInt, durations, YearWeek, Email, …_

Import: `import marcel.values.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/values/domainPrimitives.scala`
_Domain primitives: NonEmptyString, MoneyCents, BoundedInt, …_

```scala
package marcel.values

enum DomainPrimitiveFailure(val code: String):
  case MustBeNonEmpty extends DomainPrimitiveFailure(...)
  case MustBePositive extends DomainPrimitiveFailure(...)
  case MustBeNonNegative extends DomainPrimitiveFailure(...)
  case MinLength extends DomainPrimitiveFailure(...)
  case MaxLength extends DomainPrimitiveFailure(...)
  case LengthOutOfRange extends DomainPrimitiveFailure(...)
  case MustBeBetween extends DomainPrimitiveFailure(...)
  case InvalidUrl extends DomainPrimitiveFailure(...)
  case InvalidSlug extends DomainPrimitiveFailure(...)
  case InvalidEmail extends DomainPrimitiveFailure(...)
type NonBlankStringConstraint = Not[Blank]
opaque type NonEmptyString
object NonEmptyString:
  val Code = DomainPrimitiveFailure.MustBeNonEmpty.code
  def parse(raw: String): Either[DomainPrimitiveFailure, NonEmptyString]
  def unsafe(value: String): NonEmptyString
  def parseOrElse(raw: String, fallback: NonEmptyString): NonEmptyString
  extension (value: NonEmptyString) def value: String
  given Encoder[NonEmptyString]
  given Decoder[NonEmptyString]
  given Ordering[NonEmptyString]
  given MarcelPrimitive[NonEmptyString] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type PositiveInt
object PositiveInt:
  val Code = DomainPrimitiveFailure.MustBePositive.code
  def parse(raw: Int): Either[DomainPrimitiveFailure, PositiveInt]
  def unsafe(value: Int): PositiveInt
  extension (value: PositiveInt)
    def value: Int
    def toLong: Long
  given Encoder[PositiveInt]
  given Decoder[PositiveInt]
  given Ordering[PositiveInt]
  given MarcelPrimitive[PositiveInt] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type NonNegativeInt
object NonNegativeInt:
  val Code = DomainPrimitiveFailure.MustBeNonNegative.code
  def parse(raw: Int): Either[DomainPrimitiveFailure, NonNegativeInt]
  def unsafe(value: Int): NonNegativeInt
  extension (value: NonNegativeInt)
    def value: Int
    def toLong: Long
  given Encoder[NonNegativeInt]
  given Decoder[NonNegativeInt]
  given Ordering[NonNegativeInt]
  given MarcelPrimitive[NonNegativeInt] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type PositiveLong
object PositiveLong:
  val Code = DomainPrimitiveFailure.MustBePositive.code
  def parse(raw: Long): Either[DomainPrimitiveFailure, PositiveLong]
  def unsafe(value: Long): PositiveLong
  extension (value: PositiveLong)
    def value: Long
    def toInt: Int
  given Encoder[PositiveLong]
  given Decoder[PositiveLong]
  given Ordering[PositiveLong]
  given MarcelPrimitive[PositiveLong] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type NonNegativeLong
object NonNegativeLong:
  val Code = DomainPrimitiveFailure.MustBeNonNegative.code
  def parse(raw: Long): Either[DomainPrimitiveFailure, NonNegativeLong]
  def unsafe(value: Long): NonNegativeLong
  extension (value: NonNegativeLong)
    def value: Long
    def toInt: Int
  given Encoder[NonNegativeLong]
  given Decoder[NonNegativeLong]
  given Ordering[NonNegativeLong]
  given MarcelPrimitive[NonNegativeLong] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type MinLengthString[N <: Int]
object MinLengthString:
  val Code = DomainPrimitiveFailure.MinLength.code
  def parse[N <: Int & Singleton](
      raw: String
  )(using min: ValueOf[N]): Either[DomainPrimitiveFailure, MinLengthString[N]]
  def unsafe[N <: Int & Singleton](value: String)(using ValueOf[N]): MinLengthString[N]
  extension [N <: Int](value: MinLengthString[N]) def value: String
  given [N <: Int & Singleton]: Encoder[MinLengthString[N]]
  given [N <: Int & Singleton](using ValueOf[N]): Decoder[MinLengthString[N]]
  given [N <: Int & Singleton]: Ordering[MinLengthString[N]]
  inline given primitive[N <: Int & Singleton](using
      @scala.annotation.unused value: ValueOf[N]
  ): MarcelPrimitive[MinLengthString[N]]
opaque type MaxLengthString[N <: Int]
object MaxLengthString:
  val Code = DomainPrimitiveFailure.MaxLength.code
  def parse[N <: Int & Singleton](
      raw: String
  )(using max: ValueOf[N]): Either[DomainPrimitiveFailure, MaxLengthString[N]]
  def unsafe[N <: Int & Singleton](value: String)(using ValueOf[N]): MaxLengthString[N]
  extension [N <: Int](value: MaxLengthString[N]) def value: String
  given [N <: Int & Singleton]: Encoder[MaxLengthString[N]]
  given [N <: Int & Singleton](using ValueOf[N]): Decoder[MaxLengthString[N]]
  given [N <: Int & Singleton]: Ordering[MaxLengthString[N]]
  inline given primitive[N <: Int & Singleton](using
      @scala.annotation.unused value: ValueOf[N]
  ): MarcelPrimitive[MaxLengthString[N]]
opaque type LengthString[Min <: Int, Max <: Int]
object LengthString:
  val Code = DomainPrimitiveFailure.LengthOutOfRange.code
  def parse[Min <: Int & Singleton, Max <: Int & Singleton](raw: String)(using
      min: ValueOf[Min],
      max: ValueOf[Max]
  ): Either[DomainPrimitiveFailure, LengthString[Min, Max]]
  def unsafe[Min <: Int & Singleton, Max <: Int & Singleton](value: String)(using
      ValueOf[Min],
      ValueOf[Max]
  ): LengthString[Min, Max]
  extension [Min <: Int, Max <: Int](value: LengthString[Min, Max]) def value: String
  given [Min <: Int & Singleton, Max <: Int & Singleton]: Encoder[LengthString[Min, Max]]
  given [Min <: Int & Singleton, Max <: Int & Singleton](using
      ValueOf[Min],
      ValueOf[Max]
  ): Decoder[LengthString[Min, Max]]
  given [Min <: Int & Singleton, Max <: Int & Singleton]: Ordering[LengthString[Min, Max]]
  inline given primitive[Min <: Int & Singleton, Max <: Int & Singleton](using
      @scala.annotation.unused min: ValueOf[Min],
      @scala.annotation.unused max: ValueOf[Max]
  ): MarcelPrimitive[LengthString[Min, Max]]
opaque type BoundedInt[Min <: Int, Max <: Int]
object BoundedInt:
  val Code = DomainPrimitiveFailure.MustBeBetween.code
  def parse[Min <: Int & Singleton, Max <: Int & Singleton](raw: Int)(using
      min: ValueOf[Min],
      max: ValueOf[Max]
  ): Either[DomainPrimitiveFailure, BoundedInt[Min, Max]]
  def unsafe[Min <: Int & Singleton, Max <: Int & Singleton](value: Int)(using
      ValueOf[Min],
      ValueOf[Max]
  ): BoundedInt[Min, Max]
  extension [Min <: Int, Max <: Int](value: BoundedInt[Min, Max])
    def value: Int
    def toLong: Long
  given [Min <: Int & Singleton, Max <: Int & Singleton]: Encoder[BoundedInt[Min, Max]]
  given [Min <: Int & Singleton, Max <: Int & Singleton](using
      ValueOf[Min],
      ValueOf[Max]
  ): Decoder[BoundedInt[Min, Max]]
  given [Min <: Int & Singleton, Max <: Int & Singleton]: Ordering[BoundedInt[Min, Max]]
  inline given primitive[Min <: Int & Singleton, Max <: Int & Singleton](using
      @scala.annotation.unused min: ValueOf[Min],
      @scala.annotation.unused max: ValueOf[Max]
  ): MarcelPrimitive[BoundedInt[Min, Max]]
opaque type UrlString
object UrlString:
  val Code = DomainPrimitiveFailure.InvalidUrl.code
  def parse(raw: String): Either[DomainPrimitiveFailure, UrlString]
  def unsafe(value: String): UrlString
  inline def apply(inline literal: String): UrlString
  extension (value: UrlString) def value: String
  given Encoder[UrlString]
  given Decoder[UrlString]
  given Ordering[UrlString]
  given MarcelPrimitive[UrlString] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type HexColor
enum HexColorError:
  case InvalidFormat
  def code: String
object HexColor:
  val Code = "INVALID_HEX_COLOR"
  def parse(raw: String): Either[HexColorError, HexColor]
  def unsafe(value: String): HexColor
  extension (value: HexColor) def value: String
  given Encoder[HexColor]
  given Decoder[HexColor]
  given Ordering[HexColor]
  given MarcelPrimitive[HexColor] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type Slug
object Slug:
  val Code = DomainPrimitiveFailure.InvalidSlug.code
  def parse(raw: String): Either[DomainPrimitiveFailure, Slug]
  def unsafe(value: String): Slug
  extension (value: Slug) def value: String
  given Encoder[Slug]
  given Decoder[Slug]
  given Ordering[Slug]
  given MarcelPrimitive[Slug] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type PhoneNumber
enum PhoneNumberError:
  case InvalidFormat
  def code: String
object PhoneNumber:
  val Code = "INVALID_PHONE"
  def parse(raw: String): Either[PhoneNumberError, PhoneNumber]
  def unsafe(value: String): PhoneNumber
  extension (value: PhoneNumber)
    def value: String
    def digits: String
  given Encoder[PhoneNumber]
  given Decoder[PhoneNumber]
  given Ordering[PhoneNumber]
  given MarcelPrimitive[PhoneNumber] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type MoneyCents[Currency <: String]
object MoneyCents:
  val Code = DomainPrimitiveFailure.MustBeNonNegative.code
  def parse[Currency <: String & Singleton](
      raw: Long
  ): Either[DomainPrimitiveFailure, MoneyCents[Currency]]
  def unsafe[Currency <: String & Singleton](value: Long): MoneyCents[Currency]
  extension [Currency <: String](value: MoneyCents[Currency])
    def value: Long
    def toInt: Int
  given [Currency <: String & Singleton]: Encoder[MoneyCents[Currency]]
  given [Currency <: String & Singleton]: Decoder[MoneyCents[Currency]]
  given [Currency <: String & Singleton]: Ordering[MoneyCents[Currency]]
  inline given primitive[Currency <: String & Singleton](using
      @scala.annotation.unused currency: ValueOf[Currency]
  ): MarcelPrimitive[MoneyCents[Currency]]
enum DurationUnit(val millis: Long):
  case Minutes extends DurationUnit(...)
  case Hours extends DurationUnit(...)
  case Days extends DurationUnit(...)
object DurationUnit:
  given Encoder[DurationUnit]
  given Decoder[DurationUnit]
opaque type NonNegativeDuration
object NonNegativeDuration:
  def ofMillis(millis: Long): Either[DomainPrimitiveFailure, NonNegativeDuration]
  def ofMinutes(minutes: Long): Either[DomainPrimitiveFailure, NonNegativeDuration]
  def ofHours(hours: Long): Either[DomainPrimitiveFailure, NonNegativeDuration]
  def ofDays(days: Long): Either[DomainPrimitiveFailure, NonNegativeDuration]
  def from(duration: FiniteDuration): Either[DomainPrimitiveFailure, NonNegativeDuration]
  extension (duration: NonNegativeDuration)
    def value: FiniteDuration
    def millis: Long
  given Encoder[NonNegativeDuration]
  given Decoder[NonNegativeDuration]
  given Ordering[NonNegativeDuration]
  given MarcelPrimitive[NonNegativeDuration] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
opaque type PositiveDuration
object PositiveDuration:
  def ofMillis(millis: Long): Either[DomainPrimitiveFailure, PositiveDuration]
  def ofMinutes(minutes: Long): Either[DomainPrimitiveFailure, PositiveDuration]
  def ofHours(hours: Long): Either[DomainPrimitiveFailure, PositiveDuration]
  def ofDays(days: Long): Either[DomainPrimitiveFailure, PositiveDuration]
  def from(duration: FiniteDuration): Either[DomainPrimitiveFailure, PositiveDuration]
  extension (duration: PositiveDuration)
    def value: FiniteDuration
    def millis: Long
  given Encoder[PositiveDuration]
  given Decoder[PositiveDuration]
  given Ordering[PositiveDuration]
  given MarcelPrimitive[PositiveDuration] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
```

## `framework/shared/values/YearWeek.scala`
_YearWeek — a validated ISO week-based year and week_

```scala
package marcel.values

enum YearWeekError:
  case Invalid
  def code: String
  def atField(field: String): ValidationError.Field
final class YearWeek private (...)
object YearWeek:
  val Code = "INVALID_WEEK"
  def parse(raw: String): Either[YearWeekError, YearWeek]
  def unsafe(raw: String): YearWeek
  given Encoder[YearWeek]
  given Decoder[YearWeek]
  given Ordering[YearWeek]
  given MarcelPrimitive[YearWeek] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
```

## `framework/shared/values/Email.scala`
_Email — a parsed, canonical email address_

```scala
package marcel.values

opaque type Email
object Email:
  def parse(raw: String): Either[DomainPrimitiveFailure, Email]
  def unsafe(s: String): Email
  extension (e: Email) def value: String
  given Encoder[Email]
  given Decoder[Email]
  given MarcelPrimitive[Email] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
  given KeyEncoder[Email]
  given KeyDecoder[Email]
  given Ordering[Email]
```

