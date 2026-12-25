package marcel.contracts

import io.circe.Encoder
import marcel.core.RefTo
import marcel.entity.{StoredFileRef, User}
import marcel.policy.{PermissionScope, PermissionScopes}
import marcel.schema.LocalTimeWire
import marcel.values.{
  BoundedInt,
  DateInterval,
  DateTimeInterval,
  Email,
  HexColor,
  LengthString,
  MaxLengthString,
  MinLengthString,
  MoneyCents,
  MonthInterval,
  NonEmptyString,
  NonNegativeDuration,
  NonNegativeInt,
  NonNegativeLong,
  PhoneNumber,
  PositiveDuration,
  PositiveInt,
  PositiveLong,
  Slug,
  TimeOfDayInterval,
  UrlString,
  YearWeek
}
import sttp.tapir.{Schema, Validator}

import java.time.{Instant, LocalDate, LocalTime, YearMonth}

import ProductSchemas.{field, product}

// Schemas accept every raw value the decoder accepts, except numeric strings.
object CustomTypeSchemas:

  private val JavaWhitespaceCharacters =
    """\t\n\u000B\f\r\u001C-\u001F \u1680\u2000-\u2006\u2008-\u200A\u2028\u2029\u205F\u3000"""

  private val TrimmedCharacters = """\u0000-\u0020"""

  private val PhoneSeparatorCharacters =
    PhoneNumber.Separators.toList.sorted.map(separator => f"\\u${separator.toInt}%04X").mkString

  private val NonBlankPattern =
    s"^[$JavaWhitespaceCharacters]*[^$JavaWhitespaceCharacters][\\s\\S]*$$"

  private val HttpUrlPattern =
    s"^[$TrimmedCharacters]*[Hh][Tt][Tt][Pp][Ss]?://[^$JavaWhitespaceCharacters/?#]" +
      s"[^$JavaWhitespaceCharacters]*[$TrimmedCharacters]*$$"

  private val SlugPattern =
    val slugWord = """(?:[a-z0-9]|[^\u0000-\u007F])+"""
    s"^[$TrimmedCharacters]*$slugWord(?:-$slugWord)*[$TrimmedCharacters]*$$"

  private val PhoneNumberPattern =
    val digitCount = s"{${PhoneNumber.MinimumDigits},${PhoneNumber.MaximumDigits}}"
    s"^[$TrimmedCharacters]*\\+?(?:[$PhoneSeparatorCharacters]*[0-9])$digitCount" +
      s"[$PhoneSeparatorCharacters]*[$TrimmedCharacters]*$$"

  private val LocalTimePattern =
    """^(?:[01][0-9]|2[0-3]):[0-5][0-9](?::[0-5][0-9](?:\.[0-9]{0,9})?)?$"""

  private val SignedYear = """(?:[0-9]{4}|\+[0-9]{5,10}|-[0-9]{4,10})"""

  private val StoredFileKeyPattern =
    val segment =
      """(?:[^/\\\u0000.][^/\\\u0000]*|\.[^/\\\u0000.][^/\\\u0000]*|\.\.[^/\\\u0000]+)"""
    s"^$segment(?:/$segment)*$$"

  private val YearMonthPattern = "^" + SignedYear + "-(?:0[1-9]|1[0-2])$"

  private val LocalDatePattern = "^" + SignedYear + "-(?:0[1-9]|1[0-2])-(?:0[1-9]|[12][0-9]|3[01])$"

  private enum LengthBounds:
    case AtLeast(minimumUnits: Int)
    case AtMost(maximumUnits: Int)
    case Between(minimumUnits: Int, maximumUnits: Int)

  given emailSchema: Schema[Email] =
    Schema
      .string[Email]
      .description("Email address; surrounding whitespace is trimmed and letters are lowercased")

  given nonEmptyStringSchema: Schema[NonEmptyString] =
    refinedWireSchema(Schema.schemaForString, (_: NonEmptyString).value)(
      Validator.pattern(NonBlankPattern)
    )

  given minLengthStringSchema[N <: Int & Singleton](using
      minimum: ValueOf[N]
  ): Schema[MinLengthString[N]] =
    lengthBoundedSchema(LengthBounds.AtLeast(minimum.value), (_: MinLengthString[N]).value)

  given maxLengthStringSchema[N <: Int & Singleton](using
      maximum: ValueOf[N]
  ): Schema[MaxLengthString[N]] =
    lengthBoundedSchema(LengthBounds.AtMost(maximum.value), (_: MaxLengthString[N]).value)

  given lengthStringSchema[Min <: Int & Singleton, Max <: Int & Singleton](using
      minimum: ValueOf[Min],
      maximum: ValueOf[Max]
  ): Schema[LengthString[Min, Max]] =
    lengthBoundedSchema(
      LengthBounds.Between(minimum.value, maximum.value),
      (_: LengthString[Min, Max]).value
    )

  given urlStringSchema: Schema[UrlString] =
    refinedWireSchema(Schema.schemaForString, (_: UrlString).value)(
      Validator.pattern(HttpUrlPattern)
    )

  given hexColorSchema: Schema[HexColor] =
    refinedWireSchema(Schema.schemaForString, (_: HexColor).value)(
      Validator.pattern("^#[0-9a-fA-F]{6}$"),
      // JSON Schema $ may match before a trailing newline.
      Validator.maxLength(7)
    ).description("RGB hex color; uppercase hex digits normalize to lowercase")

  given yearWeekSchema: Schema[YearWeek] =
    refinedWireSchema(Schema.schemaForString, (_: YearWeek).toString)(
      Validator.pattern("^[0-9]{4,9}-W(?:0[1-9]|[1-4][0-9]|5[0-3])$")
    ).description("ISO week from 0001-W01 through 275760-W37")

  given slugSchema: Schema[Slug] =
    refinedWireSchema(Schema.schemaForString, (_: Slug).value)(Validator.pattern(SlugPattern))

  given phoneNumberSchema: Schema[PhoneNumber] =
    refinedWireSchema(Schema.schemaForString, (_: PhoneNumber).value)(
      Validator.pattern(PhoneNumberPattern)
    )

  given positiveIntSchema: Schema[PositiveInt] =
    refinedWireSchema(Schema.schemaForInt, (_: PositiveInt).value)(Validator.min(1))

  given nonNegativeIntSchema: Schema[NonNegativeInt] =
    refinedWireSchema(Schema.schemaForInt, (_: NonNegativeInt).value)(Validator.min(0))

  given positiveLongSchema: Schema[PositiveLong] =
    refinedWireSchema(Schema.schemaForLong, (_: PositiveLong).value)(Validator.min(1L))

  given nonNegativeDurationSchema: Schema[NonNegativeDuration] =
    refinedWireSchema(Schema.schemaForLong, (_: NonNegativeDuration).millis)(Validator.min(0L))
      .description("Whole milliseconds")

  given positiveDurationSchema: Schema[PositiveDuration] =
    refinedWireSchema(Schema.schemaForLong, (_: PositiveDuration).millis)(Validator.min(1L))
      .description("Whole milliseconds")

  given nonNegativeLongSchema: Schema[NonNegativeLong] =
    refinedWireSchema(Schema.schemaForLong, (_: NonNegativeLong).value)(Validator.min(0L))

  given boundedIntSchema[Min <: Int & Singleton, Max <: Int & Singleton](using
      minimum: ValueOf[Min],
      maximum: ValueOf[Max]
  ): Schema[BoundedInt[Min, Max]] =
    refinedWireSchema(Schema.schemaForInt, (_: BoundedInt[Min, Max]).value)(
      Validator.min(minimum.value),
      Validator.max(maximum.value)
    )

  given moneyCentsSchema[Currency <: String & Singleton](using
      currency: ValueOf[Currency]
  ): Schema[MoneyCents[Currency]] =
    refinedWireSchema(Schema.schemaForLong, (_: MoneyCents[Currency]).value)(Validator.min(0L))
      .description(s"Amount in ${currency.value} cents")

  given refToSchema[E]: Schema[RefTo[E]] = Schema.string[RefTo[E]]

  given storedFileRefSchema: Schema[StoredFileRef] =
    refinedWireSchema(Schema.schemaForString, StoredFileRef.keyOf)(
      Validator.pattern(StoredFileKeyPattern)
    ).description("Stored file key: a relative path with no empty, '.' or '..' segment")

  given permissionScopeSchema: Schema[PermissionScope] = Schema.string[PermissionScope]

  given permissionScopesSchema: Schema[PermissionScopes] =
    given Schema[Set[PermissionScope]] =
      Schema.schemaForIterable[PermissionScope, Set].copy(isOptional = false)
    Schema.derived

  // Derivation trips -Xcheck-macros on User's annotations; fields are listed.
  given userSchema: Schema[User] =
    product[User](
      "marcel.User",
      field("id", refToSchema[User], _.id),
      field("createdAt", MarcelCodecSchemas.epochMillisInstantSchema, _.createdAt),
      field("updatedAt", MarcelCodecSchemas.epochMillisInstantSchema, _.updatedAt),
      field("email", emailSchema, _.email),
      field("isActive", Schema.schemaForBoolean, _.isActive),
      field("scopes", permissionScopesSchema, _.scopes)
    )

  given localTimeSchema: Schema[LocalTime] =
    refinedWireSchema(Schema.schemaForString, LocalTimeWire.format)(
      Validator.pattern(LocalTimePattern)
    )

  given dateTimeIntervalSchema: Schema[DateTimeInterval] =
    intervalSchema[DateTimeInterval, Instant](
      "marcel.DateTimeInterval",
      MarcelCodecSchemas.epochMillisInstantSchema,
      _.start,
      _.end,
      "The end is exclusive and after the start."
    )

  given dateIntervalSchema: Schema[DateInterval] =
    intervalSchema[DateInterval, LocalDate](
      "marcel.DateInterval",
      isoTextSchema(Encoder.encodeLocalDate, LocalDatePattern),
      _.start,
      _.end,
      "The end is the day after the last day, so it is after the start."
    )

  given dateInclusiveSchema: Schema[DateInterval.Inclusive] =
    dateIntervalSchema.as[DateInterval.Inclusive]

  given dateExclusiveSchema: Schema[DateInterval.Exclusive] =
    dateIntervalSchema.as[DateInterval.Exclusive]

  given monthIntervalSchema: Schema[MonthInterval] =
    intervalSchema[MonthInterval, YearMonth](
      "marcel.MonthInterval",
      isoTextSchema(Encoder.encodeYearMonth, YearMonthPattern),
      _.start,
      _.end,
      "The end is the month after the last month, so it is after the start."
    )

  given monthInclusiveSchema: Schema[MonthInterval.Inclusive] =
    monthIntervalSchema.as[MonthInterval.Inclusive]

  given monthExclusiveSchema: Schema[MonthInterval.Exclusive] =
    monthIntervalSchema.as[MonthInterval.Exclusive]

  given timeOfDayIntervalSchema: Schema[TimeOfDayInterval] =
    intervalSchema[TimeOfDayInterval, LocalTime](
      "marcel.TimeOfDayInterval",
      localTimeSchema,
      _.start,
      _.end,
      "The end is exclusive and differs from the start; an end before the start is on the " +
        "next day."
    )

  // Circe's encoder owns the text and always writes a JSON string.
  private def isoTextSchema[T](encoder: Encoder[T], pattern: String): Schema[T] =
    refinedWireSchema(Schema.schemaForString, (value: T) => encoder(value).asString.getOrElse(""))(
      Validator.pattern(pattern)
    )

  private def intervalSchema[I, Point](
      name: String,
      endpoint: Schema[Point],
      start: I => Point,
      end: I => Point,
      rule: String
  ): Schema[I] =
    product[I](name, field("start", endpoint, start), field("end", endpoint, end))
      .description(rule)

  private def refinedWireSchema[Wire, T](wireSchema: Schema[Wire], wireValue: T => Wire)(
      validators: Validator[Wire]*
  ): Schema[T] =
    validators.foldLeft(wireSchema.as[T])((schema, validator) =>
      schema.validate(validator.contramap(wireValue))
    )

  // JSON Schema counts code points; a code point is at most two UTF-16 units.
  private def lengthBoundedSchema[T](bounds: LengthBounds, wireValue: T => String): Schema[T] =
    val minimumUnits = bounds match
      case LengthBounds.AtLeast(units) => Some(units)
      case LengthBounds.Between(units, _) => Some(units)
      case LengthBounds.AtMost(_) => None
    val maximumUnits = bounds match
      case LengthBounds.AtMost(units) => Some(units)
      case LengthBounds.Between(_, units) => Some(units)
      case LengthBounds.AtLeast(_) => None
    val nonBlankValidator =
      minimumUnits.filter(_ >= 1).map(_ => Validator.pattern[String](NonBlankPattern))
    val minimumCodePoints = minimumUnits.map(units => (units + 1) / 2).filter(_ >= 1)
    val boundDescriptions =
      minimumUnits.map(units => s"at least $units") ++ maximumUnits.map(units => s"at most $units")
    val validators =
      nonBlankValidator.toList ++
        minimumCodePoints.map(Validator.minLength[String](_)) ++
        maximumUnits.map(Validator.maxLength[String](_))
    refinedWireSchema(Schema.schemaForString, wireValue)(validators*)
      .description(s"${boundDescriptions.mkString(" and ").capitalize} UTF-16 code units long")

// MarcelCodec writes Instant as epoch millis; Circe's default writes ISO text.
object MarcelCodecSchemas:
  export CustomTypeSchemas.given

  given epochMillisInstantSchema: Schema[Instant] =
    Schema.schemaForLong.as[Instant].description("Milliseconds since the Unix epoch")

  given requiredList[T](using elementSchema: Schema[T]): Schema[List[T]] =
    elementSchema.asIterable[List].copy(isOptional = false)
