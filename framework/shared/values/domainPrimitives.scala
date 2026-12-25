package marcel.values

import marcel.codec.{UrlOriginParser, UrlStringLiteral}
import marcel.core.{FieldDef, FrameworkErrors, NumberKind}
import marcel.forms.{FieldConstraint, MarcelPrimitive}

import marcel.platform.*
import io.circe.{Decoder, Encoder}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import java.util.concurrent.TimeUnit
import scala.compiletime.constValue
import scala.concurrent.duration.FiniteDuration

enum DomainPrimitiveFailure(val code: String):
  case MustBeNonEmpty extends DomainPrimitiveFailure("MUST_BE_NON_EMPTY")
  case MustBePositive extends DomainPrimitiveFailure("MUST_BE_POSITIVE")
  case MustBeNonNegative extends DomainPrimitiveFailure("MUST_BE_NON_NEGATIVE")
  case MinLength extends DomainPrimitiveFailure("MIN_LENGTH")
  case MaxLength extends DomainPrimitiveFailure("MAX_LENGTH")
  case LengthOutOfRange extends DomainPrimitiveFailure("LENGTH_OUT_OF_RANGE")
  case MustBeBetween extends DomainPrimitiveFailure("MUST_BE_BETWEEN")
  case InvalidUrl extends DomainPrimitiveFailure(FrameworkErrors.InvalidUrl)
  case InvalidSlug extends DomainPrimitiveFailure("INVALID_SLUG")
  case InvalidEmail extends DomainPrimitiveFailure("INVALID_EMAIL")

type NonBlankStringConstraint = Not[Blank]
opaque type NonEmptyString = String :| NonBlankStringConstraint

/** Non-blank text.
  *
  * Like every string primitive in this file it is a pure constraint: `parse` accepts or rejects, it
  * never rewrites the value. `" ab "` parses to `" ab "`, spaces included — only an all-whitespace
  * (or empty) input is rejected, because whitespace-only is how a missing value arrives from a
  * browser. Normalization belongs to the input layer (`SchemaForm.coerce` trims what a form
  * submits) or to a primitive whose whole point IS a canonical form ([[Email]], [[UrlString]],
  * [[Slug]]). Same reasoning as Zod: `z.string().min(1)` does not trim; `.trim()` is a separate,
  * explicit transform.
  */
object NonEmptyString:
  val Code = DomainPrimitiveFailure.MustBeNonEmpty.code

  def parse(raw: String): Either[DomainPrimitiveFailure, NonEmptyString] =
    if raw == null then Left(DomainPrimitiveFailure.MustBeNonEmpty)
    else
      raw
        .refineEither[NonBlankStringConstraint]
        .left
        .map(_ => DomainPrimitiveFailure.MustBeNonEmpty)

  /** Parse-or-throw. Every `unsafe` constructor in this file shares one contract: identical
    * validation + normalization to `parse`, throwing `IllegalArgumentException(code)` instead of
    * returning `Left`. There is no constructor that bypasses validation — `unsafe` only trades the
    * `Either` for an exception. Use it for literals known good at write time (tests, seed
    * migrations, effect config); user input goes through `parse` so the caller can surface a 422.
    */
  def unsafe(value: String): NonEmptyString =
    parse(value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  /** Parse, falling back to `fallback` when `raw` is null or blank.
    *
    * For the common case where absence is not an error and the caller already has a sensible
    * default (a display label, a document/product identifier, a fixed prefix): it hands back the
    * value directly instead of an `Either` the caller would only ever `getOrElse`. Reach for
    * [[parse]] when a blank input must surface as a failure the caller reports.
    */
  def parseOrElse(raw: String, fallback: NonEmptyString): NonEmptyString =
    parse(raw).getOrElse(fallback)

  extension (value: NonEmptyString) def value: String = value

  given Encoder[NonEmptyString] = Encoder[String].contramap(_.value)
  given Decoder[NonEmptyString] = Decoder[String].emap(parse(_).left.map(_.code))
  given Ordering[NonEmptyString] = Ordering[String].on(_.value)

  given MarcelPrimitive[NonEmptyString] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.NonBlank)

opaque type PositiveInt = Int :| Positive

object PositiveInt:
  val Code = DomainPrimitiveFailure.MustBePositive.code

  def parse(raw: Int): Either[DomainPrimitiveFailure, PositiveInt] =
    raw.refineEither[Positive].left.map(_ => DomainPrimitiveFailure.MustBePositive)

  def unsafe(value: Int): PositiveInt =
    parse(value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension (value: PositiveInt)
    def value: Int = value
    def toLong: Long = value.toLong

  given Encoder[PositiveInt] = Encoder[Int].contramap(_.value)
  given Decoder[PositiveInt] = Decoder[Int].emap(parse(_).left.map(_.code))
  given Ordering[PositiveInt] = Ordering.Int.on(_.value)

  given MarcelPrimitive[PositiveInt] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Num(required = required, kind = NumberKind.Integer, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.Positive)

opaque type NonNegativeInt = Int :| Positive0

object NonNegativeInt:
  val Code = DomainPrimitiveFailure.MustBeNonNegative.code

  def parse(raw: Int): Either[DomainPrimitiveFailure, NonNegativeInt] =
    raw.refineEither[Positive0].left.map(_ => DomainPrimitiveFailure.MustBeNonNegative)

  def unsafe(value: Int): NonNegativeInt =
    parse(value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension (value: NonNegativeInt)
    def value: Int = value
    def toLong: Long = value.toLong

  given Encoder[NonNegativeInt] = Encoder[Int].contramap(_.value)
  given Decoder[NonNegativeInt] = Decoder[Int].emap(parse(_).left.map(_.code))
  given Ordering[NonNegativeInt] = Ordering.Int.on(_.value)

  given MarcelPrimitive[NonNegativeInt] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Num(required = required, kind = NumberKind.Integer, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.NonNegative)

opaque type PositiveLong = Long :| Positive

object PositiveLong:
  val Code = DomainPrimitiveFailure.MustBePositive.code

  def parse(raw: Long): Either[DomainPrimitiveFailure, PositiveLong] =
    raw.refineEither[Positive].left.map(_ => DomainPrimitiveFailure.MustBePositive)

  def unsafe(value: Long): PositiveLong =
    parse(value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension (value: PositiveLong)
    def value: Long = value
    def toInt: Int = value.toInt

  given Encoder[PositiveLong] = Encoder[Long].contramap(_.value)
  given Decoder[PositiveLong] = Decoder[Long].emap(parse(_).left.map(_.code))
  given Ordering[PositiveLong] = Ordering.Long.on(_.value)

  given MarcelPrimitive[PositiveLong] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Num(required = required, kind = NumberKind.Integer, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.Positive)

opaque type NonNegativeLong = Long :| Positive0

object NonNegativeLong:
  val Code = DomainPrimitiveFailure.MustBeNonNegative.code

  def parse(raw: Long): Either[DomainPrimitiveFailure, NonNegativeLong] =
    raw.refineEither[Positive0].left.map(_ => DomainPrimitiveFailure.MustBeNonNegative)

  def unsafe(value: Long): NonNegativeLong =
    parse(value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension (value: NonNegativeLong)
    def value: Long = value
    def toInt: Int = value.toInt

  given Encoder[NonNegativeLong] = Encoder[Long].contramap(_.value)
  given Decoder[NonNegativeLong] = Decoder[Long].emap(parse(_).left.map(_.code))
  given Ordering[NonNegativeLong] = Ordering.Long.on(_.value)

  given MarcelPrimitive[NonNegativeLong] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Num(required = required, kind = NumberKind.Integer, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.NonNegative)

opaque type MinLengthString[N <: Int] = String

object MinLengthString:
  val Code = DomainPrimitiveFailure.MinLength.code

  /** Accept or reject; never rewrite (see [[NonEmptyString]] for the policy). Length is counted on
    * the raw value, and a positive minimum implies non-blank: `"  "` is absent, not a 2-char name.
    */
  def parse[N <: Int & Singleton](
      raw: String
  )(using min: ValueOf[N]): Either[DomainPrimitiveFailure, MinLengthString[N]] =
    if raw == null then Left(DomainPrimitiveFailure.MinLength)
    else if min.value >= 1 && raw.isBlank then Left(DomainPrimitiveFailure.MinLength)
    else if raw.length >= min.value then Right(raw)
    else Left(DomainPrimitiveFailure.MinLength)

  def unsafe[N <: Int & Singleton](value: String)(using ValueOf[N]): MinLengthString[N] =
    parse[N](value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension [N <: Int](value: MinLengthString[N]) def value: String = value

  given [N <: Int & Singleton]: Encoder[MinLengthString[N]] =
    Encoder[String].contramap(_.value)

  given [N <: Int & Singleton](using ValueOf[N]): Decoder[MinLengthString[N]] =
    Decoder[String].emap(parse[N](_).left.map(_.code))

  given [N <: Int & Singleton]: Ordering[MinLengthString[N]] =
    Ordering[String].on(_.value)

  inline given primitive[N <: Int & Singleton](using
      @scala.annotation.unused value: ValueOf[N]
  ): MarcelPrimitive[MinLengthString[N]] =
    MarcelPrimitive.requirePositive[N]("MinLengthString")
    minLengthPrimitive[N](constValue[N])

  private def minLengthPrimitive[N <: Int](min: Int): MarcelPrimitive[MinLengthString[N]] =
    new MarcelPrimitive[MinLengthString[N]]:
      def fieldDef(required: Boolean): FieldDef =
        FieldDef.Str(required = required, default = None)
      def constraints: List[FieldConstraint] =
        List(FieldConstraint.MinLength(min))

opaque type MaxLengthString[N <: Int] = String

object MaxLengthString:
  val Code = DomainPrimitiveFailure.MaxLength.code

  /** Accept or reject; never rewrite (see [[NonEmptyString]] for the policy). An upper bound alone
    * says nothing about presence, so a blank value is valid here — pair it with `LengthString` or
    * declare the field optional when absence is what you mean.
    */
  def parse[N <: Int & Singleton](
      raw: String
  )(using max: ValueOf[N]): Either[DomainPrimitiveFailure, MaxLengthString[N]] =
    if raw == null then Left(DomainPrimitiveFailure.MaxLength)
    else if raw.length <= max.value then Right(raw)
    else Left(DomainPrimitiveFailure.MaxLength)

  def unsafe[N <: Int & Singleton](value: String)(using ValueOf[N]): MaxLengthString[N] =
    parse[N](value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension [N <: Int](value: MaxLengthString[N]) def value: String = value

  given [N <: Int & Singleton]: Encoder[MaxLengthString[N]] =
    Encoder[String].contramap(_.value)

  given [N <: Int & Singleton](using ValueOf[N]): Decoder[MaxLengthString[N]] =
    Decoder[String].emap(parse[N](_).left.map(_.code))

  given [N <: Int & Singleton]: Ordering[MaxLengthString[N]] =
    Ordering[String].on(_.value)

  inline given primitive[N <: Int & Singleton](using
      @scala.annotation.unused value: ValueOf[N]
  ): MarcelPrimitive[MaxLengthString[N]] =
    MarcelPrimitive.requireNonNegative[N]("MaxLengthString")
    maxLengthPrimitive[N](constValue[N])

  private def maxLengthPrimitive[N <: Int](max: Int): MarcelPrimitive[MaxLengthString[N]] =
    new MarcelPrimitive[MaxLengthString[N]]:
      def fieldDef(required: Boolean): FieldDef =
        FieldDef.Str(required = required, default = None)
      def constraints: List[FieldConstraint] =
        List(FieldConstraint.MaxLength(max))

opaque type LengthString[Min <: Int, Max <: Int] = String

object LengthString:
  val Code = DomainPrimitiveFailure.LengthOutOfRange.code

  /** Accept or reject; never rewrite (see [[NonEmptyString]] for the policy). Length is counted on
    * the raw value, and a positive minimum implies non-blank: `LengthString[8, 24]` rejects eight
    * spaces the way it rejects an empty phone number.
    */
  def parse[Min <: Int & Singleton, Max <: Int & Singleton](raw: String)(using
      min: ValueOf[Min],
      max: ValueOf[Max]
  ): Either[DomainPrimitiveFailure, LengthString[Min, Max]] =
    if raw == null then Left(DomainPrimitiveFailure.LengthOutOfRange)
    else if min.value >= 1 && raw.isBlank then Left(DomainPrimitiveFailure.LengthOutOfRange)
    else if raw.length >= min.value && raw.length <= max.value then Right(raw)
    else Left(DomainPrimitiveFailure.LengthOutOfRange)

  def unsafe[Min <: Int & Singleton, Max <: Int & Singleton](value: String)(using
      ValueOf[Min],
      ValueOf[Max]
  ): LengthString[Min, Max] =
    parse[Min, Max](value)
      .fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension [Min <: Int, Max <: Int](value: LengthString[Min, Max]) def value: String = value

  given [Min <: Int & Singleton, Max <: Int & Singleton]: Encoder[LengthString[Min, Max]] =
    Encoder[String].contramap(_.value)

  given [Min <: Int & Singleton, Max <: Int & Singleton](using
      ValueOf[Min],
      ValueOf[Max]
  ): Decoder[LengthString[Min, Max]] =
    Decoder[String].emap(parse[Min, Max](_).left.map(_.code))

  given [Min <: Int & Singleton, Max <: Int & Singleton]: Ordering[LengthString[Min, Max]] =
    Ordering[String].on(_.value)

  inline given primitive[Min <: Int & Singleton, Max <: Int & Singleton](using
      @scala.annotation.unused min: ValueOf[Min],
      @scala.annotation.unused max: ValueOf[Max]
  ): MarcelPrimitive[LengthString[Min, Max]] =
    MarcelPrimitive.requireNonNegative[Min]("LengthString min")
    MarcelPrimitive.requireNonNegative[Max]("LengthString max")
    MarcelPrimitive.requireRange[Min, Max]("LengthString")
    lengthStringPrimitive[Min, Max](constValue[Min], constValue[Max])

  private def lengthStringPrimitive[Min <: Int, Max <: Int](
      min: Int,
      max: Int
  ): MarcelPrimitive[LengthString[Min, Max]] =
    new MarcelPrimitive[LengthString[Min, Max]]:
      def fieldDef(required: Boolean): FieldDef =
        FieldDef.Str(required = required, default = None)
      def constraints: List[FieldConstraint] =
        List(FieldConstraint.MinLength(min), FieldConstraint.MaxLength(max))

opaque type BoundedInt[Min <: Int, Max <: Int] = Int

object BoundedInt:
  val Code = DomainPrimitiveFailure.MustBeBetween.code

  def parse[Min <: Int & Singleton, Max <: Int & Singleton](raw: Int)(using
      min: ValueOf[Min],
      max: ValueOf[Max]
  ): Either[DomainPrimitiveFailure, BoundedInt[Min, Max]] =
    if raw >= min.value && raw <= max.value then Right(raw)
    else Left(DomainPrimitiveFailure.MustBeBetween)

  def unsafe[Min <: Int & Singleton, Max <: Int & Singleton](value: Int)(using
      ValueOf[Min],
      ValueOf[Max]
  ): BoundedInt[Min, Max] =
    parse[Min, Max](value)
      .fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension [Min <: Int, Max <: Int](value: BoundedInt[Min, Max])
    def value: Int = value
    def toLong: Long = value.toLong

  given [Min <: Int & Singleton, Max <: Int & Singleton]: Encoder[BoundedInt[Min, Max]] =
    Encoder[Int].contramap(_.value)

  given [Min <: Int & Singleton, Max <: Int & Singleton](using
      ValueOf[Min],
      ValueOf[Max]
  ): Decoder[BoundedInt[Min, Max]] =
    Decoder[Int].emap(parse[Min, Max](_).left.map(_.code))

  given [Min <: Int & Singleton, Max <: Int & Singleton]: Ordering[BoundedInt[Min, Max]] =
    Ordering.Int.on(_.value)

  inline given primitive[Min <: Int & Singleton, Max <: Int & Singleton](using
      @scala.annotation.unused min: ValueOf[Min],
      @scala.annotation.unused max: ValueOf[Max]
  ): MarcelPrimitive[BoundedInt[Min, Max]] =
    MarcelPrimitive.requireRange[Min, Max]()
    boundedIntPrimitive[Min, Max](constValue[Min], constValue[Max])

  private def boundedIntPrimitive[Min <: Int, Max <: Int](
      min: Int,
      max: Int
  ): MarcelPrimitive[BoundedInt[Min, Max]] =
    new MarcelPrimitive[BoundedInt[Min, Max]]:
      def fieldDef(required: Boolean): FieldDef =
        FieldDef.Num(required = required, kind = NumberKind.Integer, default = None)
      def constraints: List[FieldConstraint] =
        List(FieldConstraint.Between(min, max))

opaque type UrlString = String

object UrlString:
  val Code = DomainPrimitiveFailure.InvalidUrl.code

  private val Schemes = List("https://", "http://")

  private val MaximumHostLength = 253

  private val MaximumLabelLength = 63

  def parse(raw: String): Either[DomainPrimitiveFailure, UrlString] =
    parseWith(PlatformUrlOriginParser)(raw)

  private[marcel] def parseWith(originParser: UrlOriginParser)(
      raw: String
  ): Either[DomainPrimitiveFailure, UrlString] =
    val value = Option(raw).map(_.trim).getOrElse("")
    if isUsable(value, originParser) then Right(value)
    else Left(DomainPrimitiveFailure.InvalidUrl)

  private def isUsable(value: String, originParser: UrlOriginParser): Boolean =
    !value.exists(character =>
      character.isWhitespace || character.isControl || character == '\\'
    ) &&
      Schemes.find(scheme => toAsciiLowerCase(value.take(scheme.length)) == scheme).exists {
        scheme =>
          val authority = value.drop(scheme.length).takeWhile(!"/?#".contains(_))
          authority.forall(isAuthorityCharacter) &&
          originParser
            .parse(scheme + authority)
            .exists(origin =>
              isUsableHost(origin.asciiHost, authority.takeWhile(_ != ':')) &&
                origin.port.forall(_ >= 1)
            )
      }

  private def toAsciiLowerCase(text: String): String =
    text.map(character =>
      if character >= 'A' && character <= 'Z' then (character + ('a' - 'A')).toChar
      else character
    )

  private def isAsciiDigit(character: Char): Boolean = character >= '0' && character <= '9'

  private def isAsciiLetterOrDigit(character: Char): Boolean =
    isAsciiDigit(character) || (character >= 'a' && character <= 'z') ||
      (character >= 'A' && character <= 'Z')

  private def isAuthorityCharacter(character: Char): Boolean =
    character >= '\u0080' || isAsciiLetterOrDigit(character) || "-.:".contains(character)

  private def isUsableHost(asciiHost: String, writtenHost: String): Boolean =
    val labels = asciiHost.split("\\.", -1).toList
    if labels.last.nonEmpty && labels.last.forall(isAsciiDigit) then asciiHost == writtenHost
    else
      asciiHost.length <= MaximumHostLength &&
      labels.length >= 2 &&
      labels.forall(isDomainLabel)

  private def isDomainLabel(label: String): Boolean =
    label.nonEmpty &&
      label.length <= MaximumLabelLength &&
      label.forall(character => isAsciiLetterOrDigit(character) || character == '-') &&
      label.head != '-' &&
      label.last != '-'

  def unsafe(value: String): UrlString =
    parse(value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  private[marcel] def trusted(value: String): UrlString = value

  /** A literal absolute http(s) URL, checked at compile time. */
  inline def apply(inline literal: String): UrlString = ${ UrlStringLiteral.applyImpl('literal) }

  extension (value: UrlString) def value: String = value

  given Encoder[UrlString] = Encoder[String].contramap(_.value)
  given Decoder[UrlString] = Decoder[String].emap(parse(_).left.map(_.code))
  given Ordering[UrlString] = Ordering[String].on(_.value)

  given MarcelPrimitive[UrlString] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.Url)

/** An opaque RGB color, encoded as lowercase `#rrggbb`. */
opaque type HexColor = String

/** A rejected spelling; empty input is invalid, not an absent color. */
enum HexColorError:
  case InvalidFormat

  def code: String = this match
    case InvalidFormat => HexColor.Code

object HexColor:
  val Code = "INVALID_HEX_COLOR"

  /** Accept exactly six ASCII hex digits after `#`; uppercase digits normalize to lowercase. */
  def parse(raw: String): Either[HexColorError, HexColor] =
    if raw != null && raw.length == 7 && raw.head == '#' && raw.tail.forall(isHexDigit) then
      Right(raw.toLowerCase)
    else Left(HexColorError.InvalidFormat)

  private def isHexDigit(character: Char): Boolean =
    (character >= '0' && character <= '9') ||
      (character >= 'a' && character <= 'f') ||
      (character >= 'A' && character <= 'F')

  def unsafe(value: String): HexColor =
    parse(value).fold(error => throw new IllegalArgumentException(error.code), identity)

  extension (value: HexColor) def value: String = value

  given Encoder[HexColor] = Encoder[String].contramap(_.value)
  given Decoder[HexColor] = Decoder[String].emap(parse(_).left.map(_.code))
  given Ordering[HexColor] = Ordering.String.on(_.value)

  given MarcelPrimitive[HexColor] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.HexColor)

opaque type Slug = String

object Slug:
  val Code = DomainPrimitiveFailure.InvalidSlug.code

  def parse(raw: String): Either[DomainPrimitiveFailure, Slug] =
    val value = Option(raw).map(_.trim).getOrElse("")
    val valid =
      value.nonEmpty &&
        value.forall(c => c.isLower || c.isDigit || c == '-') &&
        !value.startsWith("-") &&
        !value.endsWith("-") &&
        !value.contains("--")
    if valid then Right(value) else Left(DomainPrimitiveFailure.InvalidSlug)

  def unsafe(value: String): Slug =
    parse(value).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension (value: Slug) def value: String = value

  given Encoder[Slug] = Encoder[String].contramap(_.value)
  given Decoder[Slug] = Decoder[String].emap(parse(_).left.map(_.code))
  given Ordering[Slug] = Ordering[String].on(_.value)

  given MarcelPrimitive[Slug] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.Slug)

/** A telephone number a person typed, kept in one canonical spelling.
  *
  * Canonical means: an optional leading `+`, then digits, with every separator a person types —
  * spaces, dashes, dots, brackets — removed. Two spellings of the same number therefore compare
  * equal and store identically, which is what a lookup keyed on the phone the customer gave needs;
  * without it every call site grows its own `digitsOf` helper and they disagree at the edges.
  *
  * The length band is E.164's: at least 8 digits, at most 15. It is not a claim that the number
  * exists — nothing short of sending a message can say that — only that a field declared as a phone
  * cannot hold `"abcdefgh"`.
  */
opaque type PhoneNumber = String

/** Expected failure of [[PhoneNumber.parse]]. The stable string code is exposed only at wire and
  * unsafe-construction boundaries; typed callers handle this value directly.
  */
enum PhoneNumberError:
  case InvalidFormat

  def code: String = this match
    case InvalidFormat => PhoneNumber.Code

object PhoneNumber:
  val Code = "INVALID_PHONE"

  private[marcel] val MinimumDigits = 8
  private[marcel] val MaximumDigits = 15
  private[marcel] val Separators = Set(' ', '-', '.', '(', ')', '/', '\u00a0')

  def parse(raw: String): Either[PhoneNumberError, PhoneNumber] =
    val trimmed = Option(raw).map(_.trim).getOrElse("")
    val hasCountryPrefix = trimmed.startsWith("+")
    val body = if hasCountryPrefix then trimmed.drop(1) else trimmed
    val digits = body.filterNot(Separators)
    if digits.nonEmpty && digits.forall(isAsciiDigit) &&
      digits.length >= MinimumDigits && digits.length <= MaximumDigits
    then Right(if hasCountryPrefix then s"+$digits" else digits)
    else Left(PhoneNumberError.InvalidFormat)

  /** ASCII only. `Char.isDigit` is true for fullwidth and Arabic-Indic digits, which the canonical
    * form would then carry through unchanged — so "１１９８７６５４３２１" would be a valid, canonical number
    * that never equals the "11987654321" the same person typed on another device.
    */
  private def isAsciiDigit(character: Char): Boolean = character >= '0' && character <= '9'

  def unsafe(value: String): PhoneNumber =
    parse(value).fold(error => throw new IllegalArgumentException(error.code), identity)

  extension (value: PhoneNumber)
    def value: String = value

    /** The digits alone, so a number written with a country prefix and one written without it can
      * still be compared when the app knows they are the same country.
      */
    def digits: String = value.stripPrefix("+")

  given Encoder[PhoneNumber] = Encoder[String].contramap(_.value)

  /** Normalising on decode is deliberate: the boundary is the one place that sees the spelling a
    * person chose, and everything past it should see one number.
    */
  given Decoder[PhoneNumber] = Decoder[String].emap(raw => parse(raw).left.map(_.code))
  given Ordering[PhoneNumber] = Ordering[String].on(_.value)

  given MarcelPrimitive[PhoneNumber] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.Phone)

opaque type MoneyCents[Currency <: String] = Long :| Positive0

object MoneyCents:
  val Code = DomainPrimitiveFailure.MustBeNonNegative.code

  def parse[Currency <: String & Singleton](
      raw: Long
  ): Either[DomainPrimitiveFailure, MoneyCents[Currency]] =
    raw.refineEither[Positive0].left.map(_ => DomainPrimitiveFailure.MustBeNonNegative)

  def unsafe[Currency <: String & Singleton](value: Long): MoneyCents[Currency] =
    parse[Currency](value)
      .fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension [Currency <: String](value: MoneyCents[Currency])
    def value: Long = value
    def toInt: Int = value.toInt

  given [Currency <: String & Singleton]: Encoder[MoneyCents[Currency]] =
    Encoder[Long].contramap(_.value)

  given [Currency <: String & Singleton]: Decoder[MoneyCents[Currency]] =
    Decoder[Long].emap(parse[Currency](_).left.map(_.code))

  given [Currency <: String & Singleton]: Ordering[MoneyCents[Currency]] =
    Ordering.Long.on(_.value)

  inline given primitive[Currency <: String & Singleton](using
      @scala.annotation.unused currency: ValueOf[Currency]
  ): MarcelPrimitive[MoneyCents[Currency]] =
    MarcelPrimitive.requireNonEmptyString[Currency]("MoneyCents currency")
    moneyCentsPrimitive[Currency](constValue[Currency])

  private def moneyCentsPrimitive[Currency <: String](
      currency: String
  ): MarcelPrimitive[MoneyCents[Currency]] =
    new MarcelPrimitive[MoneyCents[Currency]]:
      def fieldDef(required: Boolean): FieldDef =
        FieldDef.Money(required = required, currency = currency, default = None)
      def constraints: List[FieldConstraint] =
        List(FieldConstraint.NonNegative)

/** The unit a person reads or types a duration in. A duration value itself has no unit. */
enum DurationUnit(val millis: Long):
  case Minutes extends DurationUnit(60_000L)
  case Hours extends DurationUnit(3_600_000L)
  case Days extends DurationUnit(86_400_000L)

object DurationUnit:
  private[marcel] def wireName(unit: DurationUnit): String = unit match
    case Minutes => "minutes"
    case Hours => "hours"
    case Days => "days"

  given Encoder[DurationUnit] = Encoder.encodeString.contramap(wireName)
  given Decoder[DurationUnit] = Decoder.decodeString.emap(raw =>
    values.find(wireName(_) == raw).toRight(s"unknown DurationUnit: '$raw'")
  )

private[marcel] object WholeMillis:
  val Maximum: Long = Long.MaxValue / 1_000_000L

  def of(
      amount: Long,
      unitMillis: Long,
      minimumMillis: Long,
      belowMinimum: DomainPrimitiveFailure
  ): Either[DomainPrimitiveFailure, FiniteDuration] =
    if amount < 0 then Left(belowMinimum)
    else if amount > Maximum / unitMillis then Left(DomainPrimitiveFailure.MustBeBetween)
    else if amount * unitMillis < minimumMillis then Left(belowMinimum)
    else Right(FiniteDuration(amount * unitMillis, TimeUnit.MILLISECONDS))

opaque type NonNegativeDuration = FiniteDuration

/** A length of time of zero or more, in whole milliseconds. On the wire an integer count of
  * milliseconds: `5400000` is an hour and a half. Each constructor refuses a negative amount and
  * one beyond the about 292 years a `FiniteDuration` holds.
  */
object NonNegativeDuration:
  def ofMillis(millis: Long): Either[DomainPrimitiveFailure, NonNegativeDuration] =
    of(millis, 1L)
  def ofMinutes(minutes: Long): Either[DomainPrimitiveFailure, NonNegativeDuration] =
    of(minutes, DurationUnit.Minutes.millis)
  def ofHours(hours: Long): Either[DomainPrimitiveFailure, NonNegativeDuration] =
    of(hours, DurationUnit.Hours.millis)
  def ofDays(days: Long): Either[DomainPrimitiveFailure, NonNegativeDuration] =
    of(days, DurationUnit.Days.millis)

  /** Truncated to whole milliseconds: `from(1500.micros)` is one millisecond. Any negative duration
    * is refused, however small.
    */
  def from(duration: FiniteDuration): Either[DomainPrimitiveFailure, NonNegativeDuration] =
    if duration.length < 0 then Left(DomainPrimitiveFailure.MustBeNonNegative)
    else ofMillis(duration.toMillis)

  private def of(amount: Long, unitMillis: Long) =
    WholeMillis.of(amount, unitMillis, 0L, DomainPrimitiveFailure.MustBeNonNegative)

  extension (duration: NonNegativeDuration)
    def value: FiniteDuration = duration
    def millis: Long = duration.toMillis

  given Encoder[NonNegativeDuration] = Encoder[Long].contramap(_.millis)
  given Decoder[NonNegativeDuration] = Decoder[Long].emap(ofMillis(_).left.map(_.code))
  given Ordering[NonNegativeDuration] = Ordering.Long.on(_.millis)

  given MarcelPrimitive[NonNegativeDuration] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Duration(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.NonNegative)

opaque type PositiveDuration = FiniteDuration

/** A length of time of at least one millisecond, in whole milliseconds. On the wire an integer
  * count of milliseconds: `5400000` is an hour and a half. Each constructor refuses zero, a
  * negative amount and one beyond the about 292 years a `FiniteDuration` holds.
  */
object PositiveDuration:
  def ofMillis(millis: Long): Either[DomainPrimitiveFailure, PositiveDuration] =
    of(millis, 1L)
  def ofMinutes(minutes: Long): Either[DomainPrimitiveFailure, PositiveDuration] =
    of(minutes, DurationUnit.Minutes.millis)
  def ofHours(hours: Long): Either[DomainPrimitiveFailure, PositiveDuration] =
    of(hours, DurationUnit.Hours.millis)
  def ofDays(days: Long): Either[DomainPrimitiveFailure, PositiveDuration] =
    of(days, DurationUnit.Days.millis)

  /** Truncated to whole milliseconds, so less than one millisecond is refused. */
  def from(duration: FiniteDuration): Either[DomainPrimitiveFailure, PositiveDuration] =
    ofMillis(duration.toMillis)

  private def of(amount: Long, unitMillis: Long) =
    WholeMillis.of(amount, unitMillis, 1L, DomainPrimitiveFailure.MustBePositive)

  extension (duration: PositiveDuration)
    def value: FiniteDuration = duration
    def millis: Long = duration.toMillis

  given Encoder[PositiveDuration] = Encoder[Long].contramap(_.millis)
  given Decoder[PositiveDuration] = Decoder[Long].emap(ofMillis(_).left.map(_.code))
  given Ordering[PositiveDuration] = Ordering.Long.on(_.millis)

  given MarcelPrimitive[PositiveDuration] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Duration(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.Positive)
