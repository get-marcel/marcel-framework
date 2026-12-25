package marcel.cli.contract.model

import cats.data.NonEmptyList
import io.circe.{Codec, Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.cli.naming.*

/** Opaque requirement id, distinct from other contract identifiers. */
opaque type RequirementId = String

object RequirementId:
  private val Pattern = "^R-[1-9][0-9]*$".r

  def parse(raw: String): Either[String, RequirementId] =
    if Pattern.matches(raw) then Right(raw)
    else Left(s"requirement id must look like 'R-3', got '$raw'")

  def unsafe(raw: String): RequirementId =
    parse(raw).fold(message => throw IllegalArgumentException(message), identity)

  extension (id: RequirementId) def value: String = id

  given Encoder[RequirementId] = Encoder[String].contramap(_.value)
  given Decoder[RequirementId] = Decoder[String].emap(parse)
  given Ordering[RequirementId] = Ordering.by(sortKey)

  /** Sort numerically so R-9 precedes R-10. */
  private def sortKey(id: RequirementId): (Long, String) =
    val text: String = id
    (text.drop(2).toLongOption.getOrElse(0L), text)

  /** `None` denotes a dimensionless quantity, not a missing unit. */
enum QuantityUnit extends KebabWireName:
  case Characters, Items, Minutes, Hours, Days, Cents, None

object QuantityUnit extends KebabWireNameCodecs[QuantityUnit]

/** Shared time-unit vocabulary for requirements and contract facets. */
enum TimeUnit extends CountedUnit:
  case Minutes, Hours, Days

object TimeUnit extends KebabWireNameCodecs[TimeUnit]

opaque type PositiveTimeAmount = Long

object PositiveTimeAmount:
  private[cli] def unsafe(value: Long): PositiveTimeAmount =
    require(value > 0, s"a minimum time amount must be positive, got $value")
    value

  given Encoder[PositiveTimeAmount] = Encoder.encodeLong.contramap(identity)
  given Decoder[PositiveTimeAmount] = Decoder.decodeLong.emap: value =>
    Either.cond(value > 0, value, s"a minimum time amount must be positive, got $value")

opaque type NonNegativeCount = Long

object NonNegativeCount:
  private[cli] def unsafe(value: Long): NonNegativeCount =
    require(value >= 0, s"an exact count cannot be negative, got $value")
    value

  given Encoder[NonNegativeCount] = Encoder.encodeLong.contramap(identity)
  given Decoder[NonNegativeCount] = Decoder.decodeLong.emap: value =>
    Either.cond(value >= 0, value, s"an exact count cannot be negative, got $value")

opaque type AllowedValueSet = NonEmptyList[Long]

object AllowedValueSet:
  private def parse(values: List[Long]): Either[String, AllowedValueSet] =
    Either.cond(
      values.sizeIs >= 2 && values.distinct.size == values.size,
      NonEmptyList.fromListUnsafe(values),
      "an allowed-value set must contain at least two distinct values"
    )

  private[cli] def unsafe(first: Long, second: Long, rest: Long*): AllowedValueSet =
    parse(first :: second :: rest.toList)
      .fold(message => throw IllegalArgumentException(message), identity)

  extension (values: AllowedValueSet) def minimum: Long = values.toList.min

  given Encoder[AllowedValueSet] = Encoder.encodeList[Long].contramap(_.toList)
  given Decoder[AllowedValueSet] = Decoder.decodeList[Long].emap(parse)

opaque type AllowedLabelSet = NonEmptyList[String]

object AllowedLabelSet:
  private def parse(labels: List[String]): Either[String, AllowedLabelSet] =
    Either.cond(
      labels.sizeIs >= 2 && labels.forall(_.nonEmpty) && labels.distinct.size == labels.size,
      NonEmptyList.fromListUnsafe(labels),
      "an allowed-value set must contain at least two distinct non-empty labels"
    )

  private[cli] def unsafe(first: String, second: String, rest: String*): AllowedLabelSet =
    parse(first :: second :: rest.toList)
      .fold(message => throw IllegalArgumentException(message), identity)

  given Encoder[AllowedLabelSet] = Encoder.encodeList[String].contramap(_.toList)
  given Decoder[AllowedLabelSet] = Decoder.decodeList[String].emap(parse)

enum BoundDirection extends KebabWireName:
  case Minimum, Maximum

object BoundDirection extends KebabWireNameCodecs[BoundDirection]

/** Shared text-format vocabulary for requirements and contract text fields. */
enum TextFormatKind extends KebabWireName:
  case Plain, Email, Url, Slug, Phone, HexColor

object TextFormatKind extends KebabWireNameCodecs[TextFormatKind]

/** Coarse intent is separate from access and visibility policies. */
enum AudienceKind extends KebabWireName:
  case Public, SignedIn, Owner, Hidden

object AudienceKind extends KebabWireNameCodecs[AudienceKind]

/** Qualitative clauses guide specification and are never compared. */
enum QualitativeTopic extends KebabWireName:
  case Invariant, Derivation, Selection, LifecycleGuard, MessageContent, TemporalPolicy,
    Presentation

object QualitativeTopic extends KebabWireNameCodecs[QualitativeTopic]

/** Requirement facts use the contract facets' vocabulary. */
enum RequirementValue:
  case AllowedValues(values: AllowedValueSet, unit: QuantityUnit)
  case AllowedLabels(labels: AllowedLabelSet)
  case NumericBound(
      direction: BoundDirection,
      amount: Long,
      unit: QuantityUnit,
      isInclusive: Boolean
  )
  case ExactCount(amount: NonNegativeCount, unit: QuantityUnit)
  case MinTimeBefore(amount: PositiveTimeAmount, unit: TimeUnit, isInclusive: Boolean)
  case MinTimeAfter(amount: PositiveTimeAmount, unit: TimeUnit, isInclusive: Boolean)
  case TextFormat(format: TextFormatKind)
  case Audience(audience: AudienceKind)
  case Qualitative(topic: QualitativeTopic)

  def kind: RequirementValue.Kind = this match
    case _: AllowedValues => RequirementValue.Kind.AllowedValues
    case _: AllowedLabels => RequirementValue.Kind.AllowedLabels
    case _: NumericBound => RequirementValue.Kind.NumericBound
    case _: ExactCount => RequirementValue.Kind.ExactCount
    case _: MinTimeBefore => RequirementValue.Kind.MinTimeBefore
    case _: MinTimeAfter => RequirementValue.Kind.MinTimeAfter
    case _: TextFormat => RequirementValue.Kind.TextFormat
    case _: Audience => RequirementValue.Kind.Audience
    case _: Qualitative => RequirementValue.Kind.Qualitative

object RequirementValue:
  enum Kind extends KebabWireName:
    case AllowedValues, AllowedLabels, NumericBound, ExactCount, MinTimeBefore, MinTimeAfter,
      TextFormat, Audience, Qualitative

  object Kind extends KebabWireNameCodecs[Kind]

  given Encoder[RequirementValue] = Encoder.instance { value =>
    val payload = value match
      case AllowedValues(values, unit) =>
        Json.obj("values" -> values.asJson, "unit" -> unit.asJson)
      case AllowedLabels(labels) => Json.obj("labels" -> labels.asJson)
      case NumericBound(direction, amount, unit, isInclusive) =>
        Json.obj(
          "direction" -> direction.asJson,
          "amount" -> amount.asJson,
          "unit" -> unit.asJson,
          "inclusive" -> isInclusive.asJson
        )
      case ExactCount(amount, unit) =>
        Json.obj("amount" -> amount.asJson, "unit" -> unit.asJson)
      case MinTimeBefore(amount, unit, isInclusive) =>
        Json.obj(
          "amount" -> amount.asJson,
          "unit" -> unit.asJson,
          "inclusive" -> isInclusive.asJson
        )
      case MinTimeAfter(amount, unit, isInclusive) =>
        Json.obj(
          "amount" -> amount.asJson,
          "unit" -> unit.asJson,
          "inclusive" -> isInclusive.asJson
        )
      case TextFormat(format) => Json.obj("format" -> format.asJson)
      case Audience(audience) => Json.obj("audience" -> audience.asJson)
      case Qualitative(topic) => Json.obj("topic" -> topic.asJson)
    Json.obj("kind" -> value.kind.asJson).deepMerge(payload)
  }

  given Decoder[RequirementValue] = Decoder[Kind].at("kind").flatMap(fieldsDecoder)

  def fieldsDecoder(kind: Kind): Decoder[RequirementValue] = kind match
    case Kind.AllowedValues => allowedValuesDecoder
    case Kind.AllowedLabels => allowedLabelsDecoder
    case Kind.NumericBound => numericBoundDecoder
    case Kind.ExactCount => exactCountDecoder
    case Kind.MinTimeBefore => minTimeBeforeDecoder
    case Kind.MinTimeAfter => minTimeAfterDecoder
    case Kind.TextFormat => textFormatDecoder
    case Kind.Audience => audienceDecoder
    case Kind.Qualitative => qualitativeDecoder

  private val allowedValuesDecoder: Decoder[RequirementValue] =
    Decoder.forProduct2[RequirementValue, AllowedValueSet, QuantityUnit]("values", "unit")(
      AllowedValues.apply
    )

  private val allowedLabelsDecoder: Decoder[RequirementValue] =
    Decoder.forProduct1[RequirementValue, AllowedLabelSet]("labels")(AllowedLabels.apply)

  private val numericBoundDecoder: Decoder[RequirementValue] =
    Decoder.forProduct4[RequirementValue, BoundDirection, Long, QuantityUnit, Boolean](
      "direction",
      "amount",
      "unit",
      "inclusive"
    )(NumericBound.apply)

  private val exactCountDecoder: Decoder[RequirementValue] =
    Decoder.forProduct2[RequirementValue, NonNegativeCount, QuantityUnit]("amount", "unit")(
      ExactCount.apply
    )

  private def timeSpanDecoder(
      build: (PositiveTimeAmount, TimeUnit, Boolean) => RequirementValue
  ): Decoder[RequirementValue] =
    Decoder.forProduct3("amount", "unit", "inclusive")(build)

  private val minTimeBeforeDecoder: Decoder[RequirementValue] =
    timeSpanDecoder(MinTimeBefore.apply)

  private val minTimeAfterDecoder: Decoder[RequirementValue] =
    timeSpanDecoder(MinTimeAfter.apply)

  private val textFormatDecoder: Decoder[RequirementValue] =
    Decoder.forProduct1[RequirementValue, TextFormatKind]("format")(TextFormat.apply)

  private val audienceDecoder: Decoder[RequirementValue] =
    Decoder.forProduct1[RequirementValue, AudienceKind]("audience")(Audience.apply)

  private val qualitativeDecoder: Decoder[RequirementValue] =
    Decoder.forProduct1[RequirementValue, QualitativeTopic]("topic")(Qualitative.apply)

/** One clause: `quote` is the user's sentence and `plan` the approved proposal's restatement of it,
  * both verbatim.
  */
final case class Requirement(
    id: RequirementId,
    quote: NonBlankText,
    subject: NonBlankText,
    value: RequirementValue,
    plan: Option[String] = None,
    ambiguity: Option[String] = None
) derives Codec.AsObject

/** User requirements remain separate from contract declarations. */
final case class StructuredRequirements(
    schemaVersion: Int = StructuredRequirements.CurrentSchemaVersion,
    requirements: List[Requirement] = Nil
) derives Codec.AsObject

object StructuredRequirements:
  val CurrentSchemaVersion: Int = 1
  val Empty: StructuredRequirements = StructuredRequirements(CurrentSchemaVersion, Nil)
