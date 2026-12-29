package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.read.TypedDb
import marcel.rules.*
import marcel.values.*

import io.circe.syntax.*
import io.circe.{Decoder, Encoder, Json}

import java.time.{Instant, LocalDate, LocalTime, YearMonth}

/** The entities of an app that [[RowSamples]] logs, with each kind of field that the framework
  * stores differently.
  */
final case class SampleSchema(
    texts: SampleText,
    numbers: SampleNumber,
    times: SampleTime,
    documents: SampleDocument,
    evolved: SampleEvolved
)

enum SampleLevel derives EnumCodec:
  case Low, High

final case class SamplePart(name: String, weight: Double, madeOn: Option[LocalDate])
    derives MarcelCodec

enum SampleShape derives MarcelCodec:
  case Empty
  case Circle(radius: Double)

@uniqueKeysNormalized("name")
@uniqueKeys("email", "level")
@uniqueKeys("week", "month", "opensAt")
final case class SampleText(
    id: RefTo[SampleText],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    note: Option[String],
    title: NonEmptyString,
    alias: MinLengthString[2],
    summary: MaxLengthString[20],
    code: LengthString[2, 8],
    email: Email,
    site: UrlString,
    color: HexColor,
    slug: Slug,
    phone: PhoneNumber,
    week: YearWeek,
    month: YearMonth,
    opensAt: LocalTime,
    photo: Option[StoredFileRef],
    level: SampleLevel,
    parentId: Option[RefTo[SampleText]]
) extends Entity[SampleText] derives MarcelCodec, MarcelEntity:
  def parent(using db: TypedDb[?]): Option[SampleText] = parentId.flatMap(db.view[SampleText].find)

final case class SampleNumber(
    id: RefTo[SampleNumber],
    createdAt: Instant,
    updatedAt: Instant,
    count: Int,
    total: Long,
    ratio: Double,
    optional: Option[Double],
    positive: PositiveInt,
    seats: NonNegativeInt,
    stars: BoundedInt[1, 5],
    views: PositiveLong,
    likes: NonNegativeLong,
    price: MoneyCents["BRL"],
    lasts: NonNegativeDuration,
    pause: PositiveDuration,
    isOpen: Boolean,
    isPaid: Option[Boolean]
) extends Entity[SampleNumber] derives MarcelCodec, MarcelEntity

final case class SampleTime(
    id: RefTo[SampleTime],
    createdAt: Instant,
    updatedAt: Instant,
    day: LocalDate,
    at: Instant,
    room: String,
    booked: DateTimeInterval,
    stay: DateInterval.Exclusive,
    trip: DateInterval.Inclusive,
    term: MonthInterval.Exclusive,
    season: MonthInterval.Inclusive,
    shift: Option[TimeOfDayInterval]
) extends Entity[SampleTime] derives MarcelCodec, MarcelEntity

@unbounded
final case class SampleDocument(
    id: RefTo[SampleDocument],
    createdAt: Instant,
    updatedAt: Instant,
    part: SamplePart,
    parts: List[SamplePart],
    labels: Map[String, String],
    shape: SampleShape,
    raw: Json,
    optional: Option[SamplePart]
) extends Entity[SampleDocument] derives MarcelCodec, MarcelEntity

final case class SampleEvolved(
    id: RefTo[SampleEvolved],
    createdAt: Instant,
    updatedAt: Instant,
    label: String,
    stars: Int,
    level: SampleLevel,
    size: Double
) extends Entity[SampleEvolved] derives MarcelCodec, MarcelEntity

object SampleSchema:
  /** Has a default of each kind, and none of the framework's fields. */
  private val defaults: EntityDef[Json] = EntityDef[Json](
    EntityName("sampleDefaults"),
    Map(
      "text" -> FieldDef.Str(required = false, Some("a \"text\"")),
      "count" -> FieldDef.Num(required = false, NumberKind.Integer, Some(3)),
      "ratio" -> FieldDef.Num(required = false, NumberKind.Decimal, Some(0.1)),
      "isOpen" -> FieldDef.Bool(required = false, Some(true)),
      "day" -> FieldDef.DateOnly(required = false, Some("2026-12-29")),
      "at" -> FieldDef.DateTime(required = false, Some(1_000L)),
      "price" -> FieldDef.Money(required = false, "USD", Some(250L)),
      "lasts" -> FieldDef.Duration(required = false, Some(60_000L)),
      "booked" -> FieldDef.DateTimeInterval(
        required = false,
        DateTimeInterval.exclusive(Instant.ofEpochMilli(0L), Instant.ofEpochMilli(1_000L)).toOption
      ),
      "stay" -> FieldDef.DateInterval(
        required = false,
        IntervalEnd.Inclusive,
        DateInterval.Inclusive.of(LocalDate.of(2026, 12, 30), LocalDate.of(2027, 1, 1)).toOption
      ),
      "term" -> FieldDef.MonthInterval(
        required = false,
        IntervalEnd.Exclusive,
        MonthInterval.Exclusive.of(YearMonth.of(2026, 11), YearMonth.of(2027, 2)).toOption
      ),
      "shift" -> FieldDef.TimeOfDayInterval(
        required = false,
        TimeOfDayInterval.exclusive(LocalTime.of(22, 0), LocalTime.of(6, 0)).toOption
      ),
      "level" -> FieldDef.Enum(
        required = false,
        EnumName("SampleLevel"),
        List("Low", "High"),
        Some("Low")
      )
    )
  )

  private val ephemeral: EntityDef[Json] = EntityDef[Json](
    EntityName("sampleEphemeral"),
    Map("text" -> FieldDef.Str(required = false)),
    ephemeral = true
  )

  val entities: List[EntityDef[?]] = Schema.entitiesOf[SampleSchema] ++ List(defaults, ephemeral)

  val invariants: InvariantSet = Invariants.exhaustive[SampleSchema](
    Invariant.sum[SampleNumber](_.isOpen, _.total).atMost(Long.MaxValue),
    // Throws for a name under four characters, which marks its row.
    Invariant.count[SampleText](_.level).where(_.name.charAt(3) != '-').atMost(1_000),
    Invariant.noOverlap[SampleTime](_.room).range(_.booked),
    Invariant.none[SampleDocument],
    Invariant.none[SampleEvolved]
  )

  val migrations: List[Migration[?]] = List(FirstEvolution, SecondEvolution)

  private object FirstEvolution extends Migration[SampleSchema]:
    val date: LocalDate = LocalDate.of(2026, 1, 1)
    val slug = "first"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[SampleEvolved]
        .renameField("title", "label")
        .addField[Int]("stars", 3)
        .removeField("color")
        .build
    )

  private object SecondEvolution extends Migration[SampleSchema]:
    val date: LocalDate = LocalDate.of(2026, 1, 2)
    val slug = "second"
    override val schemaEvolutions: List[SchemaEvolution] = List(
      evolutionFor[SampleEvolved]
        .transformField[String]("size", _.length.toDouble)
        .custom(fields =>
          if fields.contains("level") then fields else fields + ("level" -> "Low".asJson)
        )
        .build
    )
