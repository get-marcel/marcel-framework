package bakery

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.rules.*
import marcel.values.*

import java.time.{Instant, LocalDate}

// Outside `marcel`, whose classes count with the libraries, as an app is.
enum Shelf derives EnumCodec:
  case Counter, Window

@uniqueKeysNormalized("name")
final case class Loaf(
    id: RefTo[Loaf],
    createdAt: Instant,
    updatedAt: Instant,
    name: NonEmptyString,
    price: MoneyCents["USD"],
    email: Option[Email],
    bakedOn: LocalDate,
    shelf: Shelf
) extends Entity[Loaf] derives MarcelCodec, MarcelEntity

final case class Schema(loaves: Loaf)

val BakeryInvariants: InvariantSet = Invariants.exhaustive[Schema](
  Invariant.count[Loaf](_.shelf).where(_.name.value.length > 3).atMost(20)
)

object ShelfLimits:
  val byShelf: InvariantSet =
    Invariants.exhaustive[Schema](Invariant.count[Loaf](_.shelf).atMost(20))
  val byName: InvariantSet =
    Invariants.exhaustive[Schema](Invariant.count[Loaf](_.name).atMost(20))

object NamesInCapitals extends Migration[Schema]:
  val date = LocalDate.of(2026, 12, 1)
  val slug = "names_in_capitals"
  override val schemaEvolutions: List[SchemaEvolution] = List(
    evolutionFor[Loaf]
      .transformField[String]("name", name => NonEmptyString.unsafe(name.toUpperCase))
      .build
  )

object Ovens:
  object Gas:
    def replacement: Any = Electric
  object Electric:
    def replacement: Any = Gas

object Greeting:
  def text: Some[String] = Some("fresh today")
