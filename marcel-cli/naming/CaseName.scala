package marcel.cli.naming

import io.circe.{Decoder, Encoder}

import java.util.Locale

/** A value whose wire spelling is its case name in kebab-case. */
trait KebabWireName:
  def wireName: String = CaseName.kebab(toString)

trait KebabWireNameCodecs[Case <: KebabWireName]:
  def values: Array[Case]

  given Encoder[Case] = Encoder.encodeString.contramap(_.wireName)

  given Decoder[Case] = CaseName.decoder(values)(_.wireName)

/** Wire spellings derived from a Scala case name such as `I18nFileInvalid`. */
object CaseName:
  def words(caseName: String): List[String] =
    def isLowerOrDigit(character: Char): Boolean =
      (character >= 'a' && character <= 'z') || (character >= '0' && character <= '9')
    def isAsciiUpper(character: Char): Boolean = character >= 'A' && character <= 'Z'
    val wordStarts = caseName.indices.filter(index =>
      index == 0 || (isAsciiUpper(caseName(index)) && isLowerOrDigit(caseName(index - 1)))
    )
    (wordStarts :+ caseName.length)
      .sliding(2)
      .collect { case Seq(start, end) =>
        caseName.slice(start, end)
      }
      .toList

  def upperSnake(caseName: String): String =
    words(caseName).map(_.toUpperCase(Locale.ROOT)).mkString("_")

  def kebab(caseName: String): String =
    words(caseName).map(_.toLowerCase(Locale.ROOT)).mkString("-")

  def fromKebab(spelling: String): String =
    spelling.split('-').toList.filter(_.nonEmpty).map(_.capitalize).mkString

  private val ListedSpellingLimit: Int = 10

  /** Decodes one of `cases` by wire name; an unknown one lists the first ten. */
  def decoder[Case](cases: Iterable[Case])(wireName: Case => String): Decoder[Case] =
    val casesByWireName = cases.map(value => wireName(value) -> value).toMap
    val spellings = cases.map(wireName).toList
    val unlistedCount = spellings.size - ListedSpellingLimit
    val listedSpellings = spellings.take(ListedSpellingLimit).mkString(", ")
    val acceptedSpellings =
      if unlistedCount > 0 then s"$listedSpellings and $unlistedCount more" else listedSpellings
    Decoder.decodeString.emap(spelling =>
      casesByWireName.get(spelling).toRight(s"expected one of $acceptedSpellings, got '$spelling'")
    )
