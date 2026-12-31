package marcel.i18n

import io.circe.syntax.*
import io.circe.{Decoder, Json}
import marcel.core.EnumName

/** The English a translation was written from, where the catalog key does not say it: a plural's
  * `other` form and an enum label.
  */
final case class SourceTexts(
    plurals: Map[String, String],
    enums: Map[EnumName, Map[String, String]]
)

object SourceTexts:
  private[i18n] val Section = "sourceTexts"

  val empty: SourceTexts = SourceTexts(Map.empty, Map.empty)

  def of(source: CopyCatalog): SourceTexts =
    SourceTexts(
      plurals = source.messages.collect { case entry @ CopyEntry.Plural(_, _, other, _, _) =>
        entry.key -> other
      }.toMap,
      enums = source.enums
        .map(section => section.enumName -> section.cases.map(c => c.caseName -> c.label).toMap)
        .toMap
    )

  given Decoder[SourceTexts] = Decoder.instance(cursor =>
    for
      plurals <- cursor.getOrElse[Map[String, String]]("plurals")(Map.empty)
      enums <- cursor.getOrElse[Map[EnumName, Map[String, String]]]("enums")(Map.empty)
    yield SourceTexts(plurals, enums)
  )

/** Why a locale file is unreadable; `marcel i18n sync` must not overwrite it. */
enum CatalogUnreadable:
  case NotJson(detail: String)
  case NotACatalog(detail: String)

  def render: String = this match
    case NotJson(detail) => s"not valid JSON: $detail"
    case NotACatalog(detail) => detail

/** An app's `web/i18n/<tag>.json` as its writer sees it. The runtime reads only the [[Catalog]]. */
final case class CatalogFile(catalog: Catalog, sourceTexts: SourceTexts):

  /** Sorted JSON, read back by [[CatalogFile.parse]]. */
  def render: String =
    val sections = List(
      "locale" -> catalog.locale.asJson,
      "messages" -> sorted(catalog.messages),
      "enums" -> sortedEnums(catalog.enums)
    )
    val sources = Option.when(sourceTexts != SourceTexts.empty)(
      SourceTexts.Section -> Json.obj(
        "plurals" -> sorted(sourceTexts.plurals),
        "enums" -> sortedEnums(sourceTexts.enums)
      )
    )
    val printed = CatalogFile.Printer.print(Json.fromFields(sections ++ sources))
    // circe prints an empty object across three lines.
    CatalogFile.EmptyObjectPattern.replaceAllIn(printed, "{}") + "\n"

  private def sorted[A: io.circe.Encoder](values: Map[String, A]): Json =
    Json.fromFields(values.toList.sortBy(_._1).map((key, value) => key -> value.asJson))

  private def sortedEnums(labels: Map[EnumName, Map[String, String]]): Json =
    sorted(labels.map((enumName, cases) => enumName.value -> sorted(cases)))

object CatalogFile:
  def empty(locale: Locale): CatalogFile = CatalogFile(Catalog.empty(locale), SourceTexts.empty)

  def parse(raw: String): Either[CatalogUnreadable, CatalogFile] =
    for
      json <- io.circe.parser
        .parse(raw)
        .left
        .map(failure => CatalogUnreadable.NotJson(failure.message))
      file <- decode(json).left
        .map(failure => CatalogUnreadable.NotACatalog(failure.getMessage))
    yield file

  private def decode(json: Json): Decoder.Result[CatalogFile] =
    for
      catalog <- json.as[Catalog]
      sourceTexts <- json.hcursor.getOrElse[SourceTexts](SourceTexts.Section)(SourceTexts.empty)
    yield CatalogFile(catalog, sourceTexts)

  // No space before the colon, as editors and diff tools expect.
  private val Printer =
    io.circe.Printer.spaces2.copy(colonLeft = "", objectCommaLeft = "", arrayCommaLeft = "")

  private val EmptyObjectPattern = "\\{\\s*\\}".r
