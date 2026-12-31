package marcel.i18n

import cats.data.NonEmptyList
import io.circe.syntax.*
import io.circe.{Decoder, HCursor, Json}

/** What an app says in English and the languages it is shown in: all `marcel i18n` needs to know
  * about an app.
  */
final case class AppCopy(locales: NonEmptyList[Locale], definitions: CopyCatalog):
  /** The languages that need a catalog. English is the source, so it never does. */
  def translatedLocales: List[Locale] = locales.toList.filterNot(_ == Locale.En).distinct

object AppCopy:
  /** The document `marcel.i18n.CopyCatalogPrinter` writes and `marcel i18n` decodes. */
  def encode(copy: AppCopy): Json =
    Json.obj("locales" -> copy.locales.asJson, "copy" -> CopyCatalog.encode(copy.definitions))

  def decode(json: Json): Either[CopyCatalogUndecodable, AppCopy] =
    val cursor: HCursor = json.hcursor
    def field[A: Decoder](name: String): Either[CopyCatalogUndecodable, A] =
      cursor
        .get[A](name)
        .left
        .map(failure => CopyCatalogUndecodable.Malformed(failure.getMessage))
    for
      locales <- field[NonEmptyList[Locale]]("locales")
      definitions <- field[Json]("copy").flatMap(CopyCatalog.decode)
    yield AppCopy(locales, definitions)
