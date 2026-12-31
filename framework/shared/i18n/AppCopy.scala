package marcel.i18n

import cats.data.NonEmptyList
import io.circe.syntax.*
import io.circe.{Codec, Json}

/** What an app says in English and the languages it is shown in. */
final case class AppCopy(locales: NonEmptyList[Locale], definitions: CopyCatalog):
  /** The languages that need a catalog. English is the source, so it never does. */
  def translatedLocales: List[Locale] = locales.toList.filterNot(_ == Locale.En).distinct

object AppCopy:
  private final case class Document(locales: NonEmptyList[Locale], copy: Json)
      derives Codec.AsObject

  /** The document `marcel.i18n.CopyCatalogPrinter` writes and `marcel i18n` decodes. */
  def encode(copy: AppCopy): Json =
    Document(copy.locales, CopyCatalog.encode(copy.definitions)).asJson

  def decode(json: Json): Either[CopyCatalogUndecodable, AppCopy] =
    for
      document <- json
        .as[Document]
        .left
        .map(failure => CopyCatalogUndecodable.Malformed(failure.getMessage))
      definitions <- CopyCatalog.decode(document.copy)
    yield AppCopy(document.locales, definitions)
