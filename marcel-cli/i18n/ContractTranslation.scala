package marcel.cli.i18n

import io.circe.{Decoder, DecodingFailure, Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.i18n.Locale

/** Flat in memory; encoded files preserve contract nesting and order. */
final case class ContractTranslation(
    locale: Locale,
    entries: List[(ContractKey, Option[String])],
    sourceTexts: Map[String, String] = Map.empty
):
  def byPath: Map[String, Option[String]] =
    entries.map((path, value) => path.render -> value).toMap

object ContractTranslation:
  val SchemaVersion: Int = 1

  private val SchemaVersionField = "schemaVersion"
  private val LocaleField = "locale"
  private val SchemaField = "$schema"
  private val SourceTextsField = "sourceTexts"

  /** File metadata must not be interpreted as translation entries. */
  private val ReservedRootFields: Set[String] =
    Set(SchemaField, SchemaVersionField, LocaleField, SourceTextsField)

  private final case class TranslationMetadata(
      schemaVersion: Int,
      locale: String
  ) derives Decoder

  private enum TranslationTree:
    case Branch(fields: List[(String, TranslationTree)])
    case Leaf(value: Option[String])

  private object TranslationTree:
    given Decoder[TranslationTree] = Decoder.instance { cursor =>
      if cursor.value.isNull then Right(Leaf(None))
      else
        cursor
          .as[String]
          .map(text => Leaf(Some(text)))
          .orElse(
            cursor.as[JsonObject].flatMap { obj =>
              obj.toList
                .foldLeft[Decoder.Result[List[(String, TranslationTree)]]](Right(Nil)) {
                  case (decoded, (name, _)) =>
                    for
                      fields <- decoded
                      child <- cursor.downField(name).as[TranslationTree]
                    yield fields :+ (name -> child)
                }
                .map(Branch(_))
            }
          )
          .left
          .map {
            case failure if failure.history != cursor.history => failure
            case _ => DecodingFailure("expected a string, null, or object", cursor.history)
          }
    }

  /** Reject malformed leaves instead of guessing at their shape. */
  def decode(raw: String): Either[I18nFailure, ContractTranslation] =
    val source = "the contract translation file"
    for
      json <- parse(raw).left.map(failure => I18nFailure.MalformedJson(source, failure.message))
      root <- json.asObject.toRight(I18nFailure.UnexpectedShape(source, "must be a JSON object"))
      metadata <- json
        .as[TranslationMetadata]
        .left
        .map(failure => I18nFailure.UnexpectedShape(source, failure.getMessage))
      _ <- Either.cond(
        metadata.schemaVersion == SchemaVersion,
        (),
        I18nFailure.UnsupportedSchemaVersion(source, metadata.schemaVersion.toString)
      )
      locale <- Locale
        .fromTag(metadata.locale)
        .toRight(I18nFailure.UnknownLocale(source, metadata.locale))
      sourceTexts <- root(SourceTextsField) match
        case None => Right(Map.empty[String, String])
        case Some(value) =>
          value
            .as[Map[String, String]]
            .left
            .map(failure => I18nFailure.UnexpectedShape(source, failure.getMessage))
      translationJson = Json.fromJsonObject(root.filterKeys(key => !ReservedRootFields(key)))
      tree <- translationJson
        .as[TranslationTree]
        .left
        .map(failure => I18nFailure.UnexpectedShape(source, failure.getMessage))
      entries = flatten(ContractKey.root, tree)
    yield ContractTranslation(locale, entries, sourceTexts)

  private def flatten(
      base: ContractKey,
      tree: TranslationTree
  ): List[(ContractKey, Option[String])] =
    tree match
      case TranslationTree.Leaf(value) => List(base -> value)
      case TranslationTree.Branch(fields) =>
        fields.flatMap { case (key, child) => flatten(base / key, child) }

  /** Encodes nested JSON while preserving entry order. */
  def encode(contractTranslation: ContractTranslation): String =
    val body = contractTranslation.entries.foldLeft(JsonObject.empty) {
      case (document, (path, value)) =>
        insert(document, path.segments, value.fold(Json.Null)(_.asJson))
    }
    Json
      .fromJsonObject(
        JsonObject(
          SchemaVersionField -> SchemaVersion.asJson,
          LocaleField -> contractTranslation.locale.tag.asJson,
          SourceTextsField -> Json.fromFields(
            contractTranslation.sourceTexts.toList
              .sortBy(_._1)
              .map((path, text) => path -> text.asJson)
          )
        ).deepMerge(body)
      )
      .spaces2 + "\n"

  private def insert(document: JsonObject, segments: List[String], value: Json): JsonObject =
    segments match
      case Nil => document
      case last :: Nil => document.add(last, value)
      case head :: tail =>
        val nested = document(head).flatMap(_.asObject).getOrElse(JsonObject.empty)
        document.add(head, Json.fromJsonObject(insert(nested, tail, value)))
