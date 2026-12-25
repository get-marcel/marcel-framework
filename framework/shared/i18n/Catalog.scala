package marcel.i18n

import io.circe.{Codec, Decoder, DecodingFailure, Encoder, HCursor, Json}
import io.circe.syntax.*
import marcel.core.EnumName

/** A pending entry is JSON `null` and renders as the English source. */
enum CatalogEntry:
  case Text(value: String)
  case Plural(one: String, other: String, zero: Option[String])
  case Pending
  case PendingPlural

object CatalogEntry:
  /** Pending shapes live only in the file, so the codec keeps both. */
  given Codec[CatalogEntry] = Codec.from(
    (cursor: HCursor) =>
      cursor.focus match
        case Some(json) if json.isNull => Right(CatalogEntry.Pending)
        case _ =>
          cursor.as[String].map(CatalogEntry.Text(_)).left.flatMap { _ =>
            for
              one <- cursor.get[Option[String]]("one")
              other <- cursor.get[Option[String]]("other")
              zero <- cursor.get[Option[String]]("zero")
              entry <- (one, other) match
                case (Some(oneForm), Some(otherForm)) =>
                  Right(CatalogEntry.Plural(oneForm, otherForm, zero))
                case (None, None) => Right(CatalogEntry.PendingPlural)
                case _ =>
                  Left(
                    DecodingFailure(
                      "a plural entry needs both 'one' and 'other', or both as null",
                      cursor.history
                    )
                  )
            yield entry
          }
    ,
    {
      case CatalogEntry.Text(value) => value.asJson
      case CatalogEntry.Plural(one, other, zero) =>
        Json
          .obj("one" -> one.asJson, "other" -> other.asJson)
          .deepMerge(zero.fold(Json.obj())(value => Json.obj("zero" -> value.asJson)))
      case CatalogEntry.Pending => Json.Null
      case CatalogEntry.PendingPlural => Json.obj("one" -> Json.Null, "other" -> Json.Null)
    }
  )

/** Why a locale file is unreadable; `translate` must not overwrite it. */
enum CatalogUnreadable:
  case NotJson(detail: String)
  case NotACatalog(detail: String)

  def render: String = this match
    case NotJson(detail) => s"not valid JSON: $detail"
    case NotACatalog(detail) => detail

/** The translations for one locale: message keys (the English source text) to entries, plus enum
  * labels keyed by enum type name and case name.
  */
final case class Catalog(
    locale: Locale,
    messages: Map[String, CatalogEntry],
    enums: Map[EnumName, Map[String, String]]
)

object Catalog:
  def empty(locale: Locale): Catalog = Catalog(locale, Map.empty, Map.empty)

  /** Whether an entry is still waiting for a translation — the two scaffolded shapes, and the blank
    * string a rejected translation leaves behind.
    */
  def isPendingEntry(entry: CatalogEntry): Boolean = entry match
    case CatalogEntry.Pending | CatalogEntry.PendingPlural => true
    case CatalogEntry.Text(value) => value.isBlank
    case CatalogEntry.Plural(one, other, _) => one.isBlank || other.isBlank

  /** Sorted JSON, read back by the same codec. */
  def render(catalog: Catalog): String =
    val messages = Json.obj(
      catalog.messages.toList.sortBy(_._1).map((key, entry) => key -> entry.asJson)*
    )
    val enums = Json.obj(
      catalog.enums.toList
        .sortBy(_._1.value)
        .map((enumName, labels) =>
          enumName.value -> Json.obj(labels.toList.sortBy(_._1).map((c, l) => c -> l.asJson)*)
        )*
    )
    // circe indents an EMPTY object across three lines, one of which is nothing but whitespace.
    // A catalog with no enums is the common case, so it is collapsed to `{}` here.
    val printed = CatalogPrinter
      .print(
        Json.obj(
          "locale" -> catalog.locale.asJson,
          "messages" -> messages,
          "enums" -> enums
        )
      )
    EmptyObjectPattern.replaceAllIn(printed, "{}") + "\n"

  /** The exact inverse of [[render]], and the reader every WRITER of a catalog uses before it
    * rewrites one, so "this file cannot be read" means the same thing everywhere.
    */
  def parse(raw: String): Either[CatalogUnreadable, Catalog] =
    io.circe.parser
      .parse(raw)
      .left
      .map(failure => CatalogUnreadable.NotJson(failure.message))
      .flatMap(_.as[Catalog].left.map(failure => CatalogUnreadable.NotACatalog(failure.getMessage)))

  private val KnownSections = Set("locale", "messages", "enums")

  /** Two-space indent with no space before the colon — ordinary JSON as an editor and every diff
    * tool expect it. circe's own `spaces2` writes `"key" : value`, which is valid and reads wrong.
    */
  private val CatalogPrinter =
    io.circe.Printer.spaces2.copy(colonLeft = "", objectCommaLeft = "", arrayCommaLeft = "")

  private val EmptyObjectPattern = "\\{\\s*\\}".r

  /** Strict on purpose: an unknown top-level section is almost always a typo (`message`,
    * `enumLabels`) that would otherwise silently translate nothing, and a catalog is written by a
    * tool, not by hand.
    */
  given Codec[Catalog] = Codec.from(
    (cursor: HCursor) =>
      for
        _ <- cursor.keys
          .map(_.filterNot(KnownSections.contains).toList)
          .filter(_.nonEmpty)
          .map(unknown =>
            DecodingFailure(
              s"unknown catalog section(s): ${unknown.mkString(", ")} " +
                s"(expected ${KnownSections.toList.sorted.mkString(", ")})",
              cursor.history
            )
          )
          .toLeft(())
        locale <- cursor.get[Locale]("locale")
        messages <- cursor.getOrElse[Map[String, CatalogEntry]]("messages")(Map.empty)
        enums <- cursor.getOrElse[Map[EnumName, Map[String, String]]]("enums")(Map.empty)
      yield Catalog(locale, messages, enums),
    catalog =>
      Json.obj(
        "locale" -> catalog.locale.asJson,
        "messages" -> catalog.messages.asJson,
        "enums" -> catalog.enums.asJson
      )
  )

  /** `overlay` wins, except that a `Pending` in the overlay does NOT erase a real translation from
    * the base — an app catalog scaffolded with `null`s must not blank out the framework's own
    * strings.
    */
  def merge(base: Catalog, overlay: Catalog): Catalog =
    val mergedMessages = overlay.messages.foldLeft(base.messages) { (acc, entry) =>
      val (key, value) = entry
      value match
        case CatalogEntry.Pending | CatalogEntry.PendingPlural
            if acc.get(key).exists(existing => !isPendingEntry(existing)) =>
          acc
        case _ => acc.updated(key, value)
    }
    val mergedEnums = overlay.enums.foldLeft(base.enums) { (acc, entry) =>
      val (enumName, labels) = entry
      acc.updated(enumName, acc.getOrElse(enumName, Map.empty) ++ labels)
    }
    Catalog(overlay.locale, mergedMessages, mergedEnums)

  /** Source-free checks; only `marcel i18n check` knows missing keys. */
  def validate(catalog: Catalog): List[CatalogProblem] =
    val messageProblems = catalog.messages.toList.sortBy(_._1).flatMap { (key, entry) =>
      val expected = placeholders(key)
      entry match
        case CatalogEntry.Pending | CatalogEntry.PendingPlural => Nil
        case CatalogEntry.Text(value) =>
          emptyProblem(key, value) ++
            mismatch(key, expected, placeholders(value), isCountAllowed = false)
        case CatalogEntry.Plural(one, other, zero) =>
          val forms = List(one, other) ++ zero.toList
          forms.flatMap(form => emptyProblem(key, form)) ++
            forms
              .flatMap(form => mismatch(key, expected, placeholders(form), isCountAllowed = true))
    }
    val enumProblems = catalog.enums.toList.sortBy(_._1).flatMap { (enumName, labels) =>
      labels.toList.sortBy(_._1).collect {
        case (caseName, label) if label.isBlank => CatalogProblem.EmptyEnumLabel(enumName, caseName)
      }
    }
    messageProblems ++ enumProblems

  /** `{n}` is injected by the plural renderer, so a plural form may use it even when the key does
    * not.
    */
  private[i18n] val PluralCountPlaceholder = "n"

  private[i18n] val PlaceholderPattern = "\\{([A-Za-z_][A-Za-z0-9_]*)\\}".r

  /** Anything that opens and closes a brace, placeholder or not. The declaration macros use it to
    * tell a typo (`{1st}`) from prose that legitimately has no placeholder at all.
    */
  private[i18n] val BracedPattern = "\\{([^{}]*)\\}".r

  private[i18n] val PlaceholderNamePattern = "[A-Za-z_][A-Za-z0-9_]*".r

  /** The `{name}` tokens of a template. */
  def placeholders(template: String): Set[String] =
    PlaceholderPattern.findAllMatchIn(template).map(_.group(1)).toSet

  /** The same tokens in order of first appearance, without repeats. A definition's argument list is
    * a TUPLE type, so it needs an order, and "as written" is the only one a reader can predict.
    */
  def placeholderNames(template: String): List[String] =
    PlaceholderPattern.findAllMatchIn(template).map(_.group(1)).toList.distinct

  private def emptyProblem(key: String, value: String): List[CatalogProblem] =
    if value.isBlank then List(CatalogProblem.EmptyTranslation(key)) else Nil

  /** A dropped `{name}` loses information and an invented one renders literally, so both are
    * defects. `{n}` is the one exception, and only inside a plural: the renderer injects it, so a
    * plural form may use it or not regardless of the key.
    */
  private def mismatch(
      key: String,
      expected: Set[String],
      found: Set[String],
      isCountAllowed: Boolean
  ): List[CatalogProblem] =
    val tolerated = if isCountAllowed then Set(PluralCountPlaceholder) else Set.empty[String]
    val invented = found.diff(expected).diff(tolerated)
    val dropped = expected.diff(found).diff(tolerated)
    if invented.isEmpty && dropped.isEmpty then Nil
    else List(CatalogProblem.PlaceholderMismatch(key, expected, found))

/** A defect found in a catalog by [[Catalog.validate]]. */
enum CatalogProblem:
  case PlaceholderMismatch(key: String, expected: Set[String], found: Set[String])
  case EmptyTranslation(key: String)
  case EmptyEnumLabel(enumName: EnumName, caseName: String)

  /** Whether this is "not translated YET" rather than a defect. The two are different states and
    * only the second may stop anything: an empty value is what a writer leaves behind when the
    * translator was unreachable or answered something invalid, and an app whose catalog is half
    * scaffolded renders English and must still boot. A placeholder mismatch is the opposite — it
    * renders a literal `{name}` or silently drops information, and no fallback repairs it.
    */
  def isPending: Boolean = this match
    case PlaceholderMismatch(_, _, _) => false
    case EmptyTranslation(_) => true
    case EmptyEnumLabel(_, _) => true

  def render: String = this match
    case PlaceholderMismatch(key, expected, found) =>
      s"key '$key': placeholders ${renderSet(found)} do not match " +
        s"the source's ${renderSet(expected)}"
    case EmptyTranslation(key) => s"key '$key': empty translation"
    case EmptyEnumLabel(enumName, caseName) =>
      s"enum '${enumName.value}.$caseName': empty label"

  private def renderSet(names: Set[String]): String =
    if names.isEmpty then "{}" else names.toList.sorted.map(name => s"{$name}").mkString(", ")
