package marcel.i18n

import marcel.core.EnumName

import scala.util.matching.Regex

/** One loaded catalog, ready to render. This is the whole presentation boundary: a [[Message]] is a
  * locale-independent value until it meets a `Messages`.
  *
  * A key the catalog does not have (or has as [[CatalogEntry.Pending]]) renders as the English
  * source, so a half-translated app degrades to English instead of to a key.
  */
final class Messages(
    val locale: Locale,
    private[marcel] val catalog: Catalog,
    val format: LocaleFormat,
    private[marcel] val sourceCopy: CopyCatalog
):

  def apply(message: Message): Translated = message match
    case text @ Message.Text(source, args, _) =>
      Translated(substitute(textTemplate(text.key, source), args))
    case plural @ Message.Plural(count, one, other, args, _) =>
      val template = pluralTemplate(plural.key, count, one, other)
      Translated(substitute(template, args + (Catalog.PluralCountPlaceholder -> Arg.Count(count))))

  /** Renders a message value. Everything a [[Message]] can carry has already been checked wherever
    * that value was built — at a `Copy` definition, or at the framework boundary that decoded it.
    */
  def render(message: Message): Translated = apply(message)

  /** Renders a manifest entry that takes no arguments. */
  private[marcel] def render(entry: CopyEntry.Text): Translated =
    render(Message.Text(entry.source, Map.empty, entry.context))

  /** `m(Copy.greeting, "name" -> customer.name.value)`. The definition carries the English source
    * and the placeholder names; the compiler checks the arguments against them.
    */
  inline def apply[Names <: Tuple](
      inline definition: CopyText[Names],
      inline args: (String, ArgValue)*
  ): Translated = render(Message.apply(definition, args*))

  /** The `one` form at exactly 1 and the `other` form at every other count, 0 included. A non-blank
    * `zero` form in the catalog wins at 0.
    */
  inline def plural[Names <: Tuple](
      count: Long,
      inline definition: CopyPlural[Names],
      inline args: (String, ArgValue)*
  ): Translated = render(Message.plural(count, definition, args*))

  /** The translated label of an enum value, falling back to the English source label the app
    * declared through [[EnumCopy]].
    */
  def label[E](value: E)(using definition: EnumCopy[E]): Translated =
    Translated(
      catalog.enums
        .get(definition.enumName)
        .flatMap(_.get(definition.caseName(value)))
        .filter(_.nonEmpty)
        .getOrElse(definition.label(value))
    )

  /** The untyped sibling of [[label]], for schema-driven rendering where only the enum's type name
    * and case name survive (`FieldDef.Enum`).
    *
    * The English fallback comes from the SOURCE manifest, not from re-humanising the case name: an
    * app that wrote `Currency.BRL -> "Brazilian real"` must see that label in a schema-driven form
    * too. Humanising is the last resort, for an enum the manifest does not know at all.
    */
  def enumLabel(enumName: EnumName, caseName: String): Translated =
    Translated(
      catalog.enums
        .get(enumName)
        .flatMap(_.get(caseName))
        .filter(_.nonEmpty)
        .orElse(sourceCopy.enumLabel(enumName, caseName))
        .getOrElse(EnumCopy.humanise(caseName))
    )

  private def textTemplate(key: String, source: String): String =
    catalog.messages.get(key) match
      case Some(CatalogEntry.Text(value)) if !value.isBlank => value
      // Anything else is a key that is not translated YET (scaffolded as `null`, or blanked by a
      // rejected translation) or a catalog defect (a plural entry under a non-plural key, which
      // `validate` cannot see without the source). English beats an empty string either way.
      case _ => source

  private def pluralTemplate(key: String, count: Long, one: String, other: String): String =
    catalog.messages.get(key) match
      case Some(CatalogEntry.Plural(translatedOne, translatedOther, translatedZero))
          if !translatedOne.isBlank && !translatedOther.isBlank =>
        // A blank `zero` is a form a human started and left empty, not a translation: rendering it
        // would blank the message at count 0 only. Same rule as `one`/`other` above, which fall
        // back to the English source when blank.
        selectForm(count, translatedOne, translatedOther, translatedZero.filterNot(_.isBlank))
      case _ => selectForm(count, one, other, zero = None)

  private def selectForm(count: Long, one: String, other: String, zero: Option[String]): String =
    zero.filter(_ => count == 0) match
      case Some(zeroForm) => zeroForm
      case None => if count == 1 then one else other

  /** Replace every `{name}` the args cover; an unknown placeholder is left literal so a
    * mis-declared argument is visible rather than silently blanked.
    *
    * One pass over the template's placeholders, never one pass per argument: a rendered value that
    * happens to contain `{other}` is output, not a template to substitute again, and the result
    * cannot depend on the args map's iteration order.
    */
  private def substitute(template: String, args: Map[String, Arg]): String =
    Catalog.PlaceholderPattern.replaceAllIn(
      template,
      placeholder =>
        Regex.quoteReplacement(
          args.get(placeholder.group(1)).map(render).getOrElse(placeholder.matched)
        )
    )

  private def render(arg: Arg): String = arg match
    case Arg.Text(value) => value
    case Arg.Translated(source) => textTemplate(source, source)
    case Arg.Count(value) => format.count(value)
    case Arg.Number(value) => format.number(value)
    case Arg.Instant(value) => format.dateTime(value)
    case Arg.Date(value) => format.date(value)
    case Arg.Month(value, DateFormat.MonthYear) => format.monthYear(value)
    case Arg.Month(value, DateFormat.ShortMonthYear) => format.shortMonthYear(value)
    case Arg.Money(cents, currency) => format.money(cents, currency)

/** On Scala.js the companion also supplies the browser's `given Messages`, so
  * `Copy.reviewMonth(month)` renders in the installed catalog; JVM code binds one explicitly.
  */
object Messages extends AmbientMessages:
  /** The identity renderer: English, no catalog. What the client uses before the catalog arrives,
    * and what the test gate runs against (`MARCEL_LOCALE=en`).
    */
  val source: Messages =
    new Messages(Locale.En, Catalog.empty(Locale.En), LocaleFormat.of(Locale.En), CopyCatalog.empty)

  def of(locale: Locale, catalog: Catalog): Messages =
    new Messages(locale, catalog, LocaleFormat.of(locale), CopyCatalog.empty)

  /** With the app's source manifest, so schema-driven rendering can fall back to the English the
    * app actually declared. The shell and the JVM runtime both build their renderer this way.
    */
  def of(locale: Locale, catalog: Catalog, sourceCopy: CopyCatalog): Messages =
    new Messages(locale, catalog, LocaleFormat.of(locale), sourceCopy)
