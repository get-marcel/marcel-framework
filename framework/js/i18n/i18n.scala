package marcel.i18n

import marcel.platform.PageLocal

/** Owns the browser's active translation catalog. */
object I18n:

  private final case class Installed(messages: Messages, source: CopyCatalog)

  // Keep messages and their source catalog in one atomic update.
  private val pageCatalog: PageLocal[Installed] = PageLocal(
    Installed(Messages.source, CopyCatalog.empty)
  )

  private def installed: Installed = pageCatalog.value

  /** The served bootstrap locale, or the installed catalog locale when no bootstrap is present.
    * Available before catalog installation.
    */
  def inputLocale: Locale =
    BrowserI18nBootstrap.read.map(_.locale).getOrElse(current.locale)

  /** The catalog in force. English source until the shell installs a catalog. */
  def current: Messages = installed.messages

  /** Replaces the active translations, keeping the app's source definitions. */
  def install(messages: Messages): Unit =
    pageCatalog.value =
      installed.copy(messages = Messages.of(messages.locale, messages.catalog, installed.source))

  /** Installs the app's source definitions used for enum labels. */
  def installSource(catalog: CopyCatalog): Unit =
    val messages = installed.messages
    pageCatalog.value = Installed(Messages.of(messages.locale, messages.catalog, catalog), catalog)

/** Translate a definition declared in the app's `Copy`, substituting `{name}` placeholders from
  * `args`.
  *
  * {{{
  * text(t(Copy.bookAnAppointment))
  * text(t(Copy.greeting, "name" -> customer.name.value))
  * }}}
  *
  * Two things the compiler checks here: the arguments supplied are exactly the definition's
  * placeholder names, and the call is not in a field evaluated when its owner is constructed —
  * which would read the catalog before the shell installs it and freeze the text as English.
  */
inline def t[Names <: Tuple](
    inline definition: CopyText[Names],
    inline args: (String, ArgValue)*
): Translated = ${ ClientI18nMacro.textImpl[Names]('definition, 'args) }

def t(message: Message): Translated = I18n.current(message)

/** The translated label of an enum value (`t(booking.status)` -> "Confirmado"). The `EnumCopy` is
  * the app's own, from `import app.Copy.given`.
  */
def t[E <: scala.reflect.Enum](value: E)(using EnumCopy[E]): Translated =
  I18n.current.label(value)

/** Count-dependent translation. `{n}` is injected by the renderer, so it is never an argument.
  *
  * {{{
  * text(tn(bookings.size, Copy.bookingCount))
  * }}}
  */
inline def tn[Names <: Tuple](
    count: Long,
    inline definition: CopyPlural[Names],
    inline args: (String, ArgValue)*
): Translated = ${ ClientI18nMacro.pluralImpl[Names]('count, 'definition, 'args) }

/** Locale-aware date/time/money/number formatting (`fmt.money(price)`, `fmt.dateTime(startAt)`).
  *
  * Same eager-field rule as `t`: the format tables come from the installed catalog, so reading them
  * when an object is constructed freezes the source locale's formatting.
  */
inline def fmt: LocaleFormat = ${ ClientI18nMacro.formatImpl }

def currentLocale: Locale = I18n.current.locale
