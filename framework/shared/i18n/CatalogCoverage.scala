package marcel.i18n

/** How one locale file disagrees with the app's [[CopyCatalog]]. */
enum CatalogCoverage:
  /** The catalog entry this is about: a message key, or `enums.<Enum>.<Case>`. */
  def key: String

  /** A definition the locale file does not carry at all. An error: the app would render English. */
  case Missing(override val key: String, id: String)

  /** Carried, but with nothing in it yet — `null`, `{one: null, other: null}`, or blank. */
  case Pending(override val key: String, id: String)

  /** Translated, but no definition claims it; `translate` prunes it. */
  case Orphan(override val key: String)

  /** A plural translated as a single string, or the reverse. */
  case ShapeMismatch(override val key: String, id: String, isPluralExpected: Boolean)

  /** A translation whose `{placeholders}` contradict the definition's. */
  case PlaceholderMismatch(
      override val key: String,
      id: String,
      expected: Set[String],
      found: Set[String]
  )

  /** Whether this stops a publish. "Not translated yet" and "nothing reads this any more" are
    * states a half-translated app legitimately passes through; a wrong SHAPE is not — it renders a
    * literal `{name}` or drops information, and no English fallback repairs it.
    */
  def isError: Boolean = this match
    case Missing(_, _) => true
    case ShapeMismatch(_, _, _) => true
    case PlaceholderMismatch(_, _, _, _) => true
    case Pending(_, _) => false
    case Orphan(_) => false

  def render: String = this match
    case Missing(key, id) => s"'$key' (Copy.$id) has no entry"
    case Pending(key, id) => s"'$key' (Copy.$id) is not translated yet"
    case Orphan(key) => s"'$key' is translated but no definition asks for it any more"
    case ShapeMismatch(key, id, isPluralExpected) =>
      if isPluralExpected then s"'$key' (Copy.$id) is a plural but is translated as a single value"
      else s"'$key' (Copy.$id) is a single message but is translated as a plural"
    case PlaceholderMismatch(key, id, expected, found) =>
      s"'$key' (Copy.$id): placeholders ${renderSet(found)} do not match " +
        s"the definition's ${renderSet(expected)}"

  private def renderSet(names: Set[String]): String =
    if names.isEmpty then "{}" else names.toList.sorted.map(name => s"{$name}").mkString(", ")

object CatalogCoverage:

  /** The whole comparison, in a deterministic order: the source manifest's own order first (so a
    * report reads like the `Copy` object), then the orphans by key.
    */
  def of(source: CopyCatalog, catalog: Catalog): List[CatalogCoverage] =
    val declared = source.entries.flatMap(entry => coverageOf(entry, catalog))
    val claimedKeys = source.entries.flatMap(claimedKeysOf).toSet
    val orphanMessages = catalog.messages.keys.toList.sorted
      .filterNot(claimedKeys.contains)
      .map(CatalogCoverage.Orphan(_))
    val orphanEnums = catalog.enums.toList
      .sortBy(_._1.value)
      .flatMap((enumName, labels) =>
        labels.keys.toList.sorted
          .map(caseName => CopyKey.enumCase(enumName, caseName))
          .filterNot(claimedKeys.contains)
          .map(CatalogCoverage.Orphan(_))
      )
    declared ++ orphanMessages ++ orphanEnums

  /** Every catalog key one definition owns: one for a message, one per case for an enum. */
  private def claimedKeysOf(entry: CopyEntry): List[String] = entry match
    case CopyEntry.Enum(_, enumName, cases) =>
      cases.map(value => CopyKey.enumCase(enumName, value.caseName))
    case other => List(other.key)

  private def coverageOf(entry: CopyEntry, catalog: Catalog): List[CatalogCoverage] = entry match
    case CopyEntry.Text(id, _, _, placeholders) =>
      messageCoverage(entry.key, id, placeholders.toSet, isPlural = false, catalog)
    case CopyEntry.Plural(id, _, _, _, placeholders) =>
      messageCoverage(entry.key, id, placeholders.toSet, isPlural = true, catalog)
    case CopyEntry.Enum(id, enumName, cases) =>
      cases.flatMap { value =>
        val key = CopyKey.enumCase(enumName, value.caseName)
        catalog.enums.get(enumName).flatMap(_.get(value.caseName)) match
          case None => List(CatalogCoverage.Missing(key, id))
          case Some(label) if label.isBlank => List(CatalogCoverage.Pending(key, id))
          case Some(_) => Nil
      }

  private def messageCoverage(
      key: String,
      id: String,
      expected: Set[String],
      isPlural: Boolean,
      catalog: Catalog
  ): List[CatalogCoverage] =
    catalog.messages.get(key) match
      case None => List(CatalogCoverage.Missing(key, id))
      case Some(CatalogEntry.Pending) =>
        if isPlural then List(CatalogCoverage.ShapeMismatch(key, id, isPluralExpected = true))
        else List(CatalogCoverage.Pending(key, id))
      case Some(CatalogEntry.PendingPlural) =>
        if isPlural then List(CatalogCoverage.Pending(key, id))
        else List(CatalogCoverage.ShapeMismatch(key, id, isPluralExpected = false))
      case Some(CatalogEntry.Text(value)) =>
        if isPlural then List(CatalogCoverage.ShapeMismatch(key, id, isPluralExpected = true))
        else if value.isBlank then List(CatalogCoverage.Pending(key, id))
        else placeholderCoverage(key, id, expected, List(value), isCountAllowed = false)
      case Some(CatalogEntry.Plural(one, other, zero)) =>
        if !isPlural then List(CatalogCoverage.ShapeMismatch(key, id, isPluralExpected = false))
        else
          val forms = List(one, other) ++ zero.toList
          if forms.exists(_.isBlank) then List(CatalogCoverage.Pending(key, id))
          else placeholderCoverage(key, id, expected, forms, isCountAllowed = true)

  /** A dropped `{name}` loses information and an invented one renders literally, so both are
    * defects. `{n}` is the one exception, and only inside a plural: the renderer injects it, so a
    * plural form may use it or not regardless of what the definition declares.
    */
  private def placeholderCoverage(
      key: String,
      id: String,
      expected: Set[String],
      forms: List[String],
      isCountAllowed: Boolean
  ): List[CatalogCoverage] =
    val tolerated =
      if isCountAllowed then Set(Catalog.PluralCountPlaceholder) else Set.empty[String]
    forms.flatMap { form =>
      val found = Catalog.placeholders(form)
      val invented = found.diff(expected).diff(tolerated)
      val dropped = expected.diff(found).diff(tolerated)
      if invented.isEmpty && dropped.isEmpty then Nil
      else List(CatalogCoverage.PlaceholderMismatch(key, id, expected, found))
    }.distinct
