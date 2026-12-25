package marcel.cli.i18n

/** Structured failures for unreadable translations and model responses. */
enum I18nFailure:
  case MalformedJson(source: String, detail: String)
  case UnexpectedShape(source: String, detail: String)
  case UnsupportedSchemaVersion(source: String, found: String)
  case UnknownLocale(source: String, tag: String)

  /** The app artifact is missing or its Copy initializer failed. */
  case AppArtifactUnreadable(source: String, detail: String)

  /** The printer timed out while initializing app code or starting the JVM. */
  case AppArtifactTimedOut(source: String, seconds: Long)

  def render: String = this match
    case MalformedJson(source, detail) => s"$source is not valid JSON: $detail"
    case UnexpectedShape(source, detail) => s"$source: $detail"
    case UnsupportedSchemaVersion(source, found) =>
      s"$source declares an unsupported schemaVersion: $found"
    case UnknownLocale(source, tag) => s"$source declares an unknown locale tag '$tag'"
    case AppArtifactUnreadable(source, detail) =>
      s"could not read the app's copy manifest from $source: $detail"
    case AppArtifactTimedOut(source, seconds) =>
      s"could not read the app's copy manifest from $source: it did not answer within ${seconds}s"

/** Stable contract path used as the translation key. */
final case class ContractKey(segments: List[String]):
  def /(segment: String): ContractKey = ContractKey(segments :+ segment)
  def render: String = segments.mkString(".")

object ContractKey:
  val root: ContractKey = ContractKey(Nil)
  def of(segments: String*): ContractKey = ContractKey(segments.toList)

/** A translatable field and whether its translation is required. */
final case class ContractEntry(path: ContractKey, english: String, isRequired: Boolean = true)
