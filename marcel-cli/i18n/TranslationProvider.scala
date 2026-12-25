package marcel.cli.i18n

import cats.data.NonEmptyList
import marcel.core.EnumName
import marcel.i18n.{Catalog, Locale}

/** Distinguish message, plural, enum, and contract inputs. */
enum TranslationKind:
  /** `sense` disambiguates identical English words with different meanings. */
  case Text(english: String, sense: Option[String])

  case Plural(one: String, other: String, sense: Option[String])

  case EnumLabel(enumName: EnumName, english: String)

  case Contract(path: ContractKey, english: String)

  def description: String = this match
    case Text(_, None) | Plural(_, _, None) => "a message the app renders"
    case Text(_, Some(sense)) => s"a message the app renders, in the sense of '$sense'"
    case Plural(_, _, Some(sense)) => s"a message the app renders, in the sense of '$sense'"
    case EnumLabel(enumName, _) => s"a case of the enum '${enumName.value}'"
    case Contract(path, _) => s"contract field '${path.render}'"

  def wire: String = this match
    case Text(_, _) => "message"
    case Plural(_, _, _) => "plural"
    case EnumLabel(_, _) => "enum"
    case Contract(_, _) => "contract"

  def englishForms: List[String] = this match
    case Text(english, _) => List(english)
    case Plural(one, other, _) => List(one, other)
    case EnumLabel(_, english) => List(english)
    case Contract(_, english) => List(english)

  def englishSource: String = englishForms.head

  def englishOther: Option[String] = this match
    case Plural(_, other, _) => Some(other)
    case _ => None

  def placeholders: Set[String] =
    englishForms.flatMap(Catalog.placeholders).toSet

  /** Source characters drive batch size budgeting. */
  def sourceLength: Int = englishForms.map(_.length).sum

/** Keep caller identity separate from request-local model tokens. */
final case class TranslationWork[Identity](identity: Identity, kind: TranslationKind):
  def sourceLength: Int = kind.sourceLength

/** Titles lead the capped glossary because each request repeats it. */
final case class Glossary(terms: List[(String, String)])

object Glossary:
  val MaxTerms = 80
  val empty: Glossary = Glossary(Nil)

  def of(preferred: List[(String, String)], rest: List[(String, String)]): Glossary =
    Glossary((preferred ++ rest).distinctBy(_._1).take(MaxTerms))

/** Preserve human-written zero forms even though the translator omits them. */
enum TranslatedValue:
  case Text(value: String)
  case Plural(one: String, other: String, zero: Option[String] = None)

/** Failures leave entries pending and allow English fallbacks. */
enum TranslationFailure:
  case NotConfigured(reason: String)

  /** A rejected key makes every remaining batch fail. */
  case Unauthorized(reason: String)

  case RateLimited(reason: String)

  case Transport(reason: String)

  case Rejected(reason: String)

  case BadResponse(reason: String)

  case UnknownResponseTokens(tokens: NonEmptyList[String])

  case DuplicateResponseTokens(tokens: NonEmptyList[String])

  case MissingResponseTokens(tokens: NonEmptyList[String])

  def render: String = this match
    case NotConfigured(reason) => s"translator not configured: $reason"
    case Unauthorized(reason) => s"translator rejected the API key: $reason"
    case RateLimited(reason) => s"translator rate-limited the run: $reason"
    case Transport(reason) => s"translator unreachable: $reason"
    case Rejected(reason) => s"translator refused the request: $reason"
    case BadResponse(reason) => s"translator returned an unusable response: $reason"
    case UnknownResponseTokens(tokens) =>
      s"translator returned unknown response token(s): ${tokens.toList.mkString(", ")}"
    case DuplicateResponseTokens(tokens) =>
      s"translator returned duplicate response token(s): ${tokens.toList.mkString(", ")}"
    case MissingResponseTokens(tokens) =>
      s"translator omitted response token(s): ${tokens.toList.mkString(", ")}"

final case class TranslationGroup[GroupIdentity, Identity](
    groupIdentity: GroupIdentity,
    work: NonEmptyList[TranslationWork[Identity]]
)

final case class TranslationGroupResult[GroupIdentity, Identity](
    groupIdentity: GroupIdentity,
    translations: Map[Identity, TranslatedValue],
    failures: List[TranslationFailure]
)

final case class TranslationRunResult[GroupIdentity, Identity](
    groups: List[TranslationGroupResult[GroupIdentity, Identity]]
)

trait TranslationProvider[GroupIdentity, Identity]:
  def run(
      groups: List[TranslationGroup[GroupIdentity, Identity]],
      glossary: Glossary,
      locale: Locale
  ): TranslationRunResult[GroupIdentity, Identity]
