package marcel.effects

import marcel.values.Email

import scala.annotation.tailrec

private[marcel] enum MailboxParseError:
  case ControlCharacter
  case MalformedAngleBrackets
  case MalformedDisplayName
  case InvalidAddress

private[marcel] final case class Mailbox private (address: Email, displayName: Option[String]):

  def headerValue: String =
    displayName.fold(address.value)(name =>
      s"${Mailbox.renderDisplayName(name)} <${address.value}>"
    )

private[marcel] object Mailbox:

  private val Rfc5322Specials: Set[Char] = "()<>[]:;@\\,.\"".toSet
  private val CharactersForbiddenInUnquotedName: Set[Char] = "\"<>".toSet

  def addressOnly(address: Email): Mailbox = Mailbox(address, None)

  def named(address: Email, displayName: String): Mailbox =
    val printableName = displayName.map(c => if Character.isISOControl(c) then ' ' else c).trim
    Mailbox(address, Some(printableName).filter(_.nonEmpty))

  def parse(raw: String): Either[MailboxParseError, Mailbox] =
    val trimmed = raw.trim
    if trimmed.exists(Character.isISOControl) then Left(MailboxParseError.ControlCharacter)
    else
      trimmed.lastIndexOf('<') match
        case -1 if trimmed.contains('>') => Left(MailboxParseError.MalformedAngleBrackets)
        case -1 => parseAddress(trimmed).map(addressOnly)
        case _ if !trimmed.endsWith(">") => Left(MailboxParseError.MalformedAngleBrackets)
        case openingBracketIndex =>
          for
            displayName <- parseDisplayName(trimmed.substring(0, openingBracketIndex).trim)
            address <- parseAddress(
              trimmed.substring(openingBracketIndex + 1, trimmed.length - 1)
            )
          yield Mailbox(address, displayName)

  private def parseAddress(rawAddress: String): Either[MailboxParseError, Email] =
    Email.parse(rawAddress).left.map(_ => MailboxParseError.InvalidAddress)

  private def parseDisplayName(rawName: String): Either[MailboxParseError, Option[String]] =
    if rawName.isEmpty then Right(None)
    else if rawName.length >= 2 && rawName.head == '"' && rawName.last == '"' then
      unescapeQuotedContent(rawName.substring(1, rawName.length - 1).toList, Nil)
        .map(name => Some(name.trim).filter(_.nonEmpty))
    else if rawName.exists(CharactersForbiddenInUnquotedName.contains) then
      Left(MailboxParseError.MalformedDisplayName)
    else Right(Some(rawName))

  @tailrec
  private def unescapeQuotedContent(
      remaining: List[Char],
      unescapedReversed: List[Char]
  ): Either[MailboxParseError, String] =
    remaining match
      case Nil => Right(unescapedReversed.reverse.mkString)
      case '\\' :: escaped :: rest => unescapeQuotedContent(rest, escaped :: unescapedReversed)
      case ('\\' | '"') :: _ => Left(MailboxParseError.MalformedDisplayName)
      case character :: rest => unescapeQuotedContent(rest, character :: unescapedReversed)

  private def renderDisplayName(name: String): String =
    if name.exists(Rfc5322Specials.contains) then
      val escaped = name.flatMap {
        case special @ ('"' | '\\') => s"\\$special"
        case character => character.toString
      }
      s"\"$escaped\""
    else name
