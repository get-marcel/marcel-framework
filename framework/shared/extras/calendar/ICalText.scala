package marcel.extras.calendar

import java.time.{Instant, LocalDateTime, ZoneOffset}
import scala.annotation.tailrec

object ICalText:

  val Crlf: String = "\r\n"

  // RFC 5545 limits content lines to 75 octets.
  val MaxLineOctets: Int = 75

  def escape(raw: String): String =
    val normalized = raw.replace("\r\n", "\n").replace('\r', '\n')
    normalized.iterator.map(escapeChar).mkString

  private def escapeChar(char: Char): String = char match
    case '\\' => "\\\\"
    case ';' => "\\;"
    case ',' => "\\,"
    case '\n' => "\\n"
    case other => other.toString

  def foldContentLine(contentLine: String): String =
    segmentsOf(contentLine).mkString(s"$Crlf ")

  def isSupportedYear(instant: Instant): Boolean =
    val year = LocalDateTime.ofInstant(instant, ZoneOffset.UTC).getYear
    year >= 0 && year <= 9999

  def formatUtcBasic(instant: Instant): String =
    require(isSupportedYear(instant), s"iCalendar has no four-digit year for $instant")
    val utc = LocalDateTime.ofInstant(instant, ZoneOffset.UTC)
    val date = s"${pad(utc.getYear, 4)}${pad(utc.getMonthValue, 2)}${pad(utc.getDayOfMonth, 2)}"
    val time = s"${pad(utc.getHour, 2)}${pad(utc.getMinute, 2)}${pad(utc.getSecond, 2)}"
    s"${date}T${time}Z"

  private def pad(value: Int, width: Int): String =
    val digits = value.toString
    "0" * math.max(0, width - digits.length) + digits

  private def segmentsOf(contentLine: String): List[String] =
    val continuationOctets = MaxLineOctets - 1

    @tailrec
    def loop(
        remaining: List[Int],
        current: String,
        currentOctets: Int,
        limit: Int,
        done: List[String]
    ): List[String] =
      remaining match
        case Nil => (current :: done).reverse
        case codePoint :: tail =>
          val width = utf8Octets(codePoint)
          // A code point fits fresh, so the fold loop always advances.
          if currentOctets + width > limit && current.nonEmpty then
            loop(remaining, "", 0, continuationOctets, current :: done)
          else loop(tail, current + stringOf(codePoint), currentOctets + width, limit, done)

    loop(codePointsOf(contentLine), "", 0, MaxLineOctets, Nil)

  private def utf8Octets(codePoint: Int): Int =
    if codePoint < 0x80 then 1
    else if codePoint < 0x800 then 2
    else if codePoint < 0x10000 then 3
    else 4

  // Split by code point so folding never breaks a surrogate pair.
  private def codePointsOf(text: String): List[Int] =
    @tailrec
    def loop(index: Int, acc: List[Int]): List[Int] =
      if index >= text.length then acc.reverse
      else
        val codePoint = text.codePointAt(index)
        loop(index + Character.charCount(codePoint), codePoint :: acc)
    loop(0, Nil)

  private def stringOf(codePoint: Int): String =
    String.valueOf(Character.toChars(codePoint))
