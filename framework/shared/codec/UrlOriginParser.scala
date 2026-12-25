package marcel.codec

import java.net.{IDN, URI}
import scala.util.Try

private[marcel] final case class UrlOrigin(asciiHost: String, port: Option[Int])

private[marcel] trait UrlOriginParser:
  def parse(origin: String): Option[UrlOrigin]

// Shared, not jvm/: the literal macro runs it when compiling for Scala.js.
private[marcel] object JdkUrlOriginParser extends UrlOriginParser:
  private val MaximumPort = 65535

  def parse(origin: String): Option[UrlOrigin] =
    for
      url <- Try(URI(origin).toURL).toOption
      if url.getAuthority.dropWhile(_ != ':').drop(1).forall(isAsciiDigit)
      asciiHost <- Try(IDN.toASCII(url.getHost, IDN.ALLOW_UNASSIGNED)).toOption
      port = Option.when(url.getPort >= 0)(url.getPort)
      if port.forall(_ <= MaximumPort) && (!endsInNumber(asciiHost) || isIpv4Address(asciiHost))
    yield UrlOrigin(asciiHost, port)

  private def isAsciiDigit(character: Char): Boolean = character >= '0' && character <= '9'

  private def endsInNumber(asciiHost: String): Boolean =
    val labels = asciiHost.split("\\.", -1).toList
    val lastLabel = (if labels.length > 1 && labels.last.isEmpty then labels.init else labels).last
    if lastLabel.startsWith("0x") || lastLabel.startsWith("0X") then
      lastLabel
        .drop(2)
        .forall(character => isAsciiDigit(character) || "abcdefABCDEF".contains(character))
    else lastLabel.nonEmpty && lastLabel.forall(isAsciiDigit)

  private def isIpv4Address(asciiHost: String): Boolean =
    val labels = asciiHost.split("\\.", -1).toList
    labels.length == 4 && labels.forall(label =>
      label.nonEmpty && label.length <= 3 && label.forall(isAsciiDigit) &&
        (label == "0" || label.head != '0') && label.toInt <= 255
    )
