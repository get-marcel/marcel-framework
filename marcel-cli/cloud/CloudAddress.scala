package marcel.cli.cloud

import java.net.{URI, URISyntaxException}
import java.util.Locale

/** Where Marcel Cloud answers, as an origin without a trailing slash. */
opaque type CloudAddress = String

object CloudAddress:
  private val LocalHosts = Set("localhost", "127.0.0.1")
  private val DefaultPorts = Map("https" -> 443, "http" -> 80)
  private val NoPort = -1

  /** The Marcel Cloud that the makers of Marcel run. */
  val Default: CloudAddress = "https://marcel-cloud.fly.dev"

  /** Accepts plain `http` only on this machine, because every request carries a token. Two
    * spellings of one origin give equal addresses.
    */
  def parse(text: String): Option[CloudAddress] =
    try
      val uri = URI(text.trim.stripSuffix("/"))
      for
        scheme <- Option(uri.getScheme).map(_.toLowerCase(Locale.ROOT))
        host <- Option(uri.getHost).map(_.toLowerCase(Locale.ROOT))
        if scheme == "https" || (scheme == "http" && LocalHosts.contains(host))
        if isOrigin(uri)
        port <- portSuffix(scheme, uri.getPort)
      yield s"$scheme://$host$port"
    catch case _: URISyntaxException => None

  private def isOrigin(uri: URI): Boolean =
    uri.getRawPath.isEmpty && uri.getRawQuery == null && uri.getRawFragment == null &&
      uri.getRawUserInfo == null

  private def portSuffix(scheme: String, port: Int): Option[String] =
    if port == NoPort || DefaultPorts.get(scheme).contains(port) then Some("")
    else Option.when(port >= 1 && port <= 65535)(s":$port")

  extension (address: CloudAddress)
    def value: String = address
    def resolve(path: String): URI = URI.create(address + path)
