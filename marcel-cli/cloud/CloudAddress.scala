package marcel.cli.cloud

import java.net.{URI, URISyntaxException}

/** Where Marcel Cloud answers, as an origin without a trailing slash. */
opaque type CloudAddress = String

object CloudAddress:
  private val LocalHosts = Set("localhost", "127.0.0.1")

  /** Accepts plain `http` only on this machine, because every request carries a token. */
  def parse(text: String): Option[CloudAddress] =
    try
      val uri = URI(text.trim.stripSuffix("/"))
      val isSafe = uri.getScheme == "https" ||
        (uri.getScheme == "http" && LocalHosts.contains(uri.getHost))
      Option.when(
        isSafe && uri.getHost != null && uri.getRawPath.isEmpty && uri.getRawQuery == null &&
          uri.getRawFragment == null && uri.getRawUserInfo == null
      )(uri.toString)
    catch case _: URISyntaxException => None

  extension (address: CloudAddress)
    def value: String = address
    def resolve(path: String): URI = URI.create(address + path)
