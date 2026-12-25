package marcel.platform

import marcel.codec.*
import org.scalajs.dom.URL

import scala.util.Try

private[marcel] object PlatformUrlOriginParser extends UrlOriginParser:
  def parse(origin: String): Option[UrlOrigin] =
    Try(new URL(origin)).toOption.map(url => UrlOrigin(url.hostname, url.port.toIntOption))
