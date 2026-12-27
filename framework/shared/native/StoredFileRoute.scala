package marcel.native

import marcel.codec.*

private[marcel] object StoredFileRoute:
  val Mount: String = "__marcel/files"
  private val ContentSegment = "content/"

  val ServedPath: String = s"/$Mount/$ContentSegment"

  def contentUrl(mount: String, path: String): String =
    s"${mount.stripSuffix("/")}/$ContentSegment${PercentEncoding.encodePath(path)}"
