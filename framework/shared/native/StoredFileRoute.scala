package marcel.native

import marcel.codec.*

private[marcel] object StoredFileRoute:
  val Mount: String = "__marcel/files"
  private val ContentSegment = "content/"

  val ServedPath: String = s"/$Mount/$ContentSegment"

  def contentUrl(mount: String, path: String): String =
    path
      .split("/", -1)
      .map(PercentEncoding.encode)
      .mkString(s"${mount.stripSuffix("/")}/$ContentSegment", "/", "")
