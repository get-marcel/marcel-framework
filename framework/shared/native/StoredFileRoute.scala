package marcel.native

import marcel.codec.*
import marcel.entity.StoredFileRef

private[marcel] object StoredFileRoute:
  val Mount: String = "__marcel/files"
  private val ContentSegment = "content/"

  val ServedPath: String = s"/$Mount/$ContentSegment"

  /** The app-relative URL that serves `file`. */
  def relativeUrl(file: StoredFileRef): String = contentUrl(Mount, StoredFileRef.keyOf(file))

  def contentUrl(mount: String, path: String): String =
    s"${mount.stripSuffix("/")}/$ContentSegment${PercentEncoding.encodePath(path)}"
