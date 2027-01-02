package marcel.server

import marcel.sync.*

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.zip.GZIPOutputStream
import scala.util.Using

/** A served body with the revision that revalidates it, the SHA-256 of its UTF-8 bytes. */
private[marcel] final case class RevisedBody private (body: String, revision: ContentRevision):
  /** The body as gzip, compressed on the first use. */
  lazy val gzipped: Array[Byte] =
    val compressed = ByteArrayOutputStream()
    Using.resource(GZIPOutputStream(compressed))(_.write(body.getBytes(StandardCharsets.UTF_8)))
    compressed.toByteArray

private[marcel] object RevisedBody:
  def of(body: String): RevisedBody =
    val digest =
      MessageDigest.getInstance("SHA-256").digest(body.getBytes(StandardCharsets.UTF_8))
    RevisedBody(body, ContentRevision.fromSha256(digest))
