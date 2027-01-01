package marcel.server

import marcel.sync.*

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

/** A served body with the revision that revalidates it, the SHA-256 of its UTF-8 bytes. */
private[marcel] final case class RevisedBody private (body: String, revision: ContentRevision):
  lazy val bytes: fs2.Chunk[Byte] = fs2.Chunk.array(body.getBytes(StandardCharsets.UTF_8))
  lazy val gzipped: fs2.Chunk[Byte] = ResponseCompression.gzip(bytes)

private[marcel] object RevisedBody:
  def of(body: String): RevisedBody =
    val digest =
      MessageDigest.getInstance("SHA-256").digest(body.getBytes(StandardCharsets.UTF_8))
    RevisedBody(body, ContentRevision.fromSha256(digest))
