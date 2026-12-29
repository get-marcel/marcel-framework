package marcel.runtime.db

import io.circe.{Decoder, Encoder}

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.HexFormat

/** The SHA-256, in hex, of what tells one `Subject` from another. */
private[marcel] opaque type Digest[Subject] = String

private[marcel] object Digest:
  /** Code that an app runs: a part of it, or its whole class path. */
  sealed trait Code

  /** The JVM and the [[BuildFingerprint.LibraryPackages]]. */
  sealed trait Libraries

  /** The columns and indexes of an entity's table. */
  sealed trait Shape

  def of[Subject](parts: String*): Digest[Subject] =
    fedBy(digest =>
      parts.foreach { part =>
        val bytes = part.getBytes(UTF_8)
        digest.update(s"${bytes.length}\u0000".getBytes(UTF_8))
        digest.update(bytes)
      }
    )

  def fedBy[Subject](feed: MessageDigest => Unit): Digest[Subject] =
    val digest = MessageDigest.getInstance("SHA-256")
    feed(digest)
    HexFormat.of.formatHex(digest.digest())

  extension [Subject](digest: Digest[Subject]) def text: String = digest

  given [Subject] => Encoder[Digest[Subject]] = Encoder.encodeString
  given [Subject] => Decoder[Digest[Subject]] = Decoder.decodeString
