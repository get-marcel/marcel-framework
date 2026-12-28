package marcel.cli.cloud

import io.circe.Encoder

import java.io.{IOException, OutputStream}
import java.nio.file.{Files, Path}
import java.security.{DigestInputStream, MessageDigest}
import java.util.HexFormat
import scala.util.Using

/** A built app in one archive, described so that Marcel Cloud can tell a damaged upload. */
final case class AppBundle(file: Path, description: BundleDescription)

final case class BundleDescription(bytes: Long, sha256: String) derives Encoder

object AppBundle:
  def read(file: Path): Either[CloudFailure, AppBundle] =
    val digest = MessageDigest.getInstance("SHA-256")
    try
      val bytes = Using.resource(DigestInputStream(Files.newInputStream(file), digest)) {
        _.transferTo(OutputStream.nullOutputStream())
      }
      val sha256 = HexFormat.of().formatHex(digest.digest())
      Right(AppBundle(file, BundleDescription(bytes, sha256)))
    catch case error: IOException => Left(CloudFailure.UnreadableBundle(file, error.toString))
