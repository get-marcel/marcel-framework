package marcel.test

import io.circe.{Decoder, Json}
import io.circe.parser.decode

import java.nio.file.{Files, Path}

/** One floor response; a bodiless response has a null body. */
final case class FrameworkFloorPayload(
    operationId: String,
    name: String,
    status: Int,
    body: Json
) derives Decoder:
  def responseText: String = if body.isNull then "" else body.noSpaces

/** The committed responses of the oldest framework version HEAD must read. */
final case class FrameworkFloor(frameworkVersion: String, payloads: List[FrameworkFloorPayload])
    derives Decoder:
  def payloadsOf(operationId: String): List[FrameworkFloorPayload] =
    payloads.filter(_.operationId == operationId)

object FrameworkFloor:
  private val path = Path.of("contracts/floor/framework-app-served.json")

  lazy val committed: FrameworkFloor =
    decode[FrameworkFloor](Files.readString(path))
      .fold(error => throw new AssertionError(s"unreadable $path: $error"), identity)
