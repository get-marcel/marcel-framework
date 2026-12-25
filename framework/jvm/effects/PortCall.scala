package marcel.effects

import io.circe.Json
import marcel.server.SensitiveRedaction

import scala.util.Try

final case class PortCall(
    port: String,
    method: String,
    resultType: String,
    arguments: List[CallArgument]
):
  def argsJson: Json = Json.obj(arguments.map(argument => argument.name -> argument.display)*)

final case class CallArgument(name: String, display: Json):

  /** This argument with its display replaced by a keyed placeholder. */
  def redacted: CallArgument = CallArgument(name, SensitiveRedaction.redact(display))

/** Every constructor is total: a value that throws while rendering displays `<encoding-failed>`. */
object CallArgument:
  private val EncodingFailed = Json.fromString("<encoding-failed>")

  def encoded(name: String, encode: => Json): CallArgument =
    CallArgument(name, Try(encode).getOrElse(EncodingFailed))

  /** Displays `toString`, so a value whose `toString` redacts stays redacted. */
  def fromToString(name: String, value: Any): CallArgument =
    CallArgument(name, Try(Json.fromString(String.valueOf(value))).getOrElse(EncodingFailed))
