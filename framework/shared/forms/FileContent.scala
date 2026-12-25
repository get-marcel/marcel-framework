package marcel.forms

import marcel.codec.*
import marcel.core.*
import marcel.schema.*

import io.circe.{Codec, Decoder, Encoder}
import java.util.Base64
import marcel.i18n.Locale
import scala.util.Try

/** Known readable file data for a JSON command. Bytes compare by value; this is not a stored path.
  * A file with no bytes is present content. Only the codec represents its bytes as base64.
  */
final case class FileContent(fileName: String, mediaType: Option[String], bytes: Vector[Byte])
    derives MarcelCodec

object FileContent:
  private given Codec[Vector[Byte]] = Codec.from(
    Decoder.decodeString.emap(raw =>
      Try(Base64.getDecoder.decode(raw).toVector).toEither.left.map(_ =>
        "Invalid base64 file bytes"
      )
    ),
    Encoder.encodeString.contramap(bytes => Base64.getEncoder.encodeToString(bytes.toArray))
  )

  private[marcel] def jsonText(value: FileContent): String =
    summon[Encoder[FileContent]].apply(value).noSpaces

  given FormField[FileContent] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.Json(required)
    def constraints: List[FieldConstraint] = Nil
    def draft(value: FileContent, _locale: Locale): FieldDraft = FieldDraft.Text(jsonText(value))
