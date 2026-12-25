package marcel.entity

import marcel.core.*
import marcel.forms.*

import marcel.platform.*
import io.circe.{Decoder, Encoder}

/** A file in the app's file storage, encoded as its storage key: a normalized relative path such as
  * `marcel-uploads/<uuid>/photo.png`. Decodes only such a key: `/`-separated non-empty segments,
  * none `.` or `..`, with no `\` or NUL.
  */
opaque type StoredFileRef = String

object StoredFileRef extends StoredFileRefPlatform:
  private[marcel] def fromKey(key: String): Either[String, StoredFileRef] =
    val isNormalizedRelativePath =
      !key.exists(char => char == '\\' || char == '\u0000') &&
        key.split("/", -1).forall(segment => segment.nonEmpty && segment != "." && segment != "..")
    Either.cond(isNormalizedRelativePath, key, s"not a normalized relative file key: '$key'")

  private[marcel] def keyOf(file: StoredFileRef): String = file

  given Encoder[StoredFileRef] = Encoder.encodeString
  given Decoder[StoredFileRef] = Decoder.decodeString.emap(fromKey)

  given MarcelPrimitive[StoredFileRef] with
    def fieldDef(required: Boolean): FieldDef = FieldDef.File(required)
    def constraints: List[FieldConstraint] = Nil
