package marcel.codec

import io.circe.{Decoder, Encoder}

/** Names the fields and types a command's arguments had when this side was compiled. Two sides
  * built from the same command hold equal signatures.
  */
private[marcel] opaque type ArgsSignature = String

private[marcel] object ArgsSignature:
  def apply(fingerprint: String): ArgsSignature = fingerprint

  given Encoder[ArgsSignature] = Encoder.encodeString
  given Decoder[ArgsSignature] = Decoder.decodeString
