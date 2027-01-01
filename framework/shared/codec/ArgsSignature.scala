package marcel.codec

import io.circe.{Decoder, Encoder}

// The fields and types of a command's arguments when this side was compiled.
private[marcel] opaque type ArgsSignature = String

private[marcel] object ArgsSignature:
  def apply(fingerprint: String): ArgsSignature = fingerprint

  given Encoder[ArgsSignature] = Encoder.encodeString
  given Decoder[ArgsSignature] = Decoder.decodeString
