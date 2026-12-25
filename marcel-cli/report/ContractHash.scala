package marcel.cli.report

import io.circe.{Codec, Decoder, Encoder}

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

/** The sha256 of the contract file exactly as it was read. */
opaque type ContractHash = String

object ContractHash:
  def of(raw: String): ContractHash =
    MessageDigest
      .getInstance("SHA-256")
      .digest(raw.getBytes(StandardCharsets.UTF_8))
      .map("%02x".format(_))
      .mkString

  extension (hash: ContractHash) def hex: String = hash

  given Codec[ContractHash] = Codec.from(Decoder.decodeString, Encoder.encodeString)
