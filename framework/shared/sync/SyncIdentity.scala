package marcel.sync

import io.circe.{Decoder, Encoder}

private[marcel] opaque type SyncIdentity = String

private[marcel] object SyncIdentity:
  def apply(value: String): SyncIdentity = value
  extension (identity: SyncIdentity) def value: String = identity
  given Encoder[SyncIdentity] = Encoder.encodeString
  given Decoder[SyncIdentity] = Decoder.decodeString

  def of(storedIdentity: Option[String]): SyncIdentity =
    storedIdentity
      .filter(_.nonEmpty)
      .fold("anon")(value =>
        scala.util.hashing.MurmurHash3.stringHash(value).toHexString + ":" +
          scala.util.hashing.MurmurHash3.stringHash(value.reverse).toHexString
      )
