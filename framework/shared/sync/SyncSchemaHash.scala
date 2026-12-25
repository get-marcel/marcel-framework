package marcel.sync

import io.circe.{Decoder, Encoder}

private[marcel] opaque type SyncSchemaHash = String

private[marcel] object SyncSchemaHash:
  def apply(value: String): SyncSchemaHash = value
  extension (hash: SyncSchemaHash) def value: String = hash
  given Encoder[SyncSchemaHash] = Encoder.encodeString
  given Decoder[SyncSchemaHash] = Decoder.decodeString
