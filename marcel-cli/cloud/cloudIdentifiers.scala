package marcel.cli.cloud

import io.circe.{Codec, Decoder, Encoder}

opaque type CloudAppId = String

object CloudAppId:
  def apply(text: String): CloudAppId = text
  extension (id: CloudAppId) def value: String = id
  given Decoder[CloudAppId] = Decoder.decodeString

/** The name a person gives an app, unique in Marcel Cloud. */
opaque type CloudAppSlug = String

object CloudAppSlug:
  def apply(text: String): CloudAppSlug = text
  extension (slug: CloudAppSlug) def value: String = slug
  given Codec[CloudAppSlug] = Codec.from(Decoder.decodeString, Encoder.encodeString)

/** Names a token without being its secret. */
opaque type CloudTokenId = String

object CloudTokenId:
  def apply(text: String): CloudTokenId = text
  extension (id: CloudTokenId) def value: String = id
  given Decoder[CloudTokenId] = Decoder.decodeString

opaque type DeploymentId = String

object DeploymentId:
  def apply(text: String): DeploymentId = text
  extension (id: DeploymentId) def value: String = id
  given Decoder[DeploymentId] = Decoder.decodeString
