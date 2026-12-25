package marcel.write

import marcel.codec.*
import marcel.core.*

import java.time.Instant

import io.circe.{Decoder, DecodingFailure, Json}
import io.circe.derivation.{Configuration, ConfiguredDecoder}

private[marcel] final case class EntityTimestamps(
    createdAt: Option[Instant],
    updatedAt: Option[Instant]
)

private[marcel] object EntityTimestamps:
  import EpochMillis.given

  private given Configuration = Configuration.default.withTransformMemberNames {
    case "createdAt" => EntityRecord.CreatedAtField
    case "updatedAt" => EntityRecord.UpdatedAtField
    case fieldName => fieldName
  }
  private given Decoder[EntityTimestamps] = ConfiguredDecoder.derived

  def decode(instance: EntityInstance): Either[DecodingFailure, EntityTimestamps] =
    Decoder[EntityTimestamps].decodeJson(
      Json.obj(
        EntityRecord.CreatedAtField -> instance.getOrElse(EntityRecord.CreatedAtField, Json.Null),
        EntityRecord.UpdatedAtField -> instance.getOrElse(EntityRecord.UpdatedAtField, Json.Null)
      )
    )

  def decodeCreatedAtOrThrow(instance: EntityInstance, fieldName: String): Instant =
    Decoder[Option[Instant]]
      .decodeJson(instance.getOrElse(fieldName, Json.Null))
      .fold(
        error => throw IllegalStateException(s"invalid entity timestamp: ${error.getMessage}"),
        _.getOrElse(Instant.EPOCH)
      )

  def decodeOrThrow(instance: EntityInstance): EntityTimestamps =
    decode(instance) match
      case Right(timestamps) => timestamps
      case Left(error) =>
        throw IllegalStateException(s"invalid entity timestamps: ${error.getMessage}")
