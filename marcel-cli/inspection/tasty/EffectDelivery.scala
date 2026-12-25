package marcel.cli.inspection.tasty

import io.circe.{Codec, Decoder, DecodingFailure, Encoder, Json}

// Keep card delivery labels independent of framework enum names.
enum EffectDelivery:
  case ProviderIdempotent, AtMostOnce

object EffectDelivery:
  given Encoder[EffectDelivery] = Encoder.encodeString.contramap(_.toString)
  given Decoder[EffectDelivery] = Decoder.decodeString.emap(value =>
    EffectDelivery.values.find(_.toString == value).toRight(s"unknown effect delivery '$value'")
  )

enum EffectDeliveryDeclaration:
  case Captured(deliveryMode: EffectDelivery)

  case Materialized(deliveryMode: EffectDelivery)

  case Undeclared

object EffectDeliveryDeclaration:
  given Codec[EffectDeliveryDeclaration] = Codec.from(
    Decoder.instance { cursor =>
      cursor.get[String]("dataMode").flatMap {
        case "captured" =>
          cursor.get[EffectDelivery]("deliveryMode").map(EffectDeliveryDeclaration.Captured(_))
        case "materialized" =>
          cursor.get[EffectDelivery]("deliveryMode").map(EffectDeliveryDeclaration.Materialized(_))
        case "undeclared" => Right(EffectDeliveryDeclaration.Undeclared)
        case other =>
          Left(DecodingFailure(s"unknown effect data mode '$other'", cursor.history))
      }
    },
    Encoder.instance {
      case EffectDeliveryDeclaration.Captured(mode) =>
        Json.obj(
          "dataMode" -> Json.fromString("captured"),
          "deliveryMode" -> Encoder[EffectDelivery].apply(mode)
        )
      case EffectDeliveryDeclaration.Materialized(mode) =>
        Json.obj(
          "dataMode" -> Json.fromString("materialized"),
          "deliveryMode" -> Encoder[EffectDelivery].apply(mode)
        )
      case EffectDeliveryDeclaration.Undeclared =>
        Json.obj("dataMode" -> Json.fromString("undeclared"))
    }
  )
