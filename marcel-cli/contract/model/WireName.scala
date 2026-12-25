package marcel.cli.contract.model

import io.circe.{Codec, Decoder, Encoder}
import marcel.cli.naming.*

/** The operation subset of `UseCase.Type`, the same `type` on the wire. */
enum OperationKind extends KebabWireName:
  case Command, ExternalQuery, LiveQuery

  def useCaseType: UseCase.Type = this match
    case Command => UseCase.Type.Command
    case ExternalQuery => UseCase.Type.ExternalQuery
    case LiveQuery => UseCase.Type.LiveQuery

object OperationKind extends KebabWireNameCodecs[OperationKind]

// Preserve whether a spec name was derived or explicitly declared.
enum WireNameOrigin extends KebabWireName:
  case Derived

  case Declared

object WireNameOrigin extends KebabWireNameCodecs[WireNameOrigin]

enum SpecWireName:
  case Known(value: String, origin: WireNameOrigin)

  // Do not guess a derived name when a dynamic override is present.
  case Uninspectable(specRef: String)

object SpecWireName:
  given Codec[SpecWireName] = Codec.from(
    Decoder.instance { cursor =>
      for
        kind <- cursor.get[String]("kind")
        value <- kind match
          case "known" =>
            for
              name <- cursor.get[String]("value")
              origin <- cursor.get[WireNameOrigin]("origin")
            yield Known(name, origin)
          case "uninspectable" => cursor.get[String]("specRef").map(Uninspectable(_))
          case other =>
            Left(io.circe.DecodingFailure(s"unknown wire name '$other'", cursor.history))
      yield value
    },
    Encoder.instance {
      case Known(value, origin) =>
        io.circe.Json.obj(
          "kind" -> io.circe.Json.fromString("known"),
          "value" -> io.circe.Json.fromString(value),
          "origin" -> Encoder[WireNameOrigin].apply(origin)
        )
      case Uninspectable(specRef) =>
        io.circe.Json.obj(
          "kind" -> io.circe.Json.fromString("uninspectable"),
          "specRef" -> io.circe.Json.fromString(specRef)
        )
    }
  )

object WireName:

  // Match the runtime rule: remove one trailing '$' from a module-class name.
  def ofSpecObject(simpleObjectName: String): String =
    if simpleObjectName.endsWith("$") then simpleObjectName.dropRight(1) else simpleObjectName

  def of(simpleObjectName: String, declared: Option[SpecNameDeclaration]): SpecWireName =
    declared match
      case None => SpecWireName.Known(ofSpecObject(simpleObjectName), WireNameOrigin.Derived)
      case Some(SpecNameDeclaration.Literal(_, value)) =>
        SpecWireName.Known(value, WireNameOrigin.Declared)
      case Some(SpecNameDeclaration.Uninspectable(specRef)) => SpecWireName.Uninspectable(specRef)

enum SpecNameDeclaration:
  def specRef: String

  case Literal(override val specRef: String, value: String)

  case Uninspectable(override val specRef: String)
