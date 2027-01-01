package marcel.transport

import io.circe.derivation.{Configuration, ConfiguredCodec}
import io.circe.{Codec, Decoder, DecodingFailure, Encoder, HCursor, Json}
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.codec.Codecs.given

// No `signature`: an older page, a script, or a command that has none.
private[marcel] final case class CommandRequest(
    args: Json,
    causation: Option[String] = None,
    clientReqId: String,
    signature: Option[ArgsSignature] = None,
    // None when the command came from no form.
    seen: Option[SeenForm] = None
) derives MarcelCodec

private[marcel] final case class QueryRequest(args: Json = Json.obj()) derives MarcelCodec
private[marcel] final case class QueryResponse[A](result: A)
private[marcel] object QueryResponse:
  given [A: Decoder]: Decoder[QueryResponse[A]] =
    Decoder.derived
  given [A: Encoder]: Encoder.AsObject[QueryResponse[A]] =
    Encoder.AsObject.derived
private[marcel] final case class CommandPatchResponse(patch: DbPatch) derives MarcelCodec
private[marcel] final case class OperationRejectedResponse(
    errors: List[OperationError],
    isOutdatedPage: Boolean = false
)
private[marcel] object OperationRejectedResponse:
  private given Configuration = Configuration.default.withDefaults
  given Codec.AsObject[OperationRejectedResponse] = ConfiguredCodec.derived
private[marcel] final case class AuthMeResponse[A](user: User, authContext: A)
private[marcel] object AuthMeResponse:
  given [A: Decoder]: Decoder[AuthMeResponse[A]] =
    Decoder.derived
  given [A: Encoder]: Encoder.AsObject[AuthMeResponse[A]] =
    Encoder.AsObject.derived
private[marcel] enum DbSyncResponse:
  case Snapshot(db: RawDb, cursor: EventId)
  case Delta(patch: DbPatch)

object DbSyncResponse:
  private final case class SnapshotWire(db: RawDb, cursor: EventId) derives MarcelCodec
  private final case class SnapshotEncodingWire(
      db: RawDb,
      cursor: EventId,
      isSnapshot: true
  ) derives MarcelCodec
  private final case class DeltaWire(patch: DbPatch, isSnapshot: false) derives MarcelCodec

  private val snapshotDecoder: Decoder[DbSyncResponse] =
    Decoder[SnapshotWire].map(response => DbSyncResponse.Snapshot(response.db, response.cursor))
  private val deltaDecoder: Decoder[DbSyncResponse] =
    Decoder[DeltaWire].map(response => DbSyncResponse.Delta(response.patch))

  given Decoder[DbSyncResponse] = Decoder.instance { cursor =>
    cursor.keys.map(_.toSet).getOrElse(Set.empty).contains("isSnapshot") match
      case false => snapshotDecoder(cursor)
      case true =>
        cursor.get[Boolean]("isSnapshot").flatMap {
          case true => snapshotDecoder(cursor)
          case false => deltaDecoder(cursor)
        }
  }

  given Encoder[DbSyncResponse] = Encoder.instance {
    case DbSyncResponse.Snapshot(db, cursor) =>
      SnapshotEncodingWire(db, cursor, isSnapshot = true).asJson
    case DbSyncResponse.Delta(patch) =>
      DeltaWire(patch, isSnapshot = false).asJson
  }

  given Encoder[DbSyncResponse.Snapshot] = Encoder[DbSyncResponse].contramap(identity)
  given Encoder[DbSyncResponse.Delta] = Encoder[DbSyncResponse].contramap(identity)

private[marcel] final case class ClientErrorReport(
    message: String,
    stack: Option[String],
    url: Option[String]
) derives MarcelCodec

private[marcel] enum ClientWebSocketFrame:
  case Ping
  case Subscribe(key: CoveringKey)
  case PresenceAnnounce(secret: String)
  case PresenceLeave

object ClientWebSocketFrame:
  private final case class PingWire(ping: true) derives MarcelCodec
  private final case class SubscribeWire(subscribe: CoveringKey) derives MarcelCodec
  private final case class PresenceAnnounceWire(presence: String) derives MarcelCodec
  private final case class PresenceLeaveWire(presenceLeave: true) derives MarcelCodec

  given Decoder[ClientWebSocketFrame] = Decoder.instance { cursor =>
    cursor
      .as[PingWire]
      .map(_ => ClientWebSocketFrame.Ping)
      .orElse(
        cursor
          .as[SubscribeWire]
          .map(response => ClientWebSocketFrame.Subscribe(response.subscribe))
      )
      .orElse(
        cursor
          .as[PresenceAnnounceWire]
          .map(response => ClientWebSocketFrame.PresenceAnnounce(response.presence))
      )
      .orElse(
        cursor
          .as[PresenceLeaveWire]
          .map(_ => ClientWebSocketFrame.PresenceLeave)
      )
  }

  given Encoder[ClientWebSocketFrame] = Encoder.instance {
    case ClientWebSocketFrame.Ping => PingWire(ping = true).asJson
    case ClientWebSocketFrame.Subscribe(key) => SubscribeWire(key).asJson
    case ClientWebSocketFrame.PresenceAnnounce(secret) => PresenceAnnounceWire(secret).asJson
    case ClientWebSocketFrame.PresenceLeave => PresenceLeaveWire(presenceLeave = true).asJson
  }

  given Encoder[ClientWebSocketFrame.Subscribe] =
    Encoder[ClientWebSocketFrame].contramap(identity)
  given Encoder[ClientWebSocketFrame.PresenceAnnounce] =
    Encoder[ClientWebSocketFrame].contramap(identity)

private[marcel] final case class HydrationFrame(
    covering: CoveringKey,
    exhausted: Boolean,
    upserts: DbRows
) derives MarcelCodec
private[marcel] final case class PresenceSnapshotFrame(online: Set[String]) derives MarcelCodec
private[marcel] final case class PresenceDeltaFrame(subject: String, connected: Boolean)
    derives MarcelCodec
private[marcel] final case class PresenceRejectedFrame(rejected: Boolean) derives MarcelCodec

private[marcel] enum ServerWebSocketFrame:
  case Pong
  case CommitPatch(patch: DbPatch)
  case Hydration(frame: HydrationFrame)
  case PresenceSnapshot(frame: PresenceSnapshotFrame)
  case PresenceDelta(frame: PresenceDeltaFrame)
  case PresenceRejected

object ServerWebSocketFrame:
  private final case class PongWire(pong: true) derives MarcelCodec
  private final case class CommitPatchWire(patch: DbPatch) derives MarcelCodec
  private final case class HydrationWire(hydration: HydrationFrame) derives MarcelCodec
  private final case class PresenceRejectedWire(presence: PresenceRejectedFrame) derives MarcelCodec
  private final case class PresenceSnapshotWire(presence: PresenceSnapshotFrame) derives MarcelCodec
  private final case class PresenceDeltaWire(presence: PresenceDeltaFrame) derives MarcelCodec

  given Decoder[ServerWebSocketFrame] = Decoder.instance { cursor =>
    val keys = cursor.keys.map(_.toSet).getOrElse(Set.empty)
    if keys.contains("pong") then cursor.as[PongWire].map(_ => ServerWebSocketFrame.Pong)
    else if keys.contains("presence") then decodePresence(cursor)
    else if keys.contains("hydration") then
      cursor
        .as[HydrationWire]
        .map(response => ServerWebSocketFrame.Hydration(response.hydration))
    else if keys.contains("patch") then
      cursor
        .as[CommitPatchWire]
        .map(response => ServerWebSocketFrame.CommitPatch(response.patch))
    else Left(DecodingFailure("unrecognized server frame", cursor.history))
  }

  private def decodePresence(cursor: HCursor): Decoder.Result[ServerWebSocketFrame] =
    val keys = cursor.downField("presence").keys.map(_.toSet).getOrElse(Set.empty)
    if keys.contains("rejected") then
      cursor.as[PresenceRejectedWire].map(_ => ServerWebSocketFrame.PresenceRejected)
    else if keys.contains("online") then
      cursor
        .as[PresenceSnapshotWire]
        .map(response => ServerWebSocketFrame.PresenceSnapshot(response.presence))
    else
      cursor
        .as[PresenceDeltaWire]
        .map(response => ServerWebSocketFrame.PresenceDelta(response.presence))

  given Encoder[ServerWebSocketFrame] = Encoder.instance {
    case ServerWebSocketFrame.Pong => PongWire(pong = true).asJson
    case ServerWebSocketFrame.CommitPatch(patch) => CommitPatchWire(patch).asJson
    case ServerWebSocketFrame.Hydration(frame) =>
      HydrationWire(frame).asJson
    case ServerWebSocketFrame.PresenceSnapshot(frame) =>
      PresenceSnapshotWire(frame).asJson
    case ServerWebSocketFrame.PresenceDelta(frame) =>
      PresenceDeltaWire(frame).asJson
    case ServerWebSocketFrame.PresenceRejected =>
      PresenceRejectedWire(PresenceRejectedFrame(rejected = true)).asJson
  }

  given Encoder[ServerWebSocketFrame.CommitPatch] =
    Encoder[ServerWebSocketFrame].contramap(identity)
  given Encoder[ServerWebSocketFrame.Hydration] =
    Encoder[ServerWebSocketFrame].contramap(identity)
  given Encoder[ServerWebSocketFrame.PresenceSnapshot] =
    Encoder[ServerWebSocketFrame].contramap(identity)
  given Encoder[ServerWebSocketFrame.PresenceDelta] =
    Encoder[ServerWebSocketFrame].contramap(identity)
