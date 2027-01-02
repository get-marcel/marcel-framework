package marcel.sync

import marcel.codec.*
import marcel.codec.Codecs.given
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*

import marcel.transport.CommandRequest

import io.circe.{Decoder, Encoder}
import io.circe.derivation.{Configuration, ConfiguredDecoder}
import marcel.appaccess.AdmittedUsers

private[marcel] enum AuthorizedViewer[+A]:
  case Anonymous(context: A)
  case Admitted(user: User, context: A)

  def actor: Option[User] = this match
    case Anonymous(_) => None
    case Admitted(user, _) => Some(user)

  def authContext: A = this match
    case Anonymous(context) => context
    case Admitted(_, context) => context

  def pageViewer: Viewer = actor.fold[Viewer](Viewer.Anonymous)(Viewer.LoggedIn(_))

private[marcel] object AuthorizedViewer:
  given [A: Encoder]: Encoder.AsObject[AuthorizedViewer[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[AuthorizedViewer[A]] = Decoder.derived

  /** Resolve admission from the projection used to build the supplied context. */
  def resolve[A](
      subject: Option[RefTo[User]],
      db: TypedDb[Any],
      context: A
  ): AuthorizedViewer[A] =
    of(subject.flatMap(AdmittedUsers.find(_)(using db)), context)

  def of[A](admitted: Option[User], context: A): AuthorizedViewer[A] =
    admitted.fold[AuthorizedViewer[A]](Anonymous(context))(Admitted(_, context))

/** What a client holds and caches of one position, and what a command response replaces it with. */
private[marcel] final case class HeldSnapshot[+A](
    position: PublishedPosition,
    cursor: EventId,
    rows: RawDb,
    viewer: AuthorizedViewer[A],
    covers: CoverState
):
  def db: TypedDb[Any] = CommittedState(rows, cursor, None).db

/** `liveResults` holds the outcome of every live query the request watched, and `histories` every
  * record history the server answers for the request, at `position`.
  */
private[marcel] final case class AuthorizedSnapshot[+A](
    position: PublishedPosition,
    cursor: EventId,
    rows: RawDb,
    viewer: AuthorizedViewer[A],
    covers: CoverState,
    liveResults: LiveQueryResults,
    histories: List[RecordHistory],
    commandOutcomes: List[RecoveredCommand] = Nil
):
  def held: HeldSnapshot[A] = HeldSnapshot(position, cursor, rows, viewer, covers)

/** `liveResults` and `histories` hold only what was first answered or changed at `position`. */
private[marcel] final case class AuthorizedDelta[+A](
    basePosition: PublishedPosition,
    position: PublishedPosition,
    patch: DbPatch,
    viewer: AuthorizedViewer[A],
    supplements: CoverState,
    liveResults: LiveQueryResults,
    histories: List[RecordHistory]
)

/** A command response; the client ignores its delta's `liveResults` and `histories`. */
private[marcel] enum AuthorizedUpdate[+A]:
  case Snapshot(value: HeldSnapshot[A])
  case Delta(value: AuthorizedDelta[A])

private[marcel] enum CachedPrincipal derives MarcelCodec:
  case Anonymous
  case Admitted(userId: RefTo[User])

private[marcel] final case class CacheOffer(
    position: PublishedPosition,
    identity: SyncIdentity,
    schemaHash: SyncSchemaHash,
    principal: CachedPrincipal,
    covers: CoverState
) derives MarcelCodec

/** The coverage a command response is built for. */
private[marcel] final case class SyncCoverRequest(
    covers: Set[CoveringKey],
    cache: Option[CacheOffer] = None
) derives MarcelCodec

private[marcel] final case class SyncBootstrapRequest(
    covers: Set[CoveringKey],
    cache: Option[CacheOffer],
    watchedKeys: Set[LiveQueryKey],
    pendingCommandIds: Set[ClientReqId] = Set.empty
)

private[marcel] object SyncBootstrapRequest:
  private given Configuration = Configuration.default.withDefaults
  given Encoder.AsObject[SyncBootstrapRequest] = Encoder.AsObject.derived
  given Decoder[SyncBootstrapRequest] = ConfiguredDecoder.derived

  def apply(cover: SyncCoverRequest, watchedKeys: Set[LiveQueryKey]): SyncBootstrapRequest =
    SyncBootstrapRequest(cover.covers, cover.cache, watchedKeys)

private[marcel] final case class SyncCommandRequest(
    command: CommandRequest,
    bootstrap: SyncCoverRequest
) derives MarcelCodec

private[marcel] enum SyncBootstrap[+A]:
  case FullSnapshot(snapshot: AuthorizedSnapshot[A])
  case ReuseCache(
      position: PublishedPosition,
      cursor: EventId,
      viewer: AuthorizedViewer[A],
      covers: CoverState,
      ephemeral: RawDb,
      liveResults: LiveQueryResults,
      histories: List[RecordHistory],
      commandOutcomes: List[RecoveredCommand] = Nil
  )

private[marcel] enum Hydrated derives MarcelCodec:
  case Rows(key: CoveringKey.Slice, isExhausted: Boolean, rows: DbRows)
  case History(record: RecordHistory)

  def covering: CoveringKey = this match
    case Rows(key, _, _) => key
    case History(record) => record.key

private[marcel] final case class PositionedHydration(
    position: PublishedPosition,
    generation: Int,
    hydrated: Hydrated
) derives MarcelCodec

private[marcel] enum SyncClientFrame derives MarcelCodec:
  case Bootstrap(request: SyncBootstrapRequest)
  case Rebase(generation: Int, request: SyncBootstrapRequest)
  case Subscribe(generation: Int, covering: CoveringKey)
  case Watch(key: LiveQueryKey)
  case Unwatch(key: LiveQueryKey)
  case Ping
  case PresenceAnnounce(secret: String)
  case PresenceLeave

private[marcel] enum SyncServerFrame[+A]:
  case Bootstrap(result: SyncBootstrap[A])
  case Rebase(generation: Int, snapshot: AuthorizedSnapshot[A])
  case Update(update: AuthorizedDelta[A])
  case Hydration(value: PositionedHydration)
  case Pong
  case PresenceSnapshot(online: Set[String])
  case PresenceDelta(subject: String, connected: Boolean)
  case PresenceRejected

private[marcel] enum AwaitedEffectStatus:
  case Sent, Skipped, Failed, NeedsManualReconciliation, LocalCompletionFailed, Pending

private[marcel] object AwaitedEffectStatus:
  private def wireName(value: AwaitedEffectStatus): String = value match
    case AwaitedEffectStatus.Sent => "sent"
    case AwaitedEffectStatus.Skipped => "skipped"
    case AwaitedEffectStatus.Failed => "failed"
    case AwaitedEffectStatus.NeedsManualReconciliation => "needsManualReconciliation"
    case AwaitedEffectStatus.LocalCompletionFailed => "localCompletionFailed"
    case AwaitedEffectStatus.Pending => "pending"
  private val names = values.iterator.map(value => wireName(value) -> value).toMap
  given Encoder[AwaitedEffectStatus] = Encoder.encodeString.contramap(wireName)
  given Decoder[AwaitedEffectStatus] =
    Decoder.decodeString.emap(value => names.get(value).toRight("unknown awaited effect status"))

private[marcel] final case class AwaitedEffectReceipt(
    id: RefTo[TrackedEffect],
    effectType: String,
    status: AwaitedEffectStatus,
    error: Option[String]
) derives MarcelCodec

private[marcel] final case class CommandReceipt(
    clientReqId: ClientReqId,
    transaction: TxnId,
    patch: DbPatch,
    effects: List[AwaitedEffectReceipt],
    // The arguments whose stored value the sender knows once it reads this.
    compared: Option[ComparedArguments] = None
) derives MarcelCodec

private[marcel] enum RecoveredCommand derives MarcelCodec:
  case Confirmed(receipt: CommandReceipt, coverKeys: Set[CoveringKey.Slice])
  case Rejected(clientReqId: ClientReqId, errors: List[OperationError])
  case Unknown(clientReqId: ClientReqId)
  case Waiting(clientReqId: ClientReqId)

  def requestId: ClientReqId = this match
    case Confirmed(receipt, _) => receipt.clientReqId
    case Rejected(id, _) => id
    case Unknown(id) => id
    case Waiting(id) => id

private[marcel] final case class SyncCommandResponse[+A](
    update: AuthorizedUpdate[A],
    receipt: CommandReceipt
)

private[marcel] final case class SyncCacheRecordV2[+A](
    v: Int,
    identity: SyncIdentity,
    schemaHash: SyncSchemaHash,
    snapshot: HeldSnapshot[A],
    principal: CachedPrincipal
)

private[marcel] object SyncSchema:
  def hash(defs: Map[EntityName, EntityDef[?]]): SyncSchemaHash =
    SyncSchemaHash(SchemaHash.of(defs.valuesIterator.filterNot(_.system).toList))

private[marcel] object HeldSnapshot:
  given [A: Encoder]: Encoder.AsObject[HeldSnapshot[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[HeldSnapshot[A]] = Decoder.derived

private[marcel] object AuthorizedSnapshot:
  private given Configuration = Configuration.default.withDefaults
  given [A: Encoder]: Encoder.AsObject[AuthorizedSnapshot[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[AuthorizedSnapshot[A]] = ConfiguredDecoder.derived

private[marcel] object AuthorizedDelta:
  given [A: Encoder]: Encoder.AsObject[AuthorizedDelta[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[AuthorizedDelta[A]] = Decoder.derived

private[marcel] object AuthorizedUpdate:
  given [A: Encoder]: Encoder.AsObject[AuthorizedUpdate[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[AuthorizedUpdate[A]] = Decoder.derived

private[marcel] object SyncBootstrap:
  private given Configuration = Configuration.default.withDefaults
  given [A: Encoder]: Encoder.AsObject[SyncBootstrap[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[SyncBootstrap[A]] = ConfiguredDecoder.derived

private[marcel] object SyncServerFrame:
  given [A: Encoder]: Encoder.AsObject[SyncServerFrame[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[SyncServerFrame[A]] = Decoder.derived

private[marcel] object SyncCommandResponse:
  given [A: Encoder]: Encoder.AsObject[SyncCommandResponse[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[SyncCommandResponse[A]] = Decoder.derived

private[marcel] object SyncCacheRecordV2:
  given [A: Encoder]: Encoder.AsObject[SyncCacheRecordV2[A]] = Encoder.AsObject.derived
  given [A: Decoder]: Decoder[SyncCacheRecordV2[A]] = Decoder.derived
