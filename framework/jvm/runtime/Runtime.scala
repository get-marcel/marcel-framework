package marcel.runtime

import cats.data.NonEmptyList
import cats.effect.std.{AtomicCell, Dispatcher, Mutex, Semaphore}
import cats.effect.{Deferred, IO, Ref as CatsRef, Resource}
import cats.syntax.all.*
import com.github.f4b6a3.uuid.UuidCreator
import fs2.Stream
import fs2.concurrent.Topic
import io.circe.{DecodingFailure, Encoder, Json, JsonObject}
import io.circe.syntax.*
import marcel.appaccess.{AccessIdentity, AdmittedUsers, AppAccessBoot, BuilderBootstrap}
import marcel.effects.{
  Clock,
  CommandInvocation,
  EffectHandlerRegistry,
  EffectTraceLine,
  EffectTraceLog,
  EffectTraceRecord,
  EffectTraceTailLimit,
  FileStorageBackend,
  FrozenClock,
  ReadEffect,
  JournalEvaluation
}
import marcel.async.*
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.contracts.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.events.EventHandler
import marcel.evolution.*
import marcel.handlers.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.db.{EntityTableRepo, EntityTables, StoredEntities}
import marcel.runtime.files.{StoredFileSweep, StoredFileUploads}
import marcel.runtime.store.{
  AcquireOutcome,
  AwsS3Ops,
  BucketLocation,
  CandidateEventStore,
  CommitOutcome,
  DatabaseFile,
  DatabaseLock,
  EventStore,
  EventStoreLog,
  LoggedPastRows,
  Head,
  Lease,
  LeaseBody,
  LeaseWrite,
  LogAnchor,
  LoggedEvents,
  MachineAddress,
  RetryDeadline,
  RuntimeWritePoison,
  S3EventLog,
  S3EventLogConfig,
  S3EventLogShipper,
  S3Failure,
  ShipQueue,
  ShipStop,
  ShipStoppedException,
  Shipper
}
import marcel.schema.*
import marcel.server.*
import marcel.sync.*
import marcel.transport.SeenForm
import marcel.webhooks.*
import marcel.write.*
import marcel.runtime.files.StoredFileUploads.LockedRound

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.concurrent.duration.*

/** Runtime over an effect type `F[_]` and the app's two ports registry types:
  *   - `CPorts` — command-handler effects, threaded into every `CommandHandler.handle`.
  *   - `EPorts` — async-effect-handler effects, threaded into every `EffectHandler.handle`.
  *
  * Split mirrors `RuntimeOptions[CPorts, EPorts]`. Apps without async-only ports use the same type
  * for both (typically `Unit`). The split exists to make calling async-only ports (e.g.
  * `EmailSender`) a compile error from inside a command handler.
  *
  * External code that doesn't call `invoke` (e.g., `server.scala` only uses
  * `invokeByName`/`state`/etc.) can hold a `Runtime[IO, ?, ?]`.
  */

/** Replace every sensitive key's value in a command `argsMap` with its keyed placeholder
  * (`SensitiveRedaction.redact(key, v)`, an HMAC-derived `<redacted:xxxx>` — deterministic per
  * (app, value), discriminating, non-reversible). The single gate for keeping secret-typed args
  * (`PresenceSecret`, app-defined sensitive values) out of the durable log: this map feeds
  * `Event.CommandInvoked.args`, `Event.CommandRejected.args`, AND the retry-dedup comparison
  * `ev.args == argsMap` — redacting here keeps both sides of that comparison consistent, so a retry
  * with the same real args still hits the cache while a same-`clientReqId` retry with a DIFFERENT
  * secret still trips `CLIENT_REQ_ID_CONFLICT`. The key stays visible (audit: "a secret was
  * provided"); only its value is replaced. `Json.Null` (an explicit `None`) is left as-is — there
  * is no value to protect. Empty `fields.names` (the overwhelmingly common case) returns the map
  * untouched — no allocation, no guard. The handler already holds the REAL args, so redaction never
  * affects behavior.
  *
  * Fail-closed guard: redaction matches keys by field NAME, so a codec that renames keys on the
  * wire (`apiToken` → `api_token`) would silently defeat it. When the spec HAS sensitive fields and
  * the encoded map contains any key outside the declared field-name set, this returns `Left` and
  * the runtime rejects the command WITHOUT persisting anything. Absent keys never trip it (an
  * `Option` field encoded as absent, or `encodeAsMap`'s null-filtering, is legitimate) — only
  * UNKNOWN keys do.
  */
private[marcel] def redactSensitiveArgs(
    name: CommandName,
    argsMap: Map[String, Json],
    fields: SensitiveArgFields[?],
    key: Array[Byte]
): Either[OperationError, Map[String, Json]] =
  if fields.names.isEmpty then Right(argsMap)
  else
    val unknown = argsMap.keySet.diff(fields.declared)
    if unknown.nonEmpty then
      Left(
        OperationError.defect(
          DefectCode.SensitiveArgsCodecMismatch,
          s"Command '${name.value}' has secret-typed args, but its encoding produced keys " +
            s"outside the declared arg fields (${unknown.toList.sorted.mkString(", ")}) — a " +
            "renaming codec defeats redaction, so the command is rejected before anything is " +
            "persisted. Encode sensitive command args under their Scala field names."
        )
      )
    else
      Right(argsMap.map { case (k, v) =>
        if fields.names.contains(k) && !v.isNull then (k, SensitiveRedaction.redact(key, v))
        else (k, v)
      })

private[marcel] final case class PreparedAppend[+B](
    prepared: B,
    outcome: Either[CommandRejectedError, Commit]
)

// All builders in a batch share the writer's time and transaction.
private[marcel] final case class InternalBatch[+B](
    builders: List[EventEnvelope => Event],
    drafts: List[EventDraft],
    prepared: B
)

trait Runtime[F[_], AuthContext, CPorts, EPorts]:
  def name: Option[String]
  private[marcel] def fileStorage: Option[FileStorageBackend]
  private[marcel] def declaredEffectMode(effectType: String): Option[EffectDeliveryMode]

  /** Records a person's resolution of a parked effect. Raises `StopDrainingException` while a stop
    * drain holds job work, and `QuiescedException` once the runtime stopped.
    */
  private[marcel] def resolveParkedEffect(
      effectId: RefTo[TrackedEffect],
      resolution: EffectReconciliationResolution,
      explanation: String,
      resolvedBy: RefTo[User]
  ): F[Either[OperatorResolution.Refusal, OperatorResolution.Resolved]]

  /** Reads the clock that stamps this runtime's events. */
  private[marcel] def currentTransactionTime: F[Instant]

  /** Bounded, deduplicated, process-local incident feed; never part of the event log. */
  lazy val incidents: IncidentRing = new IncidentRing()
  def append(draft: EventDraft, causation: Option[CausationId] = None): F[Event]
  def appendBatch(drafts: List[EventDraft], causation: Option[CausationId] = None): F[List[Event]]

  /** Register the dispatch targets owned by an explicitly constructed JobWorker. Runtime.create
    * installs the app registry up front; this hook keeps manually assembled workers (including
    * deterministic workers with a test clock) subject to the same append-time totality gate.
    */
  private[marcel] def registerWorkerHandlers(
      handlers: Map[String, marcel.jobs.JobHandler[?, EPorts, ?]]
  ): Unit = ()

  /** Whether the live worker registry can dispatch `jobType`. Framework admin retries use this
    * before cloning a historical terminal job through the internal event path.
    */
  private[marcel] def hasLiveJobHandler(jobType: String): Boolean = false

  /** Framework-internal append path for events that DON'T flow from `EventDraft` — currently the
    * effect-worker lifecycle events (`EffectAttempted`, `EffectAttemptSucceeded`,
    * `EffectAttemptFailed`, `EffectDispatchFailed`, `EffectLocalCompletionRejected`). Apps never
    * call this; commands and migrations use the `EventDraft` surface.
    *
    * Each builder receives a freshly-minted `EventEnvelope` (one shared `txn`, distinct event ids)
    * and returns the concrete `Event`. The runtime validates, projects, persists, and publishes
    * inside the writer lock, identically to `appendBatch`.
    */
  def appendInternal(
      builders: List[EventEnvelope => Event],
      principal: JobPrincipal
  ): F[List[Event]]
  def appendInternalWithDrafts(
      builders: List[EventEnvelope => Event],
      drafts: List[EventDraft],
      principal: JobPrincipal,
      causation: Option[CausationId] = None
  ): F[List[Event]]
  private[marcel] def validateAsyncActor(principal: JobPrincipal): F[Either[String, Unit]]

  // prepare holds the writer lock; it must not append through this runtime.
  private[marcel] def appendInternalBatchWhen[A, B](
      prepare: TypedDb[Any] => F[Either[A, InternalBatch[B]]],
      principal: JobPrincipal,
      causation: Option[CausationId]
  ): F[Either[A, PreparedAppend[B]]]

  /** Conditional internal append for an external request that creates new work. Unlike worker
    * lifecycle writes, this path participates in stop-drain admission before evaluating the
    * writer-locked condition.
    */
  private[marcel] def appendInternalWithDraftsWhenAdmitted(
      condition: TypedDb[Any] => F[Boolean],
      builders: List[EventEnvelope => Event],
      drafts: List[EventDraft],
      principal: JobPrincipal,
      causation: Option[CausationId] = None
  ): F[Option[Commit]]

  // Prepare runs under the writer lock after admission and must not append.
  private[marcel] def appendInternalBatchWhenAdmitted[A, B](
      prepare: TypedDb[Any] => F[Either[A, InternalBatch[B]]],
      principal: JobPrincipal,
      causation: Option[CausationId]
  ): F[Either[A, PreparedAppend[B]]]

  /** Retries matching `clientReqId`, command name, and arguments recheck access for the current
    * actor against the current published state before returning a saved outcome. Access can refuse
    * a retry even when the original committed, including when its write changed an access
    * condition.
    */
  def invoke[S, A](
      handler: CommandHandler[S, AuthContext, CPorts, A, ?],
      args: A,
      actor: Option[RefTo[User]] = None,
      causation: Option[CausationId] = None,
      clientReqId: ClientReqId
  ): F[List[Event]]

  /** Invoke a registered command from JSON arguments under the retry contract of [[invoke]]. */
  def invokeByName(
      name: CommandName,
      argsJson: Json,
      actor: Option[RefTo[User]] = None,
      causation: Option[CausationId] = None,
      clientReqId: ClientReqId
  ): F[List[Event]]

  /** Return the whole commit under the retry contract of [[invoke]]. */
  def invokeByNameCommit(
      name: CommandName,
      argsJson: Json,
      actor: Option[RefTo[User]] = None,
      causation: Option[CausationId] = None,
      clientReqId: ClientReqId,
      sender: ArgsSender = ArgsSender.Program,
      seen: SeenForm = SeenForm.none
  ): F[Commit]

  /** Invoke a read-only query by wire name. Resolves the [[ServerQueryHandler]], reads a consistent
    * state snapshot (no lock), hydrates the actor, runs `prove → validate args → run` on a thread
    * that may block, and returns the encoded result. `Right(json)` is the result; `Left(errors)` is
    * a validation/authorization rejection. Raises [[UnknownQueryError]] when no query is registered
    * under `name`. Never appends events.
    */
  def invokeQueryByName(
      name: QueryName,
      argsJson: Json,
      actor: Option[RefTo[User]] = None
  ): F[Either[List[OperationError], Json]]

  /** Decides whether `subject` may read the live query `key` names. Synchronous and free of
    * effects: a denial, an unknown key and a throw are returned as data.
    */
  private[marcel] def admitLiveQuery(
      key: LiveQueryKey,
      subject: Option[RefTo[User]],
      db: TypedDb[Any]
  ): Either[LiveQueryFault, AdmittedLiveQuery]

  /** Admits `subject` to the live query and runs it, both against `db`. */
  private[marcel] final def runLiveQuery(
      key: LiveQueryKey,
      subject: Option[RefTo[User]],
      db: TypedDb[Any]
  ): Either[LiveQueryFault, Json] =
    admitLiveQuery(key, subject, db).flatMap(_.resultFrom(db))

  /** Records a query that threw as a runtime incident and a log line. */
  private[marcel] def recordQueryThrow(name: QueryName, error: Throwable): F[Unit]

  /** Records a history the server could not answer as a runtime incident and a log line. */
  private[marcel] def recordHistoryFailure(
      key: CoveringKey.History,
      failure: HistoryAnswerFailure
  ): F[Unit]

  /** The registry replay folds the log with. */
  private[marcel] def migrations: MigrationRegistry

  def isSystemCommand(name: CommandName): Boolean

  private[marcel] def commandByName(name: CommandName): Option[CommandSpec[?, ?, ?, ?]]

  /** The registered inbound webhook under `name`, if any. The `POST /webhooks/<name>` route uses
    * this for the 404 check and the effects-free members (`verify`, `dedupeKey`,
    * `accepted`/`rejected` mapping); the handler body itself runs through [[invokeWebhook]] so the
    * effects type never leaves the runtime.
    */
  def webhookByName(name: WebhookName): Option[WebhookHandler[?, ?]]

  /** Run a verified inbound delivery through the command write path as an external-system origin
    * (no actor; immediate row-level rules off, system entities and scope grants still sealed).
    * Async descendants carry the webhook's bounded `asyncWriteScope`. The commit records
    * `CommandInvoked("__webhook.<name>", {body}, ...)`, so `clientReqId` dedupe is durable — a
    * provider redelivery replays the original commit. Handler `Left` persists a rejection and
    * raises [[CommandRejectedError]] (permanent — the route maps it to the handler's `rejected`
    * response); a handler THROW propagates as-is with nothing persisted (transient — the route
    * answers 5xx and the provider's retry re-runs the handler). Raises [[UnknownWebhookError]] when
    * no webhook is registered under `name`.
    */
  def invokeWebhook(
      name: WebhookName,
      request: WebhookRequest,
      clientReqId: ClientReqId
  ): F[List[Event]]

  /** True after [[quiesce]]: the writer released its S3 lease and rejects writes (`POST
    * /__marcel/commands` 503s) while it keeps serving reads. Always false when the S3 durability
    * flip is off.
    */
  def isQuiesced: F[Boolean]

  /** Quiesce this writer for a reload handoff: [[isQuiesced]] turns true and new writes are
    * refused, reads continue, and once queued writes settle it tries to release the S3 lease. A
    * cancel that arrives once writes close waits for it to finish. Idempotent.
    */
  def quiesce: F[Unit]

  /** The inverse of [[quiesce]], for when a reload's replacement FAILED to boot and this
    * still-alive old process should go back to full read/write service: re-acquire the S3 lease
    * (bounded — the dead replacement usually never released the lease it briefly held, so this
    * legitimately waits out that lease's TTL, but never spins forever), re-claim HEAD under the new
    * epoch, and un-flip [[isQuiesced]] so writes flow again. Returns whether writes are accepted
    * afterwards: `false` means writes stay refused (reads only) — the lease/HEAD could not be
    * re-taken within the bound, or the canonical tail ADVANCED past this runtime (the failed
    * replacement committed its boot state before dying; resuming this writer would fork the log),
    * or it was never promoted. `true` immediately when it is the unquiesced writer (idempotent) or
    * when the S3 durability flip is off (only the flag to un-flip). Only safe to call once the
    * failed replacement is confirmed dead — two live writers racing the lease is the exact wedge
    * quiesce exists to prevent.
    */
  def unquiesce: F[Boolean]

  /** Like [[unquiesce]], but does not wait for a lease that is held. */
  private[marcel] def takeBack: F[WriterResumption]

  /** Holds new jobs back; true once the running ones end within `waitFor`. */
  private[marcel] def pauseJobs(waitFor: FiniteDuration): Resource[F, Boolean]

  /** The app's S3 lease, while a process holds it. */
  private[marcel] def liveLease: F[Option[LeaseBody]]

  /** Make this runtime the app's writer: write its boot state to the canonical log, admit writes,
    * reconcile app access, and start jobs, crons and effect delivery. Writes stay refused until it
    * succeeds and after every [[PromotionFailure]]. Repeating it after success writes nothing.
    * [[Runtime.create]] calls it under [[Promotion.AtBoot]] only.
    */
  def promote: F[Either[PromotionFailure, Unit]]

  def promotionStatus: F[PromotionStatus]

  /** Atomically stop admitting job claims, wait boundedly for process-local lanes, and return the
    * durable wake state the external supervisor must park before automatic page-out.
    */
  private[marcel] def drainJobsForStop(
      waitFor: FiniteDuration,
      holdFor: FiniteDuration,
      imminentHorizon: FiniteDuration
  ): F[marcel.jobs.JobScheduling.DrainForStopResult]

  private[marcel] def resetJobDrainAfterWake: F[Boolean]

  /** The rows of `currentDb`. */
  private[marcel] def state: F[RawDb]

  /** The writer's rows, whose newest commits S3 may still refuse. `None` when this runtime may not
    * write.
    */
  private[marcel] def writerRowsIfWritable: F[Option[RawDb]]

  private[marcel] def uploadsInFlight: StoredFileUploads.InFlight

  private[marcel] def fileFields: StoredFileUploads.FileFields

  /** The latest published state. In production, a durable commit enters it only once S3 holds it.
    * It also has `@ephemeral` rows, which never reach S3, and the events boot wrote, which S3 holds
    * only after promotion. A command's own commit is in it once the command returns. Read it
    * through the app schema with `runtime.currentDb.map(_.as[Schema])`.
    */
  def currentDb: F[TypedDb[Any]]

  /** `currentDb` once the commits already on their way to S3 are published. Raises when one of them
    * fails or this runtime may not write.
    */
  private[marcel] def settledDb: F[TypedDb[Any]]

  /** For specs: the writer's state, whose newest commits S3 may still refuse. */
  private[marcel] def writerDb: F[TypedDb[Any]]

  /** State and cursor of the latest ordered publication, including live-only rows. */
  def snapshot: F[(RawDb, EventId)]
  private[marcel] def publishedState: F[PublishedState]

  private[marcel] def commandRecovery(
      ids: Set[ClientReqId],
      actor: RefTo[User],
      cutoff: PublishedState
  ): F[Map[ClientReqId, CommandRecoveryDecision]]
  private[marcel] def subscribePublished(
      maxQueued: Int = 32
  ): Resource[F, Stream[F, PublishedCommit]]

  /** Framework-internal active-only job projection used to rebuild the worker's disposable ready
    * index after a commit-subscription failure. It advances only after durability, alongside the
    * commit topic, and never retains terminal history.
    */
  private[marcel] def activeJobsSnapshot: F[(Map[RefTo[TrackedJob], TrackedJob], EventId, Long)]

  /** Completes with the first irreversible durability/ship failure that permanently closes writes
    * for this runtime instance. AppRunner uses it as a process-lifetime signal.
    */
  private[marcel] def awaitFatalWriteFailure: F[Throwable]

  /** The projected state AS OF event `at` (inclusive): folds every event up to and including `at`
    * through the same `Projection.projectAll` the live path and boot replay use — so schema
    * evolution (lazy migration) is applied identically. Powers the admin "as-of" / point-in-time
    * view. Reads the whole prefix from the store, so it is O(log size); fine at current scale, a
    * snapshot/index is the optimization when logs grow.
    */
  def stateAt(at: EventId): F[RawDb]
  def viewState(lens: Lens): F[RawDb]
  def subscribe(maxQueued: Int = 32): Resource[F, Stream[F, Commit]]

  /** Events strictly after `cursor`, read back from the store. `None` when the cursor is unknown to
    * this store (client of a recreated app, or the empty boot cursor) — callers must fall back to a
    * full snapshot. Indexed range query on the SQLite event store; the `since == cursor` fast path
    * in the route still answers the common nothing-missed reconnect without touching it.
    */
  def eventsSince(cursor: EventId): F[Option[List[Event]]]

  /** The events `EntityHistory.of` needs to fold `ref`'s history as of `cursor`, a db's cursor that
    * may be ahead of the durable one. See [[EventStore.readRecordHistory]].
    */
  private[marcel] def recordHistoryEvents[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      cursor: EventId
  ): F[List[Event]]

  /** Durable event history through the last cursor confirmed by the configured authority. Used by
    * the authenticated operator API; callers must never expose it through an app-user route.
    */
  private[marcel] def durableEventPage(
      query: Runtime.OperatorEventLogQuery
  ): F[Runtime.OperatorEventLogResponse]

  private[marcel] def operatorStats: F[Runtime.OperatorStatsResponse]

  private[marcel] def operatorEffectTraces(limit: EffectTraceTailLimit): F[List[EffectTraceLine]]

  private[marcel] def operatorEntityRows(
      appDefs: Map[EntityName, EntityDef[?]],
      entity: EntityName,
      at: Option[EventId],
      query: OperatorEntityRowsQuery
  ): F[Option[OperatorEntityRowsResponse]]

  /** Framework-internal: pure projection of `events` over `before` with this runtime's entity defs
    * and migration registry. The server's awaited-effects path uses it to build an ISOLATED
    * after-state from the command's events plus the awaited effects' events only — so the response
    * patch cannot carry row changes from unrelated concurrent commits (those reach the client
    * through the websocket's cursor-guarded path).
    */
  private[marcel] def project(before: RawDb, events: List[Event]): RawDb

object Runtime:

  enum OperatorEventFilter:
    case Tail(beforeSeq: Option[Long])
    case Transaction(txn: String)
    case EntityInstance(entity: String, ref: String)
    case NoMatches

  final case class OperatorEventLogQuery(limit: Int, filter: OperatorEventFilter)

  object OperatorEventLogQuery:
    def from(
        limit: Option[Int],
        beforeSeq: Option[Long],
        txn: Option[String],
        entity: Option[String],
        ref: Option[String]
    ): OperatorEventLogQuery =
      val filter = txn match
        case Some(value) => OperatorEventFilter.Transaction(value)
        case None if entity.nonEmpty && ref.nonEmpty =>
          OperatorEventFilter.EntityInstance(entity.get, ref.get)
        case None if entity.nonEmpty => OperatorEventFilter.NoMatches
        case None => OperatorEventFilter.Tail(beforeSeq)
      val maximum = filter match
        case _: OperatorEventFilter.Tail => 500
        case _ => 5000
      val default = filter match
        case _: OperatorEventFilter.Tail => 100
        case _ => 2000
      OperatorEventLogQuery(limit.filter(_ > 0).getOrElse(default).min(maximum), filter)

  final case class OperatorEventRow(seq: Long, event: Event)
  object OperatorEventRow:
    given io.circe.Encoder[OperatorEventRow] = io.circe.Encoder.instance { row =>
      import marcel.codec.Codecs.given
      row.event.asJson.mapObject(_.add("seq", Json.fromLong(row.seq)))
    }

  final case class OperatorEventLogResponse(
      events: List[OperatorEventRow],
      nextCursor: Option[Long]
  ) derives Encoder.AsObject

  final case class OperatorStatsResponse(eventCount: Long, dbBytes: Long) derives Encoder.AsObject

  /** Raised by the durable-write path (`withAdmission`) once the runtime is quiesced for a reload
    * handoff. `POST /__marcel/commands` maps it to 503 (retryable), so the client retries against
    * the promoted process once traffic moves to it.
    */
  case object QuiescedException
      extends RuntimeException("app is quiesced for a reload handoff — writes are paused")

  /** Raised by every durable write before [[Runtime.promote]] succeeds. */
  case object AwaitingPromotionException
      extends RuntimeException("app awaits promotion — writes are refused")

  /** Temporary automatic-stop admission fence. New writes receive a retryable 503 while existing
    * writes and job lanes drain; timeout/abort/hold expiry reopens them.
    */
  case object StopDrainingException
      extends RuntimeException("app is preparing to stop — retry the write shortly")

  final case class WritePoisonedException(firstFailure: Throwable)
      extends RuntimeException(
        s"runtime writes are permanently disabled after an uncertain durability failure: ${firstFailure.getMessage}",
        firstFailure
      )

  private[marcel] enum ActorUsability:
    case Missing, Inactive, NotAdmitted, Usable

  /** One authorization-adjacent definition of whether a preserved actor can still own work. */
  private[marcel] def actorUsability(actorRef: RefTo[User], db: TypedDb[Any]): ActorUsability =
    given TypedDb[Any] = db
    Users.find(actorRef) match
      case None => ActorUsability.Missing
      case Some(actor) if !actor.isActive => ActorUsability.Inactive
      case Some(actor) if !AdmittedUsers.isAdmitted(actor.id) =>
        ActorUsability.NotAdmitted
      case Some(_) => ActorUsability.Usable

  private[marcel] val MaxOptimisticRounds: Int = 3

  /** Pure async-principal admission check against the supplied authoritative projection. Both the
    * worker's optimistic precheck and its writer-locked claim fence use this exact definition.
    */
  private[marcel] def asyncActorValidation(
      principal: JobPrincipal,
      db: TypedDb[Any]
  ): Either[String, Unit] =
    principal match
      case JobPrincipal.Actor(Some(actorRef)) =>
        actorUsability(actorRef, db) match
          case ActorUsability.Missing =>
            Left(s"ASYNC_ACTOR_DELETED: async actor '${actorRef.value}' no longer exists")
          case ActorUsability.Inactive =>
            Left(s"ASYNC_ACTOR_INACTIVE: async actor '${actorRef.value}' is inactive")
          case ActorUsability.NotAdmitted =>
            Left(
              s"ASYNC_ACTOR_NOT_ADMITTED: async actor '${actorRef.value}' is not an Active member"
            )
          case ActorUsability.Usable => Right(())
      case _: JobPrincipal.Actor | _: JobPrincipal.System => Right(())

  /** `SystemEntities.defs` plus the JVM-only credential rows; the shared list cannot name
    * `UserCredential`, so the runtime is where the full system set is assembled.
    */
  val systemEntities: List[EntityDef[?]] = SystemEntities.defs :+ MarcelEntity.of[UserCredential]

  private def transactionNow(clock: Clock): IO[Instant] =
    given ReadEffect = ReadEffect.grant
    IO.blocking(EpochMillis.storable(clock.now_!()))

  private[marcel] final case class S3LeaseState(
      s3log: S3EventLog,
      appId: String,
      // Valid only during boot: unquiesce raises the epoch, so read it from head.
      bootEpoch: Long,
      head: CatsRef[IO, Head],
      shipper: S3EventLogShipper,
      // This runtime's lease identity + the TTL/renew knobs it acquired under, kept so `unquiesce`
      // can re-acquire as the same holder with the same timings.
      holder: String,
      cfg: S3EventLogConfig,
      machine: Option[MachineAddress]
  )

  private def s3HolderId(appId: String): String =
    s"$appId@pid${ProcessHandle.current().pid()}"

  /** Acquire the per-app lease, waiting out a live holder's TTL (a crashed holder's lease expires;
    * a graceful stop releases it early). `>>` (by-name) keeps the spin stack-safe.
    */
  private def acquireLeaseLoop(
      appName: Option[String],
      s3log: S3EventLog,
      appId: String,
      holder: String,
      cfg: S3EventLogConfig,
      machine: Option[MachineAddress],
      standby: Option[StandbyDatabase]
  ): IO[Lease] =
    val acquireAgain = IO.defer(
      acquireLeaseLoop(appName, s3log, appId, holder, cfg, machine, standby)
    )
    IO.realTime.map(_.toMillis).flatMap { now =>
      acquireLeaseOrRaise(s3log, appId, holder, now, cfg, machine).flatMap {
        case AcquireOutcome.Acquired(l) => IO.pure(l)
        case AcquireOutcome.Held(held) =>
          val waitWithoutPreparing = MarcelLog.line(
            appName,
            "standby: another process holds the lease; waiting without preparing"
          ) *> IO.realTime
            .map(_.toMillis)
            .flatMap(t => IO.sleep((math.max(held.expEpochMs - t, 0L) + 50L).millis))
          standby.fold(waitWithoutPreparing)(_.prepareWhileLeaseHeld *> IO.sleep(50.millis)) >>
            acquireAgain
        case AcquireOutcome.Contended => IO.sleep(50.millis) >> acquireAgain
      }
    }

  private def acquireLeaseOrRaise(
      s3log: S3EventLog,
      appId: String,
      holder: String,
      nowMs: Long,
      cfg: S3EventLogConfig,
      machine: Option[MachineAddress]
  ): IO[AcquireOutcome] =
    s3log
      .acquireLease(appId, holder, nowMs, cfg.ttlMs, machine)
      .flatMap(S3Failure.orRaise(s"acquiring the S3 lease of $appId"))

  // A killed replacement holds its lease until the TTL.
  private def acquireLeaseBounded(
      s3log: S3EventLog,
      appId: String,
      holder: String,
      cfg: S3EventLogConfig,
      machine: Option[MachineAddress],
      deadline: FiniteDuration
  ): IO[Option[Lease]] =
    IO.monotonic.flatMap { t0 =>
      def remaining: IO[FiniteDuration] = IO.monotonic.map(t => deadline - (t - t0))
      def sleepCapped(wanted: FiniteDuration): IO[Unit] =
        remaining.flatMap(rem => IO.sleep(wanted.min(rem)))
      def go: IO[Option[Lease]] =
        IO.realTime.map(_.toMillis).flatMap { now =>
          acquireLeaseOrRaise(s3log, appId, holder, now, cfg, machine).flatMap {
            case AcquireOutcome.Acquired(l) => IO.pure(Some(l))
            case AcquireOutcome.Held(held) =>
              remaining.flatMap { rem =>
                if rem <= Duration.Zero then IO.pure(None)
                else sleepCapped((math.max(held.expEpochMs - now, 0L) + 50L).millis) >> go
              }
            case AcquireOutcome.Contended =>
              remaining.flatMap { rem =>
                if rem <= Duration.Zero then IO.pure(None)
                else sleepCapped(50.millis) >> go
              }
          }
        }
      go
    }

  // Safety rests on each ship's HEAD version check, not on renewal.
  private def renewLeaseLoop(
      appName: Option[String],
      s3log: S3EventLog,
      appId: String,
      cfg: S3EventLogConfig,
      shouldRenew: IO[Boolean],
      currentLease: AtomicCell[IO, Option[Lease]]
  ): IO[Unit] =
    def renew(lease: Lease): IO[Option[Lease]] =
      IO.realTime
        .map(_.toMillis)
        .flatMap(now => s3log.renewLease(appId, lease, now, cfg.ttlMs))
        .flatMap {
          case LeaseWrite.Written(renewed) => IO.pure(Some(renewed))
          case LeaseWrite.StillHeld(stored, failure) =>
            MarcelLog
              .line(
                appName,
                s"runtime: lease renewal for $appId answered $failure; LEASE is still ours"
              )
              .as(Some(stored))
          case LeaseWrite.Lost(failure, stored) =>
            MarcelLog
              .line(
                appName,
                s"runtime: LEASE LOST for $appId — renewal answered $failure and LEASE now holds " +
                  s"${stored.fold("nothing")(l => s"${l.holder} at epoch ${l.epoch}")}"
              )
              .as(None)
          case LeaseWrite.Unsettled(failure, readFailure) =>
            MarcelLog
              .line(
                appName,
                s"runtime: lease renewal for $appId failed ($failure; LEASE read: $readFailure)"
              )
              .as(Some(lease))
        }
    val tick: IO[Unit] = shouldRenew.ifM(currentLease.evalUpdate(_.flatTraverse(renew)), IO.unit)
    val tickSafely = tick.handleErrorWith(error =>
      MarcelLog.line(appName, s"runtime: lease renewal for $appId raised ${error.getMessage}")
    )
    (IO.sleep(cfg.renewMs.millis) >> tickSafely).foreverM

  /** The app's log in S3, and the settings of the lease to write it. */
  private final case class CanonicalLog(
      s3log: S3EventLog,
      appId: String,
      cfg: S3EventLogConfig,
      machine: Option[MachineAddress]
  )

  private def canonicalLogOf(opts: RuntimeOptions[?, ?, ?]): IO[Option[CanonicalLog]] =
    opts.s3EventLog.traverse(s3log =>
      IO.fromOption(opts.appId.map(_.trim).filter(_.nonEmpty))(
        new IllegalStateException(
          "MARCEL_S3_EVENT_LOG_BUCKET is set but no MARCEL_APP_ID — the per-app S3 event " +
            "log cannot be namespaced without an app id"
        )
      ).map(
        CanonicalLog(s3log, _, opts.s3LeaseConfig.getOrElse(S3EventLogConfig()), opts.machine)
      )
    )

  private def requireStronglyConsistentBucket(
      appName: Option[String],
      s3log: S3EventLog
  ): IO[Unit] =
    s3log.bucketLocation.flatMap {
      case Right(BucketLocation.StronglyConsistent) => IO.unit
      case Right(BucketLocation.EventuallyConsistentAcrossRegions(location)) =>
        IO.raiseError(
          new IllegalStateException(
            s"MARCEL_S3_EVENT_LOG_BUCKET names a bucket with the location $location, where a " +
              "machine in another region can read an old log and lose confirmed events. Stop " +
              "every machine of the app, give the bucket a single region with npx " +
              "@tigrisdata/cli buckets set-locations BUCKET --locations REGION, and start the " +
              "app in the region where it ran last"
          )
        )
      case Left(failure) =>
        MarcelLog.line(
          appName,
          "boot: starting without the check of the S3 bucket's location, because it is unknown " +
            s"($failure). If it is a Global or dual-region Tigris bucket, the app can lose " +
            "confirmed events"
        )
    }

  private def acquireS3Lease(
      appName: Option[String],
      canonicalLog: Option[CanonicalLog],
      standby: Option[StandbyDatabase],
      currentLease: AtomicCell[IO, Option[Lease]],
      shouldRenewLease: IO[Boolean],
      promoted: Deferred[IO, Unit]
  ): Resource[IO, Option[S3LeaseState]] =
    canonicalLog match
      case None => Resource.pure(None)
      case Some(CanonicalLog(s3log, appId, cfg, machine)) =>
        val holder = s3HolderId(appId)
        for
          // Renewal or reacquisition can rotate the lease ETag.
          lease <- Resource.make(
            acquireLeaseLoop(appName, s3log, appId, holder, cfg, machine, standby)
          )(l => currentLease.get.flatMap(cur => s3log.releaseLease(appId, cur.getOrElse(l))))
          head0 <- Resource.eval(
            s3log
              .claimHead(appId, lease.epoch)
              .flatMap(S3Failure.orRaise(s"claimHead of $appId under epoch ${lease.epoch}"))
          )
          headRef <- Resource.eval(CatsRef.of[IO, Head](head0))
          _ <- Resource.eval(currentLease.set(Some(lease)))
          _ <- Resource.eval(
            MarcelLog.line(
              appName,
              s"boot: S3 event log ON — acquired epoch ${lease.epoch} for $appId " +
                s"(TTL ${cfg.ttlMs}ms, renew ${cfg.renewMs}ms)"
            )
          )
          _ <- renewLeaseLoop(
            appName,
            s3log,
            appId,
            cfg,
            shouldRenewLease,
            currentLease
          ).background
        yield Some(
          S3LeaseState(
            s3log,
            appId,
            lease.epoch,
            headRef,
            new S3EventLogShipper(
              appId,
              headRef,
              promoted.tryGet.map(
                _.fold(cfg.shipRetry.cappedAt(PromotionShipBudget))(_ => cfg.shipRetry)
              ),
              s3log,
              cfg.headCapacity
            ),
            holder,
            cfg,
            machine
          )
        )

  private def keepCompacting(
      appName: Option[String],
      state: S3LeaseState,
      isWriter: IO[Boolean]
  ): IO[Nothing] =
    val schedule = state.cfg.compaction
    def look(compactedSeq: Option[Long]): IO[Option[Long]] =
      (isWriter, state.head.get.map(_.lastSeq)).flatMapN { (isWriterNow, lastSeq) =>
        val isDue = compactedSeq.forall(lastSeq - _ >= schedule.everyEvents)
        if isWriterNow && isDue then
          compactOnce(appName, state, isWriter).map(Option.when(_)(lastSeq))
        else IO.pure(compactedSeq)
      }
    Option.empty[Long].iterateForeverM(look(_) <* IO.sleep(schedule.checkEvery))

  /** Whether the pass ended. A failure is logged, since it must not stop the app. */
  private def compactOnce(
      appName: Option[String],
      state: S3LeaseState,
      isWriter: IO[Boolean]
  ): IO[Boolean] =
    val writerEpoch =
      (isWriter, state.head.get).mapN((isWriterNow, head) => Option.when(isWriterNow)(head.epoch))
    state.s3log
      .compact(state.appId, writerEpoch)
      .evalMap(o =>
        MarcelLog.line(
          appName,
          s"compaction: repacked ${o.segmentsCompacted} segments (seq ${o.firstSeq}..${o.lastSeq}) " +
            s"into ${o.mergedKey}"
        )
      )
      .compile
      .drain
      .productR(isWriter)
      .handleErrorWith(e =>
        MarcelLog
          .line(appName, s"compaction: stopped after error (non-fatal): ${e.getMessage}")
          .as(false)
      )

  private def shipBootDelta(
      appName: Option[String],
      store: EventStore,
      st: S3LeaseState,
      replayedCursor: EventId,
      replayedCount: Long
  ): IO[Either[PromotionFailure, Unit]] =
    bootWrites(replayedCursor, store).attempt.flatMap {
      case Left(error) => IO.pure(Left(PromotionFailure.NotWritten(error)))
      case Right(Nil) => IO.pure(Right(()))
      case Right(first :: rest) =>
        val delta = LoggedEvents(replayedCount + 1L, NonEmptyList(first, rest))
        def stopped(outcome: CommitOutcome.NotCommitted | CommitOutcome.Unknown) =
          ShipStoppedException(st.appId, delta.firstSeq, delta.lastSeq, outcome)
        MarcelLog.line(
          appName,
          s"boot: shipping ${delta.events.size} boot-writer events to S3 under epoch " +
            s"${st.bootEpoch} (seq ${delta.firstSeq}..${delta.lastSeq})"
        ) *> st.shipper.commit(delta).flatMap {
          case CommitOutcome.Committed(_) => IO.pure(Right(()))
          case outOfTime @ CommitOutcome.Unknown(ShipStop.OutOfTime(_, _)) =>
            headCovering(st, delta.lastSeq).flatMap {
              case Some(covering) => st.head.set(covering).as(Right(()))
              case None => IO.pure(Left(PromotionFailure.OutcomeUnknown(stopped(outOfTime))))
            }
          case unknown: CommitOutcome.Unknown =>
            IO.pure(Left(PromotionFailure.OutcomeUnknown(stopped(unknown))))
          case notCommitted: CommitOutcome.NotCommitted =>
            IO.pure(Left(PromotionFailure.NotWritten(stopped(notCommitted))))
        }
    }

  // A repeated promotion may find HEAD already covering its delta.
  private def headCovering(st: S3LeaseState, lastSeq: Long): IO[Option[Head]] =
    IO.monotonic
      .flatMap(now =>
        st.s3log.until(RetryDeadline(now + AwsS3Ops.BaseAttemptTimeout)).readHead(st.appId)
      )
      .attempt
      .map(
        _.toOption
          .flatMap(_.toOption.flatten)
          .filter(found => found.epoch == st.bootEpoch && found.lastSeq == lastSeq)
      )

  // The supervisor's promote request times out after 60 s.
  private val PromotionShipBudget = 15.seconds
  private val MaxEventsReplayedOnClose = 10_000L

  private final case class CommandCatalog[AuthContext, CPorts](
      handlers: Map[CommandName, CommandHandler[?, AuthContext, CPorts, ?, ?]],
      errors: List[String]
  )

  private final case class QueryCatalog[AuthContext, CPorts](
      handlers: Map[QueryName, ServerQueryHandler[?, AuthContext, CPorts, ?, ?, ?]],
      duplicateNames: List[QueryName]
  )

  private final case class WebhookCatalog[CPorts](
      handlers: Map[WebhookName, WebhookHandler[?, CPorts]],
      duplicateNames: List[WebhookName],
      invalidNames: List[WebhookName]
  )

  private final case class WorkCatalog[EPorts](
      effectHandlers: EffectHandlerRegistry[EPorts],
      eventHandlerKeysByType: Map[String, List[String]],
      allEventHandlers: Map[String, marcel.events.EventHandler[?, EPorts, ?]],
      jobHandlers: Map[String, marcel.jobs.JobHandler[?, EPorts, ?]],
      duplicateEventHandlerKeys: List[String],
      registryErrors: List[String]
  )

  /** The projection's entity set: the framework's own, plus the app's, with a system NAME always
    * resolving to the framework's definition — an app that declares an entity called `user` does
    * not get to reshape the system one. The one place that precedence is decided; every consumer
    * (replay verification, the migration verifier, the HTTP routes' visibility defs, the
    * simulator's wire) goes through here rather than re-deriving it and disagreeing.
    */
  private[marcel] def mergedRuntimeEntities(entities: List[EntityDef[?]]): List[EntityDef[?]] =
    SystemEntities.merged(systemEntities, entities)

  private[marcel] def shadowedSystemEntityNames(
      appEntities: List[EntityDef[?]]
  ): List[EntityName] =
    SystemEntities.shadowingNames(systemEntities, appEntities)

  private def shadowedSystemEntityReport(shadowedNames: List[EntityName]): String =
    shadowedNames
      .map(name =>
        s"  - entity '${name.value}' shadows a framework system entity with a different " +
          "definition; rename the app entity"
      )
      .mkString("\n")

  /** [[mergedRuntimeEntities]] keyed by name — the shape every lookup wants. */
  private[marcel] def entityDefsByName(
      entities: List[EntityDef[?]]
  ): Map[EntityName, EntityDef[?]] =
    mergedRuntimeEntities(entities).map(entity => entity.name -> entity).toMap

  private def commandCatalog[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): CommandCatalog[AuthContext, CPorts] =
    val systemHandlers: List[CommandHandler[?, AuthContext, CPorts, ?, ?]] =
      marcel.auth.SystemHandlers.forApp(
        opts.passwordResetSettings,
        opts.appAccessSettings,
        opts.authConfig.resolvedLoginMethods.contains(marcel.auth.LoginMethod.EmailPassword)
      )
    val systemHandlerNames = systemHandlers.map(_.name).toSet
    val shadowedSystemNames = opts.handlers.map(_.name).distinct.filter(systemHandlerNames.contains)
    val duplicateAppHandlerNames = opts.handlers
      .groupBy(_.name)
      .collect { case (name, handlers) if handlers.sizeIs > 1 => name }
      .toList
      .sortBy(_.value)
    val appSuppliedSystemHandlers =
      opts.handlers.filter(_.system).map(_.name).distinct.sortBy(_.value)
    val errors = shadowedSystemNames.map(name =>
      s"handler '${name.value}' collides with a framework system handler (reserved names: " +
        s"${systemHandlerNames.map(_.value).toList.sorted.mkString(", ")}); rename the app command"
    ) ++ duplicateAppHandlerNames.map(name =>
      s"handler '${name.value}' is registered more than once in RuntimeOptions.handlers; " +
        "command names must be unique"
    ) ++ appSuppliedSystemHandlers.map(name =>
      s"handler '${name.value}' declares system = true but was registered through " +
        "RuntimeOptions.handlers; system handlers are framework-internal (they write system " +
        "entities and bypass row-level write rules) and cannot be app-registered. Remove the " +
        "override — if the command needs to skip row rules deliberately, use " +
        "CommandSpec.overridesWritePolicy instead"
    )
    CommandCatalog(
      (systemHandlers ++ opts.handlers).map(handler => handler.name -> handler).toMap,
      errors
    )

  private def queryCatalog[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): QueryCatalog[AuthContext, CPorts] =
    val duplicateNames = opts.queries
      .groupBy(_.name)
      .collect { case (name, handlers) if handlers.sizeIs > 1 => name }
      .toList
      .sortBy(_.value)
    QueryCatalog(opts.queries.map(handler => handler.name -> handler).toMap, duplicateNames)

  private def webhookCatalog[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): WebhookCatalog[CPorts] =
    val duplicateNames = opts.webhooks
      .groupBy(_.name)
      .collect { case (name, handlers) if handlers.sizeIs > 1 => name }
      .toList
      .sortBy(_.value)
    val invalidNames =
      opts.webhooks.map(_.name).filterNot(_.value.matches("[a-z0-9][a-z0-9_-]*"))
    WebhookCatalog(
      opts.webhooks.map(handler => handler.name -> handler).toMap,
      duplicateNames,
      invalidNames
    )

  /** The only place a `JobWorker` is constructed, so a field this runtime must pass reaches the
    * started worker and the hand-driven ones alike.
    */
  private def jobWorker[AuthContext, CPorts, EPorts](
      runtime: Runtime[IO, AuthContext, CPorts, EPorts],
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      handlers: Map[String, marcel.jobs.JobHandler[?, EPorts, ?]],
      workerId: String,
      clock: IO[Instant],
      drainGate: marcel.jobs.JobDrainGate
  ): marcel.jobs.JobWorker[EPorts] =
    new marcel.jobs.JobWorker[EPorts](
      runtime = runtime,
      handlers = handlers,
      ports = opts.effectOperationGuard.guard(opts.ports),
      workerId = workerId,
      leaseMs = opts.jobLeaseDuration.toMillis,
      parallelism = opts.jobWorkerParallelism,
      clock = clock,
      drainGate = drainGate
    )

  /** The two workers a hand-driving embedder ticks (the scenario simulator): one over every job
    * type, one over the effect carrier alone. Their drain gate is the worker's own default open one
    * — a hand-driven worker has no process lifecycle to drain.
    */
  private[marcel] final case class HandDrivenWorkers[EPorts](
      everyJob: marcel.jobs.JobWorker[EPorts],
      effectsOnly: marcel.jobs.JobWorker[EPorts]
  )

  private[marcel] def handDrivenWorkers[AuthContext, CPorts, EPorts](
      runtime: Runtime[IO, AuthContext, CPorts, EPorts],
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      clock: IO[Instant]
  ): HandDrivenWorkers[EPorts] =
    val jobHandlers = workCatalog(opts).jobHandlers
    def workerOver(
        handlers: Map[String, marcel.jobs.JobHandler[?, EPorts, ?]],
        workerId: String
    ): marcel.jobs.JobWorker[EPorts] =
      jobWorker(runtime, opts, handlers, workerId, clock, marcel.jobs.JobDrainGate.unsafe())
    HandDrivenWorkers(
      everyJob = workerOver(jobHandlers, "scenario-simulator-jobs"),
      effectsOnly = workerOver(
        jobHandlers.filter((jobType, _) => EffectJob.isEffectJobType(jobType)),
        "scenario-simulator-effects"
      )
    )

  private def workCatalog[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): WorkCatalog[EPorts] =
    val effectHandlers = opts.effectHandlerRegistry
    val eventHandlerEntries = opts.eventHandlers.map { handler =>
      val key = eventHandlerKey(handler.meta.eventType, handler.handlerKey)
      (handler.meta.eventType, key, handler)
    }
    val eventHandlersByKey =
      eventHandlerEntries.map { case (_, key, handler) => key -> handler }.toMap
    val legacyEventHandlerAliases = eventHandlerEntries
      .groupMap(_._1)(_._3)
      .collect { case (eventType, List(handler)) => eventType -> handler }
    val allEventHandlers = eventHandlersByKey ++ legacyEventHandlerAliases
    val systemJobHandlers: List[marcel.jobs.JobHandler[?, EPorts, ?]] = List(
      new marcel.jobs.EffectExecutionJobHandler[EPorts](effectHandlers, opts.i18n),
      new marcel.jobs.EffectReconciliationJobHandler[EPorts](effectHandlers, opts.i18n),
      new marcel.jobs.EventHandlingJobHandler[EPorts](allEventHandlers),
      new marcel.jobs.DelayedEmissionJobHandler,
      new marcel.jobs.CronExecutionJobHandler(opts.crons),
      new marcel.jobs.TemporalRuleExecutionJobHandler(opts.temporalRules)
    )
    val systemJobTypes = systemJobHandlers.map(_.jobType).toSet
    val allJobHandlers =
      (systemJobHandlers ++ opts.jobHandlers).map(handler => handler.jobType -> handler).toMap
    val liveJobHandlers =
      if effectHandlers.hasHandlers then allJobHandlers
      else
        allJobHandlers -- List(
          BuiltInJobTypes.EffectExecution,
          BuiltInJobTypes.EffectReconciliation
        )
    WorkCatalog(
      effectHandlers,
      eventHandlerEntries.groupMap(_._1)(_._2),
      allEventHandlers,
      liveJobHandlers,
      duplicateEventKeys(eventHandlerEntries),
      effectJobRegistryErrors(effectHandlers, opts.jobHandlers, systemJobTypes)
    )

  private def bootFailure(
      appName: Option[String],
      message: String,
      error: => Throwable
  ): IO[Unit] =
    MarcelLog.line(appName, message) *> IO.raiseError(error)

  private def validateJobWorkerConfiguration[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): IO[Unit] =
    val errors = List(
      Option.when(opts.jobLeaseDuration.toMillis <= 1L)(
        "jobLeaseDuration must exceed one millisecond"
      ),
      Option.when(opts.jobWorkerParallelism <= 0)("jobWorkerParallelism must be positive")
    ).flatten
    if errors.isEmpty then IO.unit
    else
      val message = s"boot: job worker configuration invalid: ${errors.mkString("; ")}"
      bootFailure(opts.name, message, new IllegalArgumentException(message))

  private def validateSystemEntityNames(
      appName: Option[String],
      appEntities: List[EntityDef[?]]
  ): IO[Unit] =
    shadowedSystemEntityNames(appEntities) match
      case Nil => IO.unit
      case shadowedNames =>
        val message =
          s"boot: system entity name check failed:\n${shadowedSystemEntityReport(shadowedNames)}"
        bootFailure(appName, message, new IllegalStateException(message))

  private def validateEntitySchemas(
      appName: Option[String],
      entities: List[EntityDef[?]],
      invariants: InvariantSet
  ): IO[Unit] =
    EntitySchemaCheck.check(entities) ++ EntityTables.nameClashes(
      entities,
      invariants.groupings
    ) match
      case Nil => IO.unit
      case errors =>
        val rendered = errors.map(error => s"  - $error").mkString("\n")
        val message = s"boot: entity schema self-check failed:\n$rendered"
        bootFailure(
          appName,
          message,
          new IllegalStateException(
            s"boot: entity schema self-check failed (Codec/FieldDef mismatch):\n$rendered"
          )
        )

  private def validateWriteConstraintRegistry(
      appName: Option[String],
      errors: List[String]
  ): IO[Unit] =
    if errors.isEmpty then IO.unit
    else
      val rendered = errors.map(error => s"  - $error").mkString("\n")
      val message = s"boot: write constraint registry check failed:\n$rendered"
      bootFailure(appName, message, new IllegalStateException(message))

  private def validateCommandCatalog(
      appName: Option[String],
      errors: List[String]
  ): IO[Unit] =
    if errors.isEmpty then IO.unit
    else
      val rendered = errors.map(error => s"  - $error").mkString("\n")
      val message = s"boot: command handler name check failed:\n$rendered"
      bootFailure(appName, message, new IllegalStateException(message))

  private def validateQueryCatalog(
      appName: Option[String],
      duplicateNames: List[QueryName]
  ): IO[Unit] =
    if duplicateNames.isEmpty then IO.unit
    else
      val names = duplicateNames.map(_.value).mkString(", ")
      val message = s"boot: query name check failed: registered more than once: $names"
      bootFailure(appName, message, new IllegalStateException(message))

  private def validateLiveQueryCatalog(
      appName: Option[String],
      liveQueries: List[QueryName],
      queries: Set[QueryName]
  ): IO[Unit] =
    val duplicated = liveQueries
      .groupBy(identity)
      .collect { case (name, registrations) if registrations.sizeIs > 1 => name.value }
      .toList
      .sorted
    val shared = liveQueries.distinct.filter(queries).map(_.value).sorted
    val errors =
      Option.when(duplicated.nonEmpty)(
        s"registered more than once: ${duplicated.mkString(", ")}"
      ) ++
        Option.when(shared.nonEmpty)(s"also registered as a query: ${shared.mkString(", ")}")
    if errors.isEmpty then IO.unit
    else
      val message = s"boot: live query name check failed: ${errors.mkString("; ")}"
      bootFailure(appName, message, new IllegalStateException(message))

  private def validateWebhookCatalog(
      appName: Option[String],
      catalog: WebhookCatalog[?]
  ): IO[Unit] =
    if catalog.duplicateNames.isEmpty && catalog.invalidNames.isEmpty then IO.unit
    else
      val problems = catalog.duplicateNames.map(name =>
        s"registered more than once: '${name.value}'"
      ) ++ catalog.invalidNames.map(name =>
        s"invalid name: '${name.value}' (use lowercase letters, digits, '-' or '_'; " +
          "must start with a letter or digit)"
      )
      val message = s"boot: webhook name check failed: ${problems.mkString("; ")}"
      bootFailure(appName, message, new IllegalStateException(message))

  private def validateWorkCatalog[EPorts](
      appName: Option[String],
      catalog: WorkCatalog[EPorts]
  ): IO[Unit] =
    val duplicateKeyCheck =
      if catalog.duplicateEventHandlerKeys.isEmpty then IO.unit
      else
        IO.raiseError(
          new IllegalArgumentException(
            s"Duplicate EventHandler keys: ${catalog.duplicateEventHandlerKeys.sorted.mkString(", ")}"
          )
        )
    val registryCheck =
      if catalog.registryErrors.isEmpty then IO.unit
      else
        val rendered = catalog.registryErrors.map(error => s"  - $error").mkString("\n")
        val message = s"boot: effect/job handler registry check failed:\n$rendered"
        bootFailure(appName, message, new IllegalStateException(message))
    duplicateKeyCheck *> registryCheck

  private def warnAboutFailOpenReadPolicy[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      entities: List[EntityDef[?]]
  ): IO[Unit] =
    val rules = opts.readPolicy.rules
    if !rules.allowUnlisted then IO.unit
    else
      val listed = rules.entries.map(_.entityName).toSet
      val exposed = entities
        .filterNot(_.system)
        .map(_.name)
        .filterNot(listed.contains)
        .map(_.value)
        .sorted
      val exposedDescription =
        if exposed.isEmpty then "(no app entities yet, but every future one will be exposed)"
        else exposed.mkString(", ")
      MarcelLog.line(
        opts.name,
        "boot: WARNING read policy is FAIL-OPEN (ReadRules.unsafeAllowAll): every row of " +
          s"every unlisted entity is visible to EVERY viewer, anonymous included. Exposed " +
          s"entities: $exposedDescription. Declare ReadRules.exhaustive(...) and mark genuinely " +
          "public entities with ReadRule.public."
      )

  private def logEffectiveVisibility[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      entities: List[EntityDef[?]]
  ): IO[Unit] =
    val appEntities = entities.filterNot(_.system).sortBy(_.name.value)
    if appEntities.isEmpty then IO.unit
    else
      val width = appEntities.map(_.name.value.length).max
      val lines = appEntities.map { entity =>
        s"  ${entity.name.value.padTo(width, ' ')} : ${opts.readPolicy.rules.describeVisibility(entity.name)}"
      }
      MarcelLog.line(opts.name, "boot: effective visibility:\n" + lines.mkString("\n"))

  private def scopeCatalogErrors[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): List[String] =
    val scopeRegistry = opts.scopeRegistry
    val reserved = scopeRegistry.appScopes.filter(_.value.toLowerCase.startsWith("marcel"))
    val badBudgets = opts.handlers
      .collect { case handler: ScopeGrantingHandler[?, ?, ?, ?, ?] =>
        handler.name -> handler.grantable.diff(scopeRegistry.all)
      }
      .filter(_._2.nonEmpty)
    val emptyBudgets = opts.handlers.collect {
      case handler: ScopeGrantingHandler[?, ?, ?, ?, ?] if handler.grantable.isEmpty => handler.name
    }
    val grantersWithoutRule =
      if opts.writePolicy.allowsScopeGrants then Nil
      else
        opts.handlers.collect { case handler: ScopeGrantingHandler[?, ?, ?, ?, ?] => handler.name }
    val firstAdminErrors = opts.firstAdminScopes match
      case Some(declared) if declared.values.isEmpty =>
        List(
          "RuntimeOptions.firstAdminScopes is Some(empty set) — declare at least one scope " +
            "or leave it None for the legacy superuser flow"
        )
      case Some(declared) =>
        declared.values.toList
          .filterNot(scopeRegistry.contains)
          .sortBy(_.value)
          .map(scope =>
            s"firstAdminScopes declares '${scope.value}', which is not in the app's ScopeRegistry"
          )
      case None => Nil
    val accessErrors = opts.access
      .rolesOutside(scopeRegistry)
      .toList
      .sortBy(_.value)
      .map(scope =>
        s"the app's declared access names '${scope.value}', which is not an app scope in the " +
          "ScopeRegistry — declare the contract's roles as AppAccess.AppScope cases"
      )
    reserved.toList.map(scope =>
      s"scope '${scope.value}' matches 'marcel', reserved (case-insensitively, as a whole " +
        "namespace prefix, not just 'marcel:') for framework scopes like marcel:admin — " +
        "rename the enum case"
    ) ++ badBudgets.map { case (name, missing) =>
      s"handler '${name.value}' declares a grantable budget outside the ScopeRegistry: " +
        missing.map(_.value).toList.sorted.mkString(", ")
    } ++ emptyBudgets.map(name =>
      s"handler '${name.value}' has an empty grantable budget — every grant it attempts " +
        "would die with SCOPE_BUDGET_EXCEEDED; declare the scopes it hands out"
    ) ++ grantersWithoutRule.map(name =>
      s"handler '${name.value}' is a ScopeGrantingHandler but the write policy declares no " +
        "userScopesGrantedBy rule — every grant would die with SCOPES_WRITE_FORBIDDEN; " +
        "add .userScopesGrantedBy(...) to the app's WriteRules"
    ) ++ firstAdminErrors ++ accessErrors

  private def validateScopeCatalog[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): IO[Unit] =
    val errors = scopeCatalogErrors(opts)
    if errors.isEmpty then IO.unit
    else
      val rendered = errors.map(error => s"  - $error").mkString("\n")
      val message = s"boot: scope catalog check failed:\n$rendered"
      bootFailure(opts.name, message, new IllegalStateException(message))

  private def validateRuntimeConfiguration[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      entities: List[EntityDef[?]],
      writeConstraintErrors: List[String],
      commands: CommandCatalog[AuthContext, CPorts],
      queries: QueryCatalog[AuthContext, CPorts],
      webhooks: WebhookCatalog[CPorts],
      work: WorkCatalog[EPorts]
  ): IO[Unit] =
    validateJobWorkerConfiguration(opts) *>
      validateSystemEntityNames(opts.name, opts.entities) *>
      validateEntitySchemas(opts.name, entities, opts.invariants) *>
      validateWriteConstraintRegistry(opts.name, writeConstraintErrors) *>
      validateCommandCatalog(opts.name, commands.errors) *>
      validateQueryCatalog(opts.name, queries.duplicateNames) *>
      validateLiveQueryCatalog(
        opts.name,
        opts.liveQueries.map(_.spec.name),
        queries.handlers.keySet
      ) *>
      validateWebhookCatalog(opts.name, webhooks) *>
      validateWorkCatalog(opts.name, work) *>
      warnAboutFailOpenReadPolicy(opts, entities) *>
      logEffectiveVisibility(opts, entities) *>
      validateScopeCatalog(opts)

  private def databaseCopiesAt(
      dbPath: Path,
      appName: Option[String],
      canonical: CanonicalLog
  ): DatabaseCopies =
    DatabaseCopies(
      appName,
      canonical.appId,
      dbPath,
      canonical.cfg.copySchedule,
      DatabaseFile.usableBytesBeside(dbPath),
      canonical.s3log
    )

  private def materializeCanonicalTail(
      s3State: Option[S3LeaseState],
      confirmedAnchor: Option[LogAnchor],
      store: EventStore
  ): IO[Unit] =
    val confirmedSeq = confirmedAnchor.fold(0L)(_.seq)
    s3State.traverse_(state =>
      store.replaceAfter(confirmedSeq, state.s3log.canonicalEvents(state.appId, confirmedSeq))
    )

  private def warnAboutOrphanedScopes(
      appName: Option[String],
      scopeRegistry: ScopeRegistry[?],
      db: RawDb
  ): IO[Unit] =
    val users = EntityRows.foundBy(
      db.rowsOf(MarcelEntity.of[User]),
      UserKey.lookup,
      UserKey.HoldingAnyScope
    )
    val (decodeFailures, orphanLines) = users.partitionMap { case (ref, row) =>
      row.get("scopes") match
        case None => Right(Nil)
        case Some(json) =>
          json.as[PermissionScopes] match
            case Left(error) =>
              Left(s"  ${ref.value}: scopes field does not decode (${error.getMessage})")
            case Right(held) =>
              val orphaned = held.values.filterNot(scopeRegistry.contains)
              Right(
                Option
                  .when(orphaned.nonEmpty)(
                    s"  ${ref.value}: ${orphaned.map(_.value).toList.sorted.mkString(", ")}"
                  )
                  .toList
              )
    }
    val decodeWarning = Option.when(decodeFailures.nonEmpty)(
      MarcelLog.line(
        appName,
        "boot: WARNING orphan scan could not decode some user scopes (skipped):\n" +
          decodeFailures.mkString("\n")
      )
    )
    val flattenedOrphans = orphanLines.flatten
    val orphanWarning = Option.when(flattenedOrphans.nonEmpty)(
      MarcelLog.line(
        appName,
        "boot: WARNING users hold scopes that are not in the ScopeRegistry (inert — no " +
          "requireScope can reference them; revoke via a migration or re-add the enum " +
          "case):\n" + flattenedOrphans.mkString("\n")
      )
    )
    decodeWarning.getOrElse(IO.unit) *> orphanWarning.getOrElse(IO.unit)

  private def warnAboutMissingFirstAdmin[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      db: TypedDb[Any]
  ): IO[Unit] =
    given TypedDb[Any] = db
    val needsFirstAdmin = opts.firstAdminScopes.fold(
      !opts.authConfig.allowPublicRegistration && opts.hasAuthenticatedCommands && Users.isEmpty
    )(declared => opts.hasAuthenticatedCommands && !Users.existsHoldingAll(declared))
    val warning = opts.firstAdminScopes.fold(
      "boot: WARNING this app has authenticated commands, public registration is CLOSED, " +
        "and there are zero users — nobody can log in yet. Create the first admin with the " +
        "bootstrap call (it grants the builder), or create a User, an Active ID-linked AppMembership, and the " +
        "credentials appropriate for the login method in one headless migration (see the users-and-auth skill)."
    )(_ =>
      "boot: WARNING no active user holds the builder's roles and marcel:admin yet — the " +
        "builder is unclaimed. The bootstrap call grants it, or seed the " +
        "User and Active ID-linked AppMembership with explicit scopes and " +
        "credentials appropriate for the login method in a headless migration (see the users-and-auth skill)."
    )
    Option.when(needsFirstAdmin)(MarcelLog.line(opts.name, warning)).getOrElse(IO.unit)

  private def requireTablesMatchLog(
      published: EventId,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry,
      store: EventStore,
      entityTables: EntityTableRepo
  ): IO[Unit] =
    store.readPage(MaxEventsReplayedOnClose, limit = 1).flatMap { later =>
      IO.whenA(later.isEmpty)(
        ReplayedLog
          .inMemoryAt(published, defs, migrations, store)
          .flatMap(state =>
            entityTables
              .compare(state)
              .flatMap {
                case EntityTableRepo.Comparison.Equal => IO.unit
                // A canceled publication leaves a recorded commit ahead.
                case EntityTableRepo.Comparison.AtAnotherPosition(Some(cursor))
                    if cursor.value > published.value =>
                  IO.unit
                case comparison =>
                  IO.raiseError(
                    IllegalStateException(s"the tables disagree with the log: $comparison")
                  )
              }
              .handleErrorWith(error =>
                entityTables.clear.handleError(error.addSuppressed) *> IO.raiseError(error)
              )
          )
      )
    }

  private def publishDurableCommit(
      activeJobsRef: CatsRef[
        IO,
        (Map[RefTo[TrackedJob], TrackedJob], EventId, Long)
      ],
      recordRows: Commit => IO[Unit],
      publish: Commit => IO[PublishedCommit],
      durableCursor: CatsRef[IO, EventId],
      commit: Commit
  ): IO[PublishedCommit] =
    val updateActiveJobs = activeJobsRef
      .modify { case current @ (active, _, bootRowsDecoded) =>
        marcel.jobs.JobReadyIndex.applyActiveCommit(active, commit) match
          case Left(error) => (current, Left(new RuntimeException(error)))
          case Right(next) => ((next, commit.cursor, bootRowsDecoded), Right(()))
      }
      .flatMap(IO.fromEither)
    updateActiveJobs *>
      recordRows(commit) *>
      durableCursor.set(commit.cursor) *>
      publish(commit)

  private def settleClientRequest(
      recentCommands: CatsRef[IO, RecentCommands],
      published: PublishedCommit
  ): IO[Unit] =
    published.commit.events
      .collectFirst(Function.unlift(CommandLog.commandIdOf))
      .fold(IO.unit)(clientReqId => recentCommands.update(_.settle(clientReqId, published.commit)))

  /** The worker measures dueness on the transaction clock, the same one boot reconciliation arms
    * jobs with: an app test pinned to a `FrozenClock` would otherwise fire every cron at boot.
    */
  private def startJobWorker[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      runtime: Runtime[IO, AuthContext, CPorts, EPorts],
      handlers: Map[String, marcel.jobs.JobHandler[?, EPorts, ?]],
      drainGate: marcel.jobs.JobDrainGate
  ): Resource[IO, Unit] =
    Option
      .when(opts.startJobWorker)(
        jobWorker(
          runtime,
          opts,
          handlers,
          marcel.jobs.JobWorker.newWorkerId(opts.appId),
          transactionNow(opts.commandPorts.transactionClock),
          drainGate
        ).start.void
      )
      .getOrElse(Resource.unit[IO])

  private def whenPromoted(
      appName: Option[String],
      promoted: Deferred[IO, Unit],
      writePoison: RuntimeWritePoison,
      services: Resource[IO, Unit]
  ): Resource[IO, Unit] =
    Resource.eval(promoted.tryGet).flatMap {
      case Some(()) => services
      case None =>
        (promoted.get *> services.useForever)
          .handleErrorWith(error =>
            MarcelLog.line(appName, s"runtime: writer services failed to start: $error") *>
              writePoison.trip(error)
          )
          .background
          .void
    }

  private enum BootCommit:
    case ShipDelta(lease: S3LeaseState)
    case MoveCandidate(candidate: CandidateEventStore)
    case InPlace

  private def openBootStore[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      promotion: Promotion,
      s3State: Option[S3LeaseState]
  ): Resource[IO, (EventStore, BootCommit)] =
    def canonicalStore: Resource[IO, EventStore] =
      opts.eventStoreOverride.fold(EventStore.open(opts.dbPath))(Resource.pure[IO, EventStore])
    (s3State, opts.eventStoreOverride, promotion) match
      case (Some(lease), _, _) => canonicalStore.map(_ -> BootCommit.ShipDelta(lease))
      case (None, None, Promotion.OnRequest) =>
        CandidateEventStore.open(opts.dbPath).map(c => c.store -> BootCommit.MoveCandidate(c))
      case (None, Some(_), Promotion.OnRequest) =>
        Resource.raiseError[IO, (EventStore, BootCommit), Throwable](
          new IllegalStateException(
            "boot: an event-store override without S3 has no canonical log to promote into; " +
              "use Promotion.AtBoot"
          )
        )
      case (None, _, Promotion.AtBoot) => canonicalStore.map(_ -> BootCommit.InPlace)

  /** Promotes a runtime for a boot that cannot go on without the app; raises any failure. */
  private[marcel] def promoteOrRaise(runtime: Runtime[IO, ?, ?, ?]): IO[Unit] =
    runtime.promote.flatMap {
      case Right(()) => IO.unit
      case Left(failure) => IO.raiseError(new RuntimeException(s"boot: $failure"))
    }

  /** An in-process runtime: it promotes itself at boot. */
  def create[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts]
  ): Resource[IO, Runtime[IO, AuthContext, CPorts, EPorts]] =
    create(opts, Promotion.AtBoot)

  def create[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      promotion: Promotion
  ): Resource[IO, Runtime[IO, AuthContext, CPorts, EPorts]] =
    val mergedEntities = mergedRuntimeEntities(opts.entities)
    val defs: Map[EntityName, EntityDef[?]] = mergedEntities.map(e => e.name -> e).toMap
    val writeConstraintRegistryErrors =
      WriteConstraints.registrationErrors(opts.writeConstraints, defs)
    val transactionClock = opts.commandPorts.transactionClock
    val commands = commandCatalog(opts)
    val queries = queryCatalog(opts)
    val webhooks = webhookCatalog(opts)
    val work = workCatalog(opts)
    val registry: MigrationRegistry = MigrationRegistry.fromMigrations(opts.migrations)
    // Reverse-ref index for cascade-on-delete enforcement. Built once at boot from the merged
    // entity set; every write path reuses it. Cheap (one Map[EntityName, List[Referrer]]).
    val refIndex = Cascade.buildIndex(defs)

    for
      runtimeT0 <- Resource.eval(IO.monotonic)
      // First, so that no file of a later build is taken for one of this build.
      build <- Resource.eval(
        opts.buildFingerprint(
          EntityTables.codeRoots(mergedEntities, opts.migrations, opts.invariants)
        )
      )
      // Sensitive-arg redaction: install the app's durable auth secret as the process-global HMAC
      // key so the effect-rewire macro's generated code (which cannot receive per-runtime state)
      // keys its trace placeholders/fingerprints the same way the command-args site does. Apps run
      // one-per-process; the dedup-critical command path holds the key per-runtime regardless.
      _ <- Resource.eval(IO(SensitiveRedaction.init(opts.authConfig.secret)))
      _ <- Resource.eval(
        validateRuntimeConfiguration(
          opts,
          mergedEntities,
          writeConstraintRegistryErrors,
          commands,
          queries,
          webhooks,
          work
        )
      )
      _ <- Resource.eval(IO.delay(Secrets.init(opts.secrets)))
      _ <- Resource.eval(
        MarcelLog.line(opts.name, s"boot: reading event store at ${opts.dbPath}")
      )
      configurationT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=runtime-configuration " +
            s"duration_ms=${(configurationT1 - runtimeT0).toMillis}"
        )
      )
      writerState <- Resource.eval(CatsRef.of[IO, WriterState](WriterState.AwaitingPromotion))
      promoted <- Resource.eval(Deferred[IO, Unit])
      handoffMutex <- Resource.eval(Mutex[IO])
      currentLease <- Resource.eval(AtomicCell[IO].of[Option[Lease]](None))
      isQuiesceDraining <- Resource.eval(CatsRef.of[IO, Boolean](false))
      jobDrainGate <- Resource.eval(marcel.jobs.JobDrainGate.create())
      tables = EntityTables.of(mergedEntities, opts.migrations, opts.invariants, build)
      replayInto = (store: EventStore) =>
        ReplayedLog.intoTables(
          defs,
          registry,
          store,
          store.entityTables(tables),
          StoredEntities(tables, store.tableReads)
        )
      canonicalLog <- Resource.eval(canonicalLogOf(opts))
      _ <- Resource.eval(
        canonicalLog.traverse_(log => requireStronglyConsistentBucket(opts.name, log.s3log))
      )
      // Without its own file, the store cannot be copied or replaced whole.
      copiedLog = canonicalLog.filter(_ => opts.eventStoreOverride.isEmpty)
      leaseRequest = opts.machine.map(LeaseRequest(opts.name, _, opts.authConfig.secret))
      standbyT0 <- Resource.eval(IO.monotonic)
      // Before the lease, or its new holder opens a file that another one prepares.
      databaseLock <- copiedLog.traverse(_ => DatabaseLock.hold(opts.dbPath, opts.name))
      databaseCopies = copiedLog.map(databaseCopiesAt(opts.dbPath, opts.name, _))
      standby = (copiedLog, databaseLock, databaseCopies).mapN((log, lock, copies) =>
        StandbyDatabase(
          opts.name,
          log.appId,
          lock,
          log.s3log,
          copies.prepareFile,
          replayInto,
          leaseRequest,
          CpuCredit(opts.name)
        )
      )
      _ <- Resource.eval(standby.traverse_(_.prepareWhileLeaseHeld))
      // Acquire the S3 lease/epoch + start the renew fiber BEFORE replay, so the
      // lease stays alive across a long cold-boot replay. `None` when the durability flip is OFF.
      // Time lease acquisition, S3 materialization, and replay separately so slow wakes remain attributable.
      leaseT0 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=standby duration_ms=${(leaseT0 - standbyT0).toMillis}"
        )
      )
      s3State <- acquireS3Lease(
        opts.name,
        canonicalLog,
        standby.filter(_ => leaseRequest.isDefined),
        currentLease,
        (writerState.get, isQuiesceDraining.get).mapN(_.shouldRenewLease(_)),
        promoted
      )
      leaseT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: S3 lease acquisition ${(leaseT1 - leaseT0).toMillis}ms"
        )
      )
      confirmedAnchor <- Resource.eval(databaseCopies.flatTraverse(_.prepareFile))
      fileT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=database-file duration_ms=${(fileT1 - leaseT1).toMillis}"
        )
      )
      storeT0 <- Resource.eval(IO.monotonic)
      (store, bootCommit) <- openBootStore(opts, promotion, s3State)
      // A quiesced process stays alive, so a longer hold would block its replacement.
      _ <- Resource.eval(databaseLock.traverse_(_.release))
      storeT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=event-store-open duration_ms=${(storeT1 - storeT0).toMillis}"
        )
      )
      // With S3, drop any local-only tail so replay folds the canonical log.
      tailT0 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(materializeCanonicalTail(s3State, confirmedAnchor, store))
      headAtBoot <- Resource.eval(s3State.traverse(_.head.get))
      tailT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: S3 tail materialization ${(tailT1 - tailT0).toMillis}ms"
        )
      )
      replayT0 <- Resource.eval(IO.monotonic)
      entityTables = store.entityTables(tables)
      storedEntities = StoredEntities(tables, store.tableReads)
      replayed <- Resource.eval(replayInto(store))
      replayT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=event-store-replay duration_ms=${(replayT1 - replayT0).toMillis} " +
            s"events=${replayed.eventCount} from=${replayed.start}"
        )
      )
      postFoldT0 <- Resource.eval(IO.monotonic)
      // Integrity check: every MigrationRecord in the log must correspond to a Migration still
      // declared on `AppMain.migrations`. Migrations are immutable once shipped; deleting or
      // renaming one breaks replay determinism (the schema chain shifts under existing events).
      // We surface this loud at boot rather than letting projection silently produce wrong data.
      _ <- Resource.eval(
        assertNoMissingMigrations(replayed.state.rows, opts.migrations)
      )
      writer = store
      // A leftover snapshot.json can hold password hashes, so never keep it.
      _ <- Resource.eval(
        IO.blocking(Files.deleteIfExists(opts.dbPath.resolveSibling("snapshot.json"))).void
      )
      effectTraceLog <- EffectTraceLog.open(
        opts.dbPath.resolveSibling("effect-traces.jsonl")
      )
      // Run pending migrations before the runtime is published. Each migration runs as its own
      // atomic batch via the writer (single fsync per batch). For schema-only migrations the
      // batch is just `[EntityCreated(MigrationRecord, name)]` — the marker alone records that
      // the version bump was observed (Rails/Flyway-style). Failure crashes boot loud — no
      // marker is persisted, the migration retries on the next boot.
      migrated <- Resource.eval(
        runPendingMigrations(
          opts.name,
          replayed.state,
          defs,
          opts.invariants,
          opts.writeConstraints,
          opts.migrations,
          registry,
          work.eventHandlerKeysByType,
          work.effectHandlers.effectTypes,
          work.jobHandlers.keySet,
          Some(work.effectHandlers.deliveryModes),
          transactionClock,
          writer
        )
      )
      migrationT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=post-replay-migrations " +
            s"duration_ms=${(migrationT1 - postFoldT0).toMillis}"
        )
      )
      _ <- Resource.eval(
        IO.fromEither(
          validateMigratedWork(migrated.rows, work).left
            .map(msg => new RuntimeException(s"boot: $msg"))
        )
      )
      unsavedState <- Resource.eval(
        reconcileBootWork(migrated, defs, registry, opts, work, transactionClock, writer)
      )
      bootEvents <- Resource.eval(bootWrites(replayed.state.cursor, store))
      reconciled <- Resource.eval(
        ReplayedLog.save(
          ReplayedLog.Unsaved(
            replayed.state.cursor,
            unsavedState,
            bootEvents.flatMap(Projection.changedRows).toSet
          ),
          entityTables,
          storedEntities
        )
      )
      _ <- Resource.eval(
        IO.fromEither(
          validateCarriers(reconciled.rows).left.map(msg => new RuntimeException(s"boot: $msg"))
        )
      )
      reconciliationT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=post-replay-reconciliation " +
            s"duration_ms=${(reconciliationT1 - migrationT1).toMillis}"
        )
      )
      // Captured for the runtime's life, so it must not hold the replayed rows.
      commitBootState = bootCommit match
        case BootCommit.ShipDelta(lease) =>
          shipBootDelta(opts.name, store, lease, replayed.state.cursor, replayed.eventCount)
        case BootCommit.MoveCandidate(candidate) => candidate.replaceCanonical
        case BootCommit.InPlace => IO.pure(Right(()))
      // Runs after migrations so a migration can repair old shapes first.
      _ <- Resource.eval(
        IO.fromEither(
          validateBootState(defs, opts.invariants, reconciled.db).left
            .map(msg => new RuntimeException(s"boot: $msg"))
        )
      )
      // Orphaned scopes: historical grants of scopes since removed from the registry stay
      // applied on replay (lazy migration — the log is never rewritten) but are inert: no
      // requireScope can reference a deleted enum case. Loud WARN, not a boot failure —
      // deleting a scope must stay cheap. Runs AFTER StateDecoding.validateState (which fails
      // boot on undecodable rows) but does not silently rely on that ordering: a scopes field
      // that fails to decode here is reported too, so a future reorder degrades visibly.
      _ <- Resource.eval(warnAboutOrphanedScopes(opts.name, opts.scopeRegistry, reconciled.rows))
      validationT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=post-replay-validation " +
            s"duration_ms=${(validationT1 - reconciliationT1).toMillis}"
        )
      )
      eventCountRef <- Resource.eval(CatsRef.of[IO, Long](replayed.eventCount + bootEvents.size))
      historyDispatcher <- Dispatcher.parallel[IO](await = true)
      booted = reconciled.copy(
        log = Some(EventStoreLog(writer, registry, historyDispatcher))
      )
      pastRows = LoggedPastRows(_, writer, registry, historyDispatcher)
      stateRef <- Resource.eval(CatsRef.of[IO, CommittedState](booted))
      durableCursor <- Resource.eval(CatsRef.of[IO, EventId](reconciled.cursor))
      initialActiveJobs <- Resource.eval(
        IO.fromEither(
          marcel.jobs.JobReadyIndex
            .activeFromRaw(reconciled.rows)
            .left
            .map(new RuntimeException(_))
        )
      )
      activeJobsRef <- Resource.eval(
        CatsRef.of[IO, (Map[RefTo[TrackedJob], TrackedJob], EventId, Long)](
          (initialActiveJobs._1, reconciled.cursor, initialActiveJobs._2)
        )
      )
      _ <- Resource.eval(warnAboutMissingFirstAdmin(opts, reconciled.db))
      recentCommands <- Resource.eval(
        CatsRef.of[IO, RecentCommands](RecentCommands.empty(opts.recentCommandCapacity))
      )
      commandLog <- Resource.eval(CommandLog.create(writer, defs, registry))
      _ <- commandLog.loadIds
        .handleErrorWith(error =>
          MarcelLog.line(opts.name, s"command ids not loaded: ${MarcelLog.describe(error)}")
        )
        .background
      lock <- Resource.eval(Semaphore[IO](1))
      topic <- Resource.eval(Topic[IO, PublishedCommit])
      publishedRef <- Resource.eval(
        CatsRef.of[IO, PublishedState](
          PublishedState(
            booted,
            PublishedPosition(UuidCreator.getTimeOrderedEpoch().toString, PublishedRevision.zero)
          )
        )
      )
      publish = (commit: Commit) =>
        // Settling a published ID must follow registration under the same lock.
        lock.permit
          .use { _ =>
            publishedRef
              .modify { previous =>
                val position = previous.position.copy(revision = previous.position.revision.next)
                val positioned =
                  commit.copy(publication = Some(PublicationSpan(previous.position, position)))
                val published = PublishedCommit(previous.position, position, positioned)
                (PublishedState(commit.afterState, position), published)
              }
              .flatTap(settleClientRequest(recentCommands, _))
          }
          .flatTap(published => topic.publish1(published).void)
      writePoison <- Resource.eval(RuntimeWritePoison.create(opts.fatalWriteSignal))
      // Before the ship queue, so that it runs after the last publication.
      _ <- Resource.onFinalize(
        IO.whenA(s3State.isEmpty)(
          publishedRef.get.flatMap(published =>
            requireTablesMatchLog(published.cursor, defs, registry, store, entityTables)
          )
        )
      )
      shipper = opts.shipperOverride.orElse(s3State.map(_.shipper)).getOrElse(Shipper.noop)
      countingShipper: Shipper = logged =>
        shipper.ship(logged) *> eventCountRef.update(_ + logged.events.size)
      shipQueue <- ShipQueue.start(
        countingShipper,
        onDurable = commit =>
          publishDurableCommit(
            activeJobsRef,
            entityTables.record,
            publish,
            durableCursor,
            commit
          ),
        sharedPoison = Some(writePoison),
        // Background poison must acquire the same writer lock as local appends.
        poisonFromBackground = Some(error => lock.permit.use(_ => writePoison.trip(error))),
        onLive = publish,
        maxInflight = opts.shipQueueMaxInflight,
        shipBytes = if s3State.isDefined then S3EventLog.segmentBytes else _ => 0L
      )
      runtimeImpl <- Resource.pure[IO, Runtime[IO, AuthContext, CPorts, EPorts]](
        newRuntimeImpl[AuthContext, CPorts, EPorts](
          opts,
          defs,
          commands.handlers,
          queries.handlers,
          webhooks.handlers,
          registry,
          work.eventHandlerKeysByType,
          work.effectHandlers.effectTypes,
          work.jobHandlers.keySet,
          refIndex,
          storedEntities,
          stateRef,
          publishedRef,
          activeJobsRef,
          durableCursor,
          eventCountRef,
          recentCommands,
          commandLog,
          pastRows,
          lock,
          topic,
          shipQueue,
          writePoison,
          writer,
          effectTraceLog,
          jobDrainGate,
          s3State,
          currentLease,
          isQuiesceDraining,
          writerState,
          promoted,
          handoffMutex,
          commitBootState,
          StoredFileUploads.InFlight()
        )
      )
      _ <- Resource.eval(promotion match
        case Promotion.AtBoot =>
          promoteOrRaise(runtimeImpl)
        case Promotion.OnRequest =>
          MarcelLog.line(opts.name, "boot: awaiting promotion"))
      isWriter = writerState.get.map(_ == WriterState.Writer)
      _ <- whenPromoted(
        opts.name,
        promoted,
        writePoison,
        startJobWorker(opts, runtimeImpl, work.jobHandlers, jobDrainGate) *>
          s3State.traverse_(keepCompacting(opts.name, _, isWriter).background.void) *>
          (databaseCopies, s3State).tupled.traverse_((copies, lease) =>
            copies
              .keepRecent(
                tables.stamp.toOption,
                isWriter,
                writerEpoch = lease.head.get.map(_.epoch),
                eventCount = eventCountRef.get,
                seqOf = store.positionOf
              )
              .background
              .void
          )
      )
      _ <- StoredFileSweep.inBackground(
        opts,
        replayed.eventCount,
        headAtBoot,
        runtimeImpl
      )
      workerT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=post-replay-index-and-worker " +
            s"duration_ms=${(workerT1 - validationT1).toMillis}"
        )
      )
      runtimeT1 <- Resource.eval(IO.monotonic)
      _ <- Resource.eval(
        MarcelLog.line(
          opts.name,
          s"boot-timing: phase=runtime-ready total_ms=${(runtimeT1 - runtimeT0).toMillis} " +
            s"post_replay_ms=${(runtimeT1 - replayT1).toMillis} events=${replayed.eventCount}"
        )
      )
    yield runtimeImpl

  private def bootWrites(replayedCursor: EventId, store: EventStore): IO[List[Event]] =
    if replayedCursor == EventId.logStart then store.readAll
    else
      store
        .eventsSince(replayedCursor)
        .flatMap(
          _.liftTo[IO](
            new IllegalStateException(
              s"boot: replayed event ${replayedCursor.value} disappeared from the event store"
            )
          )
        )

  private[marcel] def validateBootState(
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      db: TypedDb[Any]
  ): Either[String, Unit] =
    val rows = db.rawDb
    for
      _ <- StateDecoding
        .validateState(defs, rows)
        .left
        .map(failures =>
          "existing data failed to decode under current schema — " +
            StateDecoding.formatFailures(failures)
        )
      _ <- AccessIdentity.validateState(db)
      _ <- Uniqueness
        .validateState(defs, rows)
        .left
        .map(err =>
          "uniqueness constraint violated by existing data — " +
            OperationError.diagnosticLine(err) +
            " — in a migration, give one of these rows another value or delete it"
        )
      _ <- Workflow.validateState(defs, rows)
      _ <- Invariants
        .validateState(invariants, db)
        .left
        .map(err =>
          "invariant violated by existing data — " +
            OperationError.diagnosticLine(err)
        )
    yield ()

  private def validateMigratedWork[EPorts](
      rows: RawDb,
      work: WorkCatalog[EPorts]
  ): Either[String, Unit] =
    for
      _ <- validateActiveWorkHandlers(
        rows,
        work.effectHandlers.handlerByType,
        work.jobHandlers,
        work.allEventHandlers
      )
      _ <- validateTrackedEffectContracts(rows, work.effectHandlers.deliveryModes)
    yield ()

  private def reconcileBootWork[AuthContext, CPorts, EPorts](
      state: CommittedState,
      defs: Map[EntityName, EntityDef[?]],
      registry: MigrationRegistry,
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      work: WorkCatalog[EPorts],
      transactionClock: marcel.effects.Clock,
      writer: EventStore
  ): IO[CommittedState] =
    for
      effectsArmed <- reconcileTrackedEffectJobs(
        opts.name,
        state,
        defs,
        opts.invariants,
        opts.writeConstraints,
        registry,
        work.effectHandlers.effectTypes,
        transactionClock,
        writer
      )
      cronsArmed <- reconcileAppCrons(
        opts.name,
        effectsArmed,
        defs,
        opts.invariants,
        opts.writeConstraints,
        registry,
        opts.crons,
        work.eventHandlerKeysByType,
        work.effectHandlers.effectTypes,
        work.jobHandlers.keySet,
        work.effectHandlers.deliveryModes,
        transactionClock,
        writer
      )
      timersArmed <- reconcileTemporalRules(
        opts.name,
        cronsArmed,
        defs,
        opts.invariants,
        opts.writeConstraints,
        registry,
        opts.temporalRules,
        transactionClock,
        writer
      )
    yield timersArmed

  private def newRuntimeImpl[AuthContext, CPorts, EPorts](
      opts: RuntimeOptions[AuthContext, CPorts, EPorts],
      defs: Map[EntityName, EntityDef[?]],
      handlersMap: Map[CommandName, CommandHandler[?, AuthContext, CPorts, ?, ?]],
      queriesMap: Map[QueryName, ServerQueryHandler[?, AuthContext, CPorts, ?, ?, ?]],
      webhooksMap: Map[WebhookName, WebhookHandler[?, CPorts]],
      registry: MigrationRegistry,
      eventHandlerKeysByType: Map[String, List[String]],
      registeredEffectTypes: Set[String],
      registeredJobTypes: Set[String],
      refIndex: Cascade.ReverseRefIndex,
      storedEntities: StoredEntities,
      stateRef: CatsRef[IO, CommittedState],
      publishedRef: CatsRef[IO, PublishedState],
      activeJobsRef: CatsRef[
        IO,
        (Map[RefTo[TrackedJob], TrackedJob], EventId, Long)
      ],
      durableCursor: CatsRef[IO, EventId],
      eventCountRef: CatsRef[IO, Long],
      recentCommands: CatsRef[IO, RecentCommands],
      commandLog: CommandLog,
      pastRows: SeenForm => PastRows,
      lock: Semaphore[IO],
      topic: Topic[IO, PublishedCommit],
      shipQueue: ShipQueue[PublishedCommit],
      writePoison: RuntimeWritePoison,
      writer: EventStore,
      effectTraceLog: EffectTraceLog,
      jobDrainGate: marcel.jobs.JobDrainGate,
      s3State: Option[Runtime.S3LeaseState],
      currentLease: AtomicCell[IO, Option[Lease]],
      isQuiesceDraining: CatsRef[IO, Boolean],
      writerState: CatsRef[IO, WriterState],
      promoted: Deferred[IO, Unit],
      handoffMutex: Mutex[IO],
      commitBootState: IO[Either[PromotionFailure, Unit]],
      inFlight: StoredFileUploads.InFlight
  ): Runtime[IO, AuthContext, CPorts, EPorts] =
    new Runtime[IO, AuthContext, CPorts, EPorts]:
      val name: Option[String] = opts.name
      private[marcel] val fileStorage: Option[FileStorageBackend] = opts.fileStorage
      private val liveEffectModes =
        scala.collection.concurrent.TrieMap.from(opts.effectHandlerRegistry.deliveryModes)
      private val liveEffectDataModes =
        scala.collection.concurrent.TrieMap.from(opts.effectHandlerRegistry.persistedDataModes)
      private val liveJobDataModes = scala.collection.concurrent.TrieMap.from(
        opts.jobHandlers.map(h => h.jobType -> h.dataMode)
      )
      private[marcel] def declaredEffectMode(effectType: String): Option[EffectDeliveryMode] =
        liveEffectModes.get(effectType)
      private[marcel] def resolveParkedEffect(
          effectId: RefTo[TrackedEffect],
          resolution: EffectReconciliationResolution,
          explanation: String,
          resolvedBy: RefTo[User]
      ): IO[Either[OperatorResolution.Refusal, OperatorResolution.Resolved]] =
        withJobStopAdmission(
          OperatorResolution.resolve(
            effectId,
            resolution,
            explanation,
            resolvedBy,
            this,
            opts.effectHandlerRegistry,
            opts.i18n
          )
        )
      private[marcel] def currentTransactionTime: IO[Instant] =
        Runtime.transactionNow(opts.commandPorts.transactionClock)

      /** HMAC key for sensitive-arg redaction — the app's durable auth secret, held per-runtime
        * (not via the process-global) so the dedup-critical `argsMap` placeholders can never be
        * perturbed by another runtime instance in the same JVM (tests). Durable per-app in prod, so
        * a cached pre-restart `CommandInvoked` still compares equal to a retry's recomputed map.
        */
      private val redactionKey: Array[Byte] = opts.authConfig.secret

      private val liveEffectTypes =
        scala.collection.concurrent.TrieMap.from(registeredEffectTypes.map(_ -> ()))
      private val liveJobTypes =
        scala.collection.concurrent.TrieMap.from(registeredJobTypes.map(_ -> ()))

      override private[marcel] def registerWorkerHandlers(
          handlers: Map[String, marcel.jobs.JobHandler[?, EPorts, ?]]
      ): Unit =
        val _ = liveJobTypes.addAll(handlers.keys.map(_ -> ()))
        handlers.get(BuiltInJobTypes.EffectExecution).foreach {
          case handler: marcel.jobs.EffectExecutionJobHandler[?] =>
            val _ = liveEffectTypes.addAll(handler.effectHandlers.effectTypes.map(_ -> ()))
            val _ = liveEffectModes.addAll(handler.effectHandlers.deliveryModes)
            val _ = liveEffectDataModes.addAll(handler.effectHandlers.persistedDataModes)
          case _ => ()
        }
        val _ = liveJobDataModes.addAll(handlers.view.mapValues(_.dataMode))

      private def currentEffectTypes: Set[String] = liveEffectTypes.keySet.toSet
      private def currentEffectModes: Map[String, EffectDeliveryMode] = liveEffectModes.toMap
      private def currentEffectDataModes: Map[String, PersistedAsyncDataMode] =
        liveEffectDataModes.toMap
      private def currentJobTypes: Set[String] = liveJobTypes.keySet.toSet
      private def currentJobDataModes: Map[String, PersistedAsyncDataMode] =
        liveJobDataModes.toMap

      override private[marcel] def hasLiveJobHandler(jobType: String): Boolean =
        currentJobTypes(jobType)

      def isQuiesced: IO[Boolean] = writerState.get.map(_.isQuiesced)

      def quiesce: IO[Unit] =
        // Claims close under the lock JobAttempted's conditional append takes.
        handoffMutex.lock.surround {
          IO.uncancelable { poll =>
            // Draining starts first, so renewal never sees a quiesce outside it.
            val closeWrites =
              isQuiesceDraining.set(true) *>
                jobDrainGate.closePermanently.flatTap(_ => writerState.update(_.quiesced))
            (poll(lock.acquire) *> closeWrites.guarantee(lock.release)).flatMap(_.get) *>
              // idle fails a poisoned queue only after taking every permit.
              shipQueue.idle.use_.attempt *> {
                s3State match
                  case None => log("quiesce: no S3 lease to release (durability flip off)")
                  case Some(st) =>
                    // Release with the ETag of the last completed renewal.
                    currentLease.evalUpdate {
                      case Some(l) =>
                        log(s"quiesce: releasing S3 lease epoch ${l.epoch} for ${st.appId}") *>
                          st.s3log.releaseLease(st.appId, l).as(None)
                      case None => IO.pure(None)
                    }
              }
          }.guarantee(isQuiesceDraining.set(false))
        }

      def liveLease: IO[Option[LeaseBody]] =
        s3State.flatTraverse(state =>
          IO.realTime.flatMap(now => state.s3log.liveLease(state.appId, now.toMillis))
        )

      def pauseJobs(waitFor: FiniteDuration): Resource[IO, Boolean] =
        // Outlasts the wait, so that no job starts before writes close.
        val hold = WallClock.now.flatMap(now =>
          lock.permit.use(_ =>
            jobDrainGate.beginTemporary(
              EpochMillis.plusSaturating(now, waitFor * 2),
              admitsWrites = true
            )
          )
        )
        Resource
          .make(hold)(_.traverse_(jobDrainGate.releaseTemporary))
          .evalMap(_.existsM(_.empty.get.as(true).timeoutTo(waitFor, IO.pure(false))))

      def unquiesce: IO[Boolean] =
        resumeWrites("unquiesce", maxResumption).map(_ == WriterResumption.Resumed)

      def takeBack: IO[WriterResumption] =
        hasLogMovedOn.ifM(
          log("take-back: another machine wrote to the log, so only a new boot can go on")
            .as(WriterResumption.LogMovedOn),
          resumeWrites("take-back", waitForLease = Duration.Zero)
        )

      private def hasLogMovedOn: IO[Boolean] =
        s3State.existsM(st =>
          (isQuiesced, st.s3log.lastSeq(st.appId), st.head.get).mapN((isQuiesced, last, head) =>
            isQuiesced && last > head.lastSeq
          )
        )

      private val maxResumption: FiniteDuration =
        s3State.fold(Duration.Zero)(st => (st.cfg.ttlMs.millis + 15.seconds).min(45.seconds))

      // Set Writer last, so no write ships before `head` holds the new epoch.
      // Refuse when HEAD passed our last seq: resuming would fork the log.
      // Re-check the deadline before mutating: a late unquiesce must not resume.
      private def resumeWrites(
          operation: String,
          waitForLease: FiniteDuration
      ): IO[WriterResumption] =
        handoffMutex.lock.surround {
          writerState.get.flatMap {
            case WriterState.Writer => IO.pure(WriterResumption.Resumed)
            case WriterState.AwaitingPromotion | WriterState.QuiescedBeforePromotion =>
              log(s"$operation: never promoted, so it does not accept writes")
                .as(WriterResumption.NotYet)
            case WriterState.Quiesced =>
              s3State match
                case None =>
                  lock.permit.use { _ =>
                    jobDrainGate.reopenPermanentAfterReloadFailure *>
                      writerState.set(WriterState.Writer)
                  } *>
                    log(
                      s"$operation: writes resumed (durability flip off — no lease to re-acquire)"
                    )
                      .as(WriterResumption.Resumed)
                case Some(st) =>
                  def refuse(lease: Lease, why: String): IO[Unit] =
                    st.s3log.releaseLease(st.appId, lease) *>
                      log(s"$operation: $why — released the lease, staying quiesced (reads only)")
                  for
                    t0 <- IO.monotonic
                    pastDeadline = IO.monotonic.map(t => t - t0 > maxResumption)
                    // The last HEAD this runtime shipped/claimed — the divergence baseline.
                    prevHead <- st.head.get
                    leaseOpt <- acquireLeaseBounded(
                      st.s3log,
                      st.appId,
                      st.holder,
                      st.cfg,
                      st.machine,
                      waitForLease
                    )
                    out <- leaseOpt match
                      case None =>
                        log(
                          s"$operation: could NOT re-acquire the S3 lease for ${st.appId} within " +
                            s"${waitForLease.toSeconds}s — staying quiesced (reads only)"
                        ).as(WriterResumption.NotYet)
                      case Some(lease) =>
                        pastDeadline.flatMap {
                          case true =>
                            refuse(
                              lease,
                              s"lease re-acquire overshot the ${maxResumption.toSeconds}s bound"
                            ).as(WriterResumption.NotYet)
                          case false =>
                            st.s3log.claimHead(st.appId, lease.epoch).flatMap {
                              case Left(f) if f.isConditionLost =>
                                refuse(lease, s"claimHead failed under epoch ${lease.epoch} ($f)")
                                  .as(WriterResumption.NotYet)
                              case Left(failure) =>
                                IO.raiseError(
                                  failure.raised(
                                    s"claimHead of ${st.appId} under epoch ${lease.epoch}"
                                  )
                                )
                              case Right(h) if h.lastSeq > prevHead.lastSeq =>
                                // Keep `st.head` so a retried unquiesce re-detects this.
                                refuse(
                                  lease,
                                  s"canonical tail advanced beyond this runtime (HEAD lastSeq " +
                                    s"${h.lastSeq} > local ${prevHead.lastSeq}) — the failed " +
                                    "replacement shipped events; resuming would fork the log"
                                ).as(WriterResumption.LogMovedOn)
                              case Right(h) =>
                                pastDeadline.flatMap {
                                  case true =>
                                    refuse(
                                      lease,
                                      s"HEAD re-claim overshot the ${maxResumption.toSeconds}s bound"
                                    ).as(WriterResumption.NotYet)
                                  case false =>
                                    lock.permit.use { _ =>
                                      st.head.set(h) *>
                                        currentLease.set(Some(lease)) *>
                                        jobDrainGate.reopenPermanentAfterReloadFailure *>
                                        writerState.set(WriterState.Writer)
                                    } *>
                                      log(
                                        s"$operation: re-acquired S3 lease epoch ${lease.epoch} " +
                                          s"for ${st.appId} — writes resumed"
                                      ).as(WriterResumption.Resumed)
                                }
                            }
                        }
                  yield out
          }
        }

      def promote: IO[Either[PromotionFailure, Unit]] =
        handoffMutex.lock.surround {
          writerState.get
            .flatMap {
              case WriterState.Writer =>
                writePoison.check.attempt.map(_.left.map(PromotionFailure.WriterFailed(_)))
              case WriterState.Quiesced => IO.pure(Left(PromotionFailure.Quiesced))
              case WriterState.QuiescedBeforePromotion =>
                IO.pure(Left(PromotionFailure.QuiescedBeforePromotion))
              case WriterState.AwaitingPromotion =>
                leaseRefusal.flatMap {
                  case Some(refusal) => IO.pure(Left(refusal))
                  case None =>
                    IO.uncancelable { poll =>
                      poll(commitBootState).flatMap {
                        case Left(failure) => IO.pure(Left(failure))
                        case Right(()) =>
                          writerState.set(WriterState.Writer) *>
                            log("promote: the boot state is canonical — accepting writes") *>
                            poll(reconcileAccess).onCancel(
                              poisonWrites(
                                IllegalStateException("promotion was cancelled mid-reconciliation")
                              ).void
                            )
                      }
                    }
                }
            }
            .flatTap {
              case Left(failure) => log(s"promote: $failure")
              case Right(()) => IO.unit
            }
        }

      private def leaseRefusal: IO[Option[PromotionFailure]] =
        currentLease.get.map(lease =>
          Option.when(s3State.nonEmpty && lease.isEmpty)(
            PromotionFailure.NotWritten(IllegalStateException("the runtime lost its S3 lease"))
          )
        )

      // Poisoning writes makes a repeated promote report this failure.
      private def reconcileAccess: IO[Either[PromotionFailure, Unit]] =
        transactionNow(opts.commandPorts.transactionClock)
          .flatMap(AppAccessBoot.reconcile(this, opts.appAccessSettings, _))
          .attempt
          .flatMap {
            case Right(()) => promoted.complete(()).as(Right(()))
            case Left(error) => poisonWrites(error)
          }

      private def poisonWrites(error: Throwable): IO[Either[PromotionFailure, Unit]] =
        lock.permit
          .use(_ => writePoison.trip(error))
          .as(Left(PromotionFailure.WriterFailed(error)))

      def promotionStatus: IO[PromotionStatus] = writerState.get.map(_.promotionStatus)

      private[marcel] def drainJobsForStop(
          waitFor: FiniteDuration,
          holdFor: FiniteDuration,
          imminentHorizon: FiniteDuration
      ): IO[marcel.jobs.JobScheduling.DrainForStopResult] =
        import marcel.jobs.JobScheduling.DrainForStopResult

        if waitFor < Duration.Zero || holdFor <= Duration.Zero ||
          imminentHorizon < Duration.Zero
        then IO.raiseError(new IllegalArgumentException("invalid job drain durations"))
        else
          IO.uncancelable { poll =>
            for
              startedAt <- WallClock.now
              holdUntil = EpochMillis.plusSaturating(
                EpochMillis.plusSaturating(startedAt, waitFor),
                holdFor
              )
              admission <- lock.permit.use { _ =>
                writerState.get.map(_.isQuiesced).flatMap {
                  case true => IO.pure((true, Option.empty[marcel.jobs.JobDrainGate.Ticket]))
                  case false => jobDrainGate.beginTemporary(holdUntil).map(false -> _)
                }
              }
              result <- admission match
                case (true, _) => IO.pure(DrainForStopResult.Quiesced)
                // Another automatic-stop caller already owns the temporary hold. Do not extend or
                // release it, and do not misreport permanent reload quiescence; fail closed using
                // the existing Busy result even when every execution lane has already drained.
                case (false, None) =>
                  jobDrainGate.activeWorkCount.map(DrainForStopResult.Busy(_))
                case (false, Some(t)) =>
                  CatsRef.of[IO, Boolean](false).flatMap { keepClosed =>
                    poll(
                      (t.empty.get *>
                        // A cancelled request can leave after fsync/enqueue but before its S3
                        // `done` ack. The lane count is then zero while stateRef is ahead of the
                        // canonical log. Recover every ship-queue permit and KEEP the full barrier
                        // through the stable state/wake snapshot, so Ready means both execution
                        // lanes and durability ownership are quiescent. The one timeout covers both
                        // phases; a stuck ship returns Busy(0) rather than granting a false permit.
                        shipQueue.idle.use { _ =>
                          lock.permit.use { _ =>
                            jobDrainGate.ownsTemporary(t).flatMap {
                              case false => IO.pure(Option.empty[DrainForStopResult])
                              case true =>
                                stateRef.get.flatMap { state =>
                                  WallClock.now.map { now =>
                                    val nextWake =
                                      marcel.jobs.JobScheduling.stopWakeAt(
                                        state.rows.trackedJobs.pending
                                      )
                                    val imminentAt =
                                      EpochMillis.plusSaturating(now, imminentHorizon)
                                    Some(
                                      nextWake match
                                        case Some(at) if !at.isAfter(imminentAt) =>
                                          DrainForStopResult.Imminent(at)
                                        case _ => DrainForStopResult.Ready(nextWake, t.holdUntil)
                                    )
                                  }
                                }
                            }
                          }
                        })
                        .map(Some(_))
                        .timeoutTo(waitFor, IO.pure(None))
                        .attempt
                        .flatMap {
                          case Left(error) => IO.raiseError(error)
                          case Right(None) =>
                            jobDrainGate.activeWorkCount.map(DrainForStopResult.Busy(_))
                          case Right(Some(None)) => IO.pure(DrainForStopResult.Quiesced)
                          case Right(Some(Some(result))) => IO.pure(result)
                        }
                    ).flatMap { result =>
                      // Point of no return: only a fully computed Ready result keeps the permit.
                      // This runs back in the masked region, so cancellation either wins inside
                      // `poll` (cleanup reopens) or Ready wins atomically here (bounded hold).
                      result match
                        case _: DrainForStopResult.Ready => keepClosed.set(true).as(result)
                        case _ => IO.pure(result)
                    }.guarantee(
                      keepClosed.get
                        .flatMap(keep => if keep then IO.unit else jobDrainGate.releaseTemporary(t))
                    )
                  }
            yield result
          }

      private[marcel] def resetJobDrainAfterWake: IO[Boolean] =
        jobDrainGate.resetTemporaryAfterWake

      /** Keyed mutual exclusion for commands declaring a `serializationKey` (see `CommandSpec`).
        * Acquired around the WHOLE optimistic round loop — same-key commands run strictly FIFO,
        * handler body included; key-less commands never touch it.
        */
      private val keyedLocks = new KeyedLocks

      private def log(msg: String): IO[Unit] = MarcelLog.line(name, msg)

      private def logEvents(events: List[Event]): IO[Unit] =
        events.traverse_(ev => log(s"event ${describe(ev)}"))

      private def publicDraftBoundaryError(owner: String): OperationError =
        OperationError.defect(
          DefectCode.InternalEventDraft,
          s"$owner cannot emit framework-internal EventDrafts"
        )

      private def rejectInternalDraftsForAppend(owner: String, drafts: List[EventDraft]): IO[Unit] =
        if EventDraft.containsInternal(drafts) then
          val defect = publicDraftBoundaryError(owner)
          recordDefects(owner, List(defect)) *>
            IO.raiseError(new IllegalArgumentException(OperationError.diagnosticLine(defect)))
        else IO.unit

      private def rejectInternalDraftsForCommand(
          owner: String,
          drafts: List[EventDraft]
      ): Either[OperationError, Unit] =
        Either.cond(!EventDraft.containsInternal(drafts), (), publicDraftBoundaryError(owner))

      def append(draft: EventDraft, causation: Option[CausationId] = None): IO[Event] =
        appendBatch(List(draft), causation).map(_.head)

      def appendInternal(
          builders: List[EventEnvelope => Event],
          principal: JobPrincipal
      ): IO[List[Event]] =
        appendInternalWithDrafts(builders, drafts = Nil, principal = principal)

      def appendInternalWithDrafts(
          builders: List[EventEnvelope => Event],
          drafts: List[EventDraft],
          principal: JobPrincipal,
          causation: Option[CausationId] = None
      ): IO[List[Event]] =
        withJobStopAdmission(
          appendInternalWithDraftsWhen(
            _ => IO.pure(true),
            builders,
            drafts,
            principal,
            causation
          ).map(
            _.fold(
              throw new IllegalStateException("unconditional internal append condition was false")
            )(_.events)
          )
        )

      private[marcel] def appendInternalWithDraftsWhenAdmitted(
          condition: TypedDb[Any] => IO[Boolean],
          builders: List[EventEnvelope => Event],
          drafts: List[EventDraft],
          principal: JobPrincipal,
          causation: Option[CausationId] = None
      ): IO[Option[Commit]] =
        withJobStopAdmission(
          appendInternalWithDraftsWhen(condition, builders, drafts, principal, causation)
        )

      private[marcel] def appendInternalBatchWhenAdmitted[A, B](
          prepare: TypedDb[Any] => IO[Either[A, InternalBatch[B]]],
          principal: JobPrincipal,
          causation: Option[CausationId]
      ): IO[Either[A, PreparedAppend[B]]] =
        withJobStopAdmission(appendInternalBatchWhen(prepare, principal, causation))

      private def appendInternalWithDraftsWhen(
          condition: TypedDb[Any] => IO[Boolean],
          builders: List[EventEnvelope => Event],
          drafts: List[EventDraft],
          principal: JobPrincipal,
          causation: Option[CausationId]
      ): IO[Option[Commit]] =
        appendInternalBatchWhen[Unit, Unit](
          before =>
            condition(before).map(holds =>
              Either.cond(holds, InternalBatch(builders, drafts, ()), ())
            ),
          principal,
          causation
        ).flatMap {
          case Left(_) => IO.pure(None)
          case Right(PreparedAppend(_, outcome)) => IO.fromEither(outcome).map(Some(_))
        }

      private[marcel] def appendInternalBatchWhen[A, B](
          prepare: TypedDb[Any] => IO[Either[A, InternalBatch[B]]],
          principal: JobPrincipal,
          causation: Option[CausationId]
      ): IO[Either[A, PreparedAppend[B]]] =
        log(
          s"appendInternalBatchWhen causation=${causation.map(_.value).getOrElse("-")}"
        ) *>
          // Admit ahead of the writer lock; the ship fiber releases the slot once the
          // batch is durable, so the JobWorker/boot caller below also backpressures on un-shipped batches.
          withInternalAdmission { handed =>
            lock.permit
              .use { _ =>
                stateRef.get.flatMap { committed =>
                  val before = committed.rows
                  val beforeDb = committed.db
                  prepare(beforeDb).flatMap {
                    case Left(skipped) => IO.pure(Left(skipped))
                    case Right(InternalBatch(builders, drafts, prepared)) =>
                      (for
                        now <- transactionNow(opts.commandPorts.transactionClock)
                        txn <- IO.delay(newTxnId())
                        internalEvents = builders.map { build =>
                          val env =
                            EventEnvelope(newEventId(), t = now, txn = txn, causation = None)
                          build(env)
                        }
                        actor = principal match
                          case JobPrincipal.Actor(value) => value
                          case _: JobPrincipal.System => None
                        ownedStamped = stampOwnership(drafts, actor, defs)
                        resolved = substituteTempids(ownedStamped)
                        _ <- IO.fromEither(
                          scheduledScopeGrantErrors(resolved) ++
                            unhandledAppEventErrors(resolved, eventHandlerKeysByType) ++
                            unrunnableWorkErrors(
                              resolved,
                              BatchAuthor.App,
                              currentEffectTypes,
                              currentJobTypes
                            ) ++
                            effectDeliveryContractErrors(resolved, currentEffectModes) ++
                            asyncDataContractErrors(
                              resolved,
                              currentEffectDataModes,
                              currentJobDataModes
                            ) match
                            case Nil => Right(())
                            case errors => Left(new CommandRejectedError(errors))
                        )
                        draftEvents = resolved
                          .map(eventDraft =>
                            enrich(eventDraft, txn, now, causation, defs, registry, principal)
                          )
                        capturedEvents <- IO.fromEither(
                          RecordCapture
                            .enrichEvents(
                              defs,
                              before,
                              internalEvents ++ draftEvents
                            )
                            .left
                            .map(errors => new CommandRejectedError(errors))
                        )
                        initialEvents =
                          expandBuiltInEvents(
                            capturedEvents,
                            before,
                            txn,
                            now,
                            eventHandlerKeysByType,
                            principal
                          )
                        events <- IO.fromEither(
                          Cascade
                            .expand(defs, refIndex, before, initialEvents)((write, _) =>
                              enrich(write.draft, txn, now, causation, defs, registry, principal)
                            )
                            .left
                            .map(hit => new CommandRejectedError(List(hit.toOperationError)))
                        )
                        gate = asyncRowGate(principal, beforeDb)
                        _ <- IO.fromEither(
                          asyncScopeErrors(events, principal) match
                            case Nil => Right(())
                            case errors => Left(new CommandRejectedError(errors))
                        )
                        // Async writes use either the actor's current row gate or the persisted bounded
                        // system capability. Cascade-expanded rows pass through the same gate.
                        _ <- IO.fromEither(
                          WriteValidation
                            .validateAll(
                              defs,
                              opts.invariants,
                              opts.writeConstraints,
                              beforeDb,
                              events,
                              gate,
                              registry = opts.scopeRegistry
                            )
                            .left
                            .map(errors => new CommandRejectedError(errors))
                        )
                        // Ephemeral partition on the async path too: event/job handlers, crons
                        // (incl. the presence reaper) and delayed emissions can emit ephemeral mutations,
                        // and those must skip the log exactly like command-path ones. Projection + broadcast
                        // keep every event; only the append + cursor use the durable slice.
                        // Durable append + state advance + ship-queue handoff (publish1 on
                        // the ship fiber); await the ship OFF the lock before returning, so the caller
                        // (JobWorker, event/job handlers, crons, boot) only proceeds once the write is durable.
                        shipped <- commitAndShip(events, committed, handed)
                        _ <- logEvents(events)
                      yield shipped)
                        .attemptNarrow[CommandRejectedError]
                        .map(appended => Right(prepared -> appended))
                  }
                }
              }
              .handleErrorWith(refuseOnceConfirmed)
              .flatMap {
                case Left(skipped) => awaitConfirmed.as(Left(skipped))
                case Right((prepared, Left(rejected))) =>
                  awaitConfirmed *> recordDefects("async append", rejected.errors)
                    .as(Right(PreparedAppend(prepared, Left(rejected))))
                case Right((prepared, Right((_, done)))) =>
                  publishedResult(done)
                    .map(commit => Right(PreparedAppend(prepared, Right(commit))))
              }
          }

      private[marcel] def validateAsyncActor(
          principal: JobPrincipal
      ): IO[Either[String, Unit]] =
        currentDb.map(Runtime.asyncActorValidation(principal, _))

      def appendBatch(
          drafts: List[EventDraft],
          causation: Option[CausationId] = None
      ): IO[List[Event]] =
        log(
          s"appendBatch drafts=${drafts.size} causation=${causation.map(_.value).getOrElse("-")}"
        ) *>
          // Admit ahead of the writer lock; the ship fiber releases the slot on
          // ship-ack, so this batch-append path also backpressures on un-shipped batches.
          withAdmission { handed =>
            lock.permit
              .use { _ =>
                for
                  _ <- rejectInternalDraftsForAppend("appendBatch", drafts)
                  now <- transactionNow(opts.commandPorts.transactionClock)
                  txn <- IO.delay(newTxnId())
                  resolved = substituteTempids(drafts)
                  _ <- IO.fromEither(
                    scheduledScopeGrantErrors(resolved) ++
                      unhandledAppEventErrors(resolved, eventHandlerKeysByType) ++
                      unrunnableWorkErrors(
                        resolved,
                        BatchAuthor.App,
                        currentEffectTypes,
                        currentJobTypes
                      ) ++
                      effectDeliveryContractErrors(resolved, currentEffectModes) ++
                      asyncDataContractErrors(
                        resolved,
                        currentEffectDataModes,
                        currentJobDataModes
                      ) match
                      case Nil => Right(())
                      case errors => Left(new CommandRejectedError(errors))
                  )
                  draftEvents = resolved.map(eventDraft =>
                    enrich(
                      eventDraft,
                      txn,
                      now,
                      causation,
                      defs,
                      registry,
                      JobPrincipal.anonymous
                    )
                  )
                  committed <- stateRef.get
                  before = committed.rows
                  capturedEvents <- IO.fromEither(
                    RecordCapture
                      .enrichEvents(defs, before, draftEvents)
                      .left
                      .map(errors => new CommandRejectedError(errors))
                  )
                  initialEvents = expandBuiltInEvents(
                    capturedEvents,
                    before,
                    txn,
                    now,
                    eventHandlerKeysByType,
                    JobPrincipal.anonymous
                  )
                  events <- IO.fromEither(
                    Cascade
                      .expand(defs, refIndex, before, initialEvents)((write, _) =>
                        enrich(
                          write.draft,
                          txn,
                          now,
                          causation,
                          defs,
                          registry,
                          JobPrincipal.anonymous
                        )
                      )
                      .left
                      .map(hit => new CommandRejectedError(List(hit.toOperationError)))
                  )
                  _ <- IO.fromEither(
                    WriteValidation
                      .validateAll(
                        defs,
                        opts.invariants,
                        opts.writeConstraints,
                        committed.db,
                        events,
                        WriteRowGate.directAppend,
                        registry = opts.scopeRegistry
                      )
                      .left
                      .map(errors => new CommandRejectedError(errors))
                  )
                  // Ephemeral partition (see `durableSlice`): ephemeral events never reach the log on
                  // this batch-append path either; projection + broadcast keep them.
                  // Durable append + state advance + ship-queue handoff; await off
                  // the lock before returning (publish1 runs on the ship fiber).
                  shipped <- commitAndShip(events, committed, handed)
                  _ <- logEvents(events)
                yield (events, shipped._2)
              }
              .handleErrorWith(refuseOnceConfirmed)
              .flatMap { case (events, done) => done.get.rethrow.as(events) }
          }.onError { case CommandRejectedError(errors) => recordDefects("appendBatch", errors) }

      def invoke[S, A](
          handler: CommandHandler[S, AuthContext, CPorts, A, ?],
          args: A,
          actor: Option[RefTo[User]] = None,
          causation: Option[CausationId] = None,
          clientReqId: ClientReqId
      ): IO[List[Event]] =
        log(
          s"invoke handler=${handler.name.value} actor=${actor.map(_.value).getOrElse("-")} clientReqId=${clientReqId.value}"
        ) *>
          // The Left branch is the fail-closed renaming-codec guard: reject loudly, persist
          // NOTHING (the encoded map may hold an unredactable secret).
          admittedOrRefused(
            handler.name,
            redactSensitiveArgs(
              handler.name,
              encodeAsMap(args)(using handler.argsEncoder),
              handler.sensitiveArgFields,
              redactionKey
            )
          ).flatMap { argsMap =>
            def commandActor(db: TypedDb[Any]): (Option[User], AuthContext) =
              actorContext(actor, db, handler.actorRequirement)

            invokeInternal(
              name = handler.name,
              argsMap = argsMap,
              callHandle = (db, ports, commandClock, _) =>
                val (actorUser, authContext) = commandActor(db)
                Right(
                  CommandRun(
                    handler.handleOn(
                      db,
                      args,
                      actorUser,
                      ports,
                      commandClock,
                      authContext,
                      opts.readPolicy.rowReader(actorUser, db, authContext)
                    )
                  )
                )
              ,
              actor = actor,
              causation = causation,
              clientReqId = clientReqId,
              isSystemHandler = handler.system,
              overridesWritePolicy = handler.overridesWritePolicy,
              serializationKey = AppCodeFailure.contained(handler.serializationKey(args)),
              asyncPrincipal = handler.asyncPrincipal(actor),
              kind = InvocationKind.Command(db =>
                val (actorUser, authContext) = commandActor(db)
                handler.prove(args, actorUser, db.as[S], authContext).void
              )
            ).map(_.events)
          }

      def invokeByName(
          name: CommandName,
          argsJson: Json,
          actor: Option[RefTo[User]] = None,
          causation: Option[CausationId] = None,
          clientReqId: ClientReqId
      ): IO[List[Event]] =
        invokeNamed(name, argsJson, actor, causation, clientReqId, ArgsSender.Program)
          .map(_.events)

      def invokeByNameCommit(
          name: CommandName,
          argsJson: Json,
          actor: Option[RefTo[User]] = None,
          causation: Option[CausationId] = None,
          clientReqId: ClientReqId,
          sender: ArgsSender = ArgsSender.Program,
          seen: SeenForm = SeenForm.none
      ): IO[Commit] =
        invokeNamed(name, argsJson, actor, causation, clientReqId, sender, seen)
          .flatMap(wholeCommit)

      private def invokeNamed(
          name: CommandName,
          argsJson: Json,
          actor: Option[RefTo[User]],
          causation: Option[CausationId],
          clientReqId: ClientReqId,
          sender: ArgsSender,
          seen: SeenForm = SeenForm.none
      ): IO[InvokedCommand] =
        log(
          s"invokeByName name=${name.value} actor=${actor.map(_.value).getOrElse("-")} clientReqId=${clientReqId.value}"
        ) *> {
          handlersMap.get(name) match
            case None =>
              IO.raiseError(new UnknownCommandError(name))
            case Some(handler) =>
              // Same fail-closed guard as the typed path — this is where real HTTP command
              // traffic lands, so a renaming codec MUST be rejected here too, before persisting.
              admittedOrRefused(
                name,
                argsJson
                  .as[JsonObject]
                  .map(_.toMap)
                  .left
                  .map(_ =>
                    OperationErrors.fromDecodingFailure(
                      DecodingFailure("command arguments must be a JSON object", Nil)
                    )
                  )
              ).flatMap(argsMap =>
                admittedOrRefused(
                  name,
                  redactSensitiveArgs(name, argsMap, handler.sensitiveArgFields, redactionKey).left
                    .map(sender.refusalOfRawArgs(_, handler))
                )
              ).flatMap { argsMap =>
                def commandActor(db: TypedDb[Any]): (Option[User], AuthContext) =
                  actorContext(actor, db, handler.actorRequirement)
                val comparison = Option.when(seen.arguments.nonEmpty)(
                  ArgumentComparison(seen.arguments, defs, pastRows(seen))
                )

                invokeInternal(
                  name = name,
                  argsMap = argsMap,
                  callHandle = (db, ports, commandClock, mode) =>
                    val (actorUser, authContext) = commandActor(db)
                    val reader = opts.readPolicy.rowReader(actorUser, db, authContext)
                    comparison match
                      case Some(comparison) if comparison.hasPlainArguments =>
                        handler.handleCompared(
                          db,
                          argsJson,
                          actorUser,
                          ports,
                          commandClock,
                          authContext,
                          reader,
                          sender,
                          comparison,
                          mode
                        )
                      case _ =>
                        Right(
                          CommandRun(
                            handler.handleFromJson(
                              db,
                              argsJson,
                              actorUser,
                              ports,
                              commandClock,
                              authContext,
                              reader,
                              sender,
                              comparison.getOrElse(ShownRows.Unplaced)
                            )
                          )
                        )
                  ,
                  actor = actor,
                  causation = causation,
                  clientReqId = clientReqId,
                  isSystemHandler = handler.system,
                  overridesWritePolicy = handler.overridesWritePolicy,
                  serializationKey = handler.serializationKeyFromJson(argsJson),
                  asyncPrincipal = handler.asyncPrincipal(actor),
                  kind = InvocationKind.Command(db =>
                    val (actorUser, authContext) = commandActor(db)
                    handler.proveFromJson(argsJson, actorUser, db, authContext, sender).void
                  )
                )
              }
        }

      private val liveQueriesByName =
        opts.liveQueries.map(handler => handler.spec.name -> handler).toMap

      private[marcel] def admitLiveQuery(
          key: LiveQueryKey,
          subject: Option[RefTo[User]],
          db: TypedDb[Any]
      ): Either[LiveQueryFault, AdmittedLiveQuery] =
        liveQueriesByName.get(key.name).toRight(LiveQueryFault.UnknownQuery).flatMap { handler =>
          LiveQueryFault.caught {
            val (actor, authContext) = actorContext(subject, db)
            handler.admit(key, actor, authContext, db)
          }.flatten
        }

      private[marcel] def migrations: MigrationRegistry = registry

      private[marcel] def recordHistoryFailure(
          key: CoveringKey.History,
          failure: HistoryAnswerFailure
      ): IO[Unit] =
        val name = s"${key.entity.value}/${key.ref.value}"
        val stack = failure.exception.map(_.getStackTrace.take(10).mkString("\n  "))
        IO(
          incidents.record(
            kind = "history",
            name = name,
            message = failure.toString,
            detail = stack
          )
        ) *> log(s"history $name failed: $failure")

      // Call once where a refusal settles, never for a replayed one.
      private def recordDefects(name: String, errors: List[OperationError]): IO[Unit] =
        errors.traverse_ {
          // Throws record their own incident, with the stack.
          case OperationError.Defect(DefectCode.HandlerThrew | DefectCode.QueryThrew, _) => IO.unit
          case defect: OperationError.Defect =>
            IO(incidents.record(kind = "defect", name = name, message = defect.diagnosticLine)) *>
              log(s"defect name=$name ${defect.diagnosticLine}")
          case _ => IO.unit
        }

      private def admittedOrRefused[A](
          name: CommandName,
          admission: Either[OperationError, A]
      ): IO[A] = admission match
        case Right(admitted) => IO.pure(admitted)
        case Left(refusal) =>
          log(s"cmd.refused name=${name.value} error='${refusal.diagnosticLine}'") *>
            recordDefects(name.value, List(refusal)) *>
            IO.raiseError(new CommandRejectedError(List(refusal)))

      private[marcel] def recordQueryThrow(name: QueryName, error: Throwable): IO[Unit] =
        val stack = error.getStackTrace.take(10).mkString("\n  ")
        IO(
          incidents.record(
            kind = "query",
            name = name.value,
            message =
              s"${error.getClass.getSimpleName}: ${Option(error.getMessage).getOrElse("(no message)")}",
            detail = Some(stack)
          )
        ) *> log(s"query ${name.value} threw: ${error.getMessage}\n  $stack")

      def invokeQueryByName(
          name: QueryName,
          argsJson: Json,
          actor: Option[RefTo[User]] = None
      ): IO[Either[List[OperationError], Json]] =
        log(
          s"invokeQuery name=${name.value} actor=${actor.map(_.value).getOrElse("-")}"
        ) *> {
          queriesMap.get(name) match
            case None => IO.raiseError(new UnknownQueryError(name))
            case Some(query) =>
              // One snapshot and no writer lock: queries never append.
              currentDb.flatMap { db =>
                blockingAppCode {
                  val (actorUser, authContext) = actorContext(actor, db)
                  query.runFromJsonErrors(
                    db,
                    argsJson,
                    actorUser,
                    opts.commandPorts.ports,
                    authContext
                  )
                }.attempt
                  .flatMap {
                    case Right(result) =>
                      result.left.toOption.traverse_(recordDefects(name.value, _)).as(result)
                    case Left(thr) =>
                      recordQueryThrow(name, thr).as(
                        Left(
                          List(
                            OperationError.defect(
                              DefectCode.QueryThrew,
                              Option(thr.getMessage).getOrElse(thr.getClass.getSimpleName)
                            )
                          )
                        )
                      )
                  }
              }
        }

      private enum InvocationKind:
        case Command(checkReplayAccess: TypedDb[Any] => Either[List[OperationError], Unit])
        case Webhook

      /** An invocation's outcome; a command read back from the log carries no state. */
      private enum InvokedCommand(val events: List[Event]):
        case Held(commit: Commit) extends InvokedCommand(commit.events)
        case Logged(logged: List[Event]) extends InvokedCommand(logged)

      private enum InvocationEnd:
        case Committed(
            commit: Commit,
            rejection: Option[List[OperationError]],
            done: Deferred[IO, Either[Throwable, PublishedCommit]]
        )
        case Cached(cached: AcceptedCommand)

      private enum EvaluationOutcome:
        case Ended(end: InvocationEnd)
        case Stale
        case Repeat(mode: CommandRunMode)

      private type HandlerCall =
        (TypedDb[Any], CPorts, Clock, CommandRunMode) => Either[CommandRunMode, CommandRun]

      private case class HandlerResult(
          run: CommandRun,
          stagedPresence: List[(String, String)],
          evaluation: JournalEvaluation
      )

      private def invokeInternal(
          name: CommandName,
          argsMap: Map[String, Json],
          callHandle: HandlerCall,
          actor: Option[RefTo[User]],
          causation: Option[CausationId],
          clientReqId: ClientReqId,
          isSystemHandler: Boolean,
          overridesWritePolicy: Boolean,
          serializationKey: Option[String],
          asyncPrincipal: JobPrincipal,
          kind: InvocationKind
      ): IO[InvokedCommand] =
        val (convertThrows, authorizeReplay) = kind match
          case InvocationKind.Command(checkReplayAccess) =>
            (true, authorizeCommandReplay(name, clientReqId, checkReplayAccess))
          case InvocationKind.Webhook => (false, IO.unit)

        def cachedEnd(
            invocation: CommandInvocation[CPorts],
            cached: AcceptedCommand
        ): IO[InvocationEnd] =
          IO {
            invocation.recordCommitByAnotherInvocation()
            InvocationEnd.Cached(cached)
          }
        def evaluate(
            n: Int,
            invocation: CommandInvocation[CPorts],
            uploads: StoredFileUploads.Ledger,
            heldIncidents: HeldIncidents,
            mode: CommandRunMode = CommandRunMode.AsSent
        ): IO[InvocationEnd] =
          acceptedCommand(clientReqId).flatMap { accepted =>
            accepted match
              // Optimistic dedup — outside the lock. Two same-clientReqId racers may both pass
              // this and run; the authoritative re-check inside the lock lets exactly one append.
              case Some(cached) => cachedEnd(invocation, cached)
              case None =>
                for
                  // This may read commits S3 can still refuse: ours ships after them.
                  snapshot <- requireWritable *> stateRef.get
                  tracking = new TrackingDb(snapshot.db)
                  evaluated <- runHandlerBody(
                    name,
                    callHandle,
                    tracking.db,
                    invocation,
                    convertThrows,
                    uploads,
                    heldIncidents,
                    mode
                  )
                  handlerResult <- uploadDeclaredFiles(
                    name,
                    evaluated,
                    uploads,
                    convertThrows,
                    heldIncidents
                  )
                  // Keep trace IO and raises out of the writer lock.
                  attempt <- withShipAdmission { handed =>
                    lock.permit.use { _ =>
                      acceptedCommandLocked(clientReqId).flatMap { acceptedMeanwhile =>
                        acceptedMeanwhile match
                          case Some(cached) =>
                            cachedEnd(invocation, cached).map(EvaluationOutcome.Ended(_))
                          case None =>
                            stateRef.get.flatMap { current =>
                              if tracking.isStaleForCommand(current) then
                                IO.pure(EvaluationOutcome.Stale)
                              else
                                commitTail(
                                  name,
                                  argsMap,
                                  actor,
                                  causation,
                                  clientReqId,
                                  isSystemHandler,
                                  overridesWritePolicy,
                                  handlerResult.run,
                                  current,
                                  handed,
                                  handlerResult.stagedPresence,
                                  asyncPrincipal,
                                  commit =>
                                    IO(invocation.recordCommit(handlerResult.evaluation, commit)),
                                  heldIncidents
                                ).map(
                                  _.fold(EvaluationOutcome.Repeat(_), EvaluationOutcome.Ended(_))
                                )
                            }
                      }
                    }
                  }
                  _ <- opts.afterCommitAttempt
                  ended <- attempt match
                    case EvaluationOutcome.Ended(end) => IO.pure(end)
                    case EvaluationOutcome.Repeat(mode) =>
                      logRepeat(name, clientReqId) *>
                        evaluate(n, invocation, uploads, heldIncidents, mode)
                    case EvaluationOutcome.Stale =>
                      if n < Runtime.MaxOptimisticRounds then
                        log(
                          s"cmd.conflict name=${name.value} clientReqId=${clientReqId.value} " +
                            s"evaluation=$n retrying"
                        ) *> evaluate(n + 1, invocation, uploads, heldIncidents)
                      else
                        log(
                          s"cmd.conflict name=${name.value} clientReqId=${clientReqId.value} " +
                            s"evaluation=$n degrading to fully-locked run"
                        ) *> uploads
                          .converge(opts.fileStorage)(
                            withShipAdmission { handed =>
                              lock.permit
                                .use { _ =>
                                  acceptedCommandLocked(clientReqId).flatMap { acceptedMeanwhile =>
                                    acceptedMeanwhile match
                                      case Some(cached) =>
                                        cachedEnd(invocation, cached).map(LockedRound.Done(_))
                                      case None =>
                                        runFullyLocked(
                                          name,
                                          argsMap,
                                          callHandle,
                                          actor,
                                          causation,
                                          clientReqId,
                                          isSystemHandler,
                                          overridesWritePolicy,
                                          handed,
                                          invocation,
                                          convertThrows,
                                          asyncPrincipal,
                                          uploads,
                                          heldIncidents
                                        )
                                  }
                                }
                            }
                          )
                yield ended
          }
        def run: IO[InvokedCommand] =
          (
            transactionNow(opts.commandPorts.transactionClock),
            CatsRef.of[IO, List[IO[Unit]]](Nil).map(HeldIncidents(_))
          ).flatMapN { (commandInstant, heldIncidents) =>
            val invocation = CommandInvocation.of(
              name,
              opts.commandPorts,
              FrozenClock.at(commandInstant),
              msg => MarcelLog.lineSync(opts.name, msg)
            )
            StoredFileUploads.Ledger
              .scoped(inFlight, fileFields)(evaluate(1, invocation, _, heldIncidents))
              .handleErrorWith(refusal =>
                awaitConfirmed *> heldIncidents.record *> IO.raiseError(refusal)
              )
              .guarantee(traceInvocation(name, clientReqId, actor, invocation))
              .flatMap {
                case InvocationEnd.Committed(_, rejection, done) =>
                  rejection
                    .traverse_(errors => heldIncidents.hold(recordDefects(name.value, errors))) *>
                    publishedResult(done)
                      .flatTap(_ => heldIncidents.record)
                      .flatMap(finishCommitted(_, rejection))
                      .map(InvokedCommand.Held(_))
                case InvocationEnd.Cached(cached) =>
                  resolveCached(cached)
                    .flatTap(_ => heldIncidents.recordOnceConfirmed)
                    .flatMap(replayCachedCommand(_, name, argsMap, clientReqId, authorizeReplay))
              }
              // A caller that gives up must not lose the incident.
              .onCancel(heldIncidents.recordOnceConfirmed.voidError.start.void)
          }

        // The keyed lock spans the durability wait, so same-key order holds.
        keyedLocks.withPermit(serializationKey)(withJobStopAdmission(IO.defer(run)))

      /** The rejection raise, deferred to AFTER the lock releases and the trace is written. The
        * rejected command's events are already durable (commitTail persisted them); only the
        * caller-visible error leaves the locked section.
        */
      private def finishCommitted(
          commit: Commit,
          rejection: Option[List[OperationError]]
      ): IO[Commit] =
        rejection match
          case Some(errors) => IO.raiseError(new CommandRejectedError(errors))
          case None => IO.pure(commit)

      private def traceInvocation(
          name: CommandName,
          clientReqId: ClientReqId,
          actor: Option[RefTo[User]],
          invocation: CommandInvocation[CPorts]
      ): IO[Unit] =
        WallClock.now.flatMap(now =>
          invocation
            .settle(now)
            .traverse_(settled =>
              effectTraceLog.append(EffectTraceRecord.of(name, clientReqId, actor, settled))
            )
        )

      /** Raises `refusal` once S3 holds every commit that may have caused it. */
      private def refuseOnceConfirmed[A](refusal: Throwable): IO[A] =
        awaitConfirmed *> IO.raiseError(refusal)

      // The lock covers a commit that is in `stateRef` but not yet enqueued.
      private def awaitConfirmed: IO[Unit] =
        (lock.permit.use_ *> shipQueue.awaitEnqueued)
          .handleErrorWith(failure => writePoison.check *> IO.raiseError(failure))

      // One invocation's incidents, kept until S3 holds what they may describe.
      private final class HeldIncidents(records: CatsRef[IO, List[IO[Unit]]]):
        def hold(record: IO[Unit]): IO[Unit] = records.update(_ :+ record)
        def record: IO[Unit] = records.getAndSet(Nil).flatMap(_.sequence_)
        def recordOnceConfirmed: IO[Unit] =
          records.get.flatMap(held => IO.whenA(held.nonEmpty)(awaitConfirmed *> record))

      private def publishedResult(
          done: Deferred[IO, Either[Throwable, PublishedCommit]]
      ): IO[Commit] =
        done.get.rethrow.map(_.commit)

      /** The command already accepted under `id`, from memory or from the log.
        *
        * Call it without the writer lock. A log hit is confirmed under the lock, because a command
        * reaches the log just before it is registered as pending.
        */
      private def acceptedCommand(id: ClientReqId): IO[Option[AcceptedCommand]] =
        recentCommands.get.map(_.get(id)).flatMap {
          case Some(recent) => IO.pure(Some(recent))
          case None =>
            commandLog.find(id).flatMap {
              case Some(_) => lock.permit.use(_ => acceptedCommandLocked(id))
              case None => IO.pure(None)
            }
        }

      /** [[acceptedCommand]] for a caller that holds the writer lock.
        *
        * Under the lock, a logged command missing from memory was accepted, unless its append
        * failed halfway and poisoned the writer.
        */
      private def acceptedCommandLocked(id: ClientReqId): IO[Option[AcceptedCommand]] =
        recentCommands.get.map(_.get(id)).flatMap {
          case Some(recent) => IO.pure(Some(recent))
          case None =>
            writePoison.check *> commandLog.find(id).map(_.map(AcceptedCommand.Logged(_)))
        }

      private def isPublishedBy(cutoff: PublishedState, events: List[Event]): Boolean =
        events.lastOption.exists(_.envelope.id.value <= cutoff.cursor.value)

      private def resolveCached(accepted: AcceptedCommand): IO[InvokedCommand] = accepted match
        case AcceptedCommand.Settled(commit) => IO.pure(InvokedCommand.Held(commit))
        case AcceptedCommand.Pending(done, _) => publishedResult(done).map(InvokedCommand.Held(_))
        case AcceptedCommand.Logged(events) => IO.pure(InvokedCommand.Logged(events))

      private def wholeCommit(invoked: InvokedCommand): IO[Commit] = invoked match
        case InvokedCommand.Held(commit) => IO.pure(commit)
        case InvokedCommand.Logged(events) =>
          publishedState
            .flatMap(published => commandLog.rebuild(List(events), published.state))
            .flatMap(commits =>
              IO.fromOption(commits.headOption)(
                new IllegalStateException("a logged command has no events")
              )
            )

      private def authorizeCommandReplay(
          name: CommandName,
          clientReqId: ClientReqId,
          checkAccess: TypedDb[Any] => Either[List[OperationError], Unit]
      ): IO[Unit] =
        publishedRef.get.flatMap { current =>
          blockingAppCode(checkAccess(current.db))
            .handleErrorWith(thrown =>
              reportHandlerThrow(name, thrown, identity).map(error => Left(List(error)))
            )
            .flatMap {
              case Right(()) => IO.unit
              case Left(errors) =>
                val firstCode = errors.headOption.map(OperationError.code).getOrElse("-")
                log(
                  s"cmd.dedup.denied name=${name.value} clientReqId=${clientReqId.value} code=$firstCode"
                ) *> recordDefects(name.value, errors) *>
                  IO.raiseError(new CommandRejectedError(errors))
            }
        }

      private def replayCachedCommand(
          cached: InvokedCommand,
          name: CommandName,
          argsMap: Map[String, Json],
          clientReqId: ClientReqId,
          authorize: IO[Unit]
      ): IO[InvokedCommand] =
        cached.events.headOption match
          case Some(ev: Event.CommandInvoked) if ev.name == name && ev.args == argsMap =>
            authorize *> log(
              s"cmd.dedup name=${name.value} clientReqId=${clientReqId.value} events=${cached.events.size - 1}"
            )
              .as(cached)
          case Some(ev: Event.CommandRejected) if ev.name == name && ev.args == argsMap =>
            val firstCode = ev.errors.headOption.map(OperationError.code).getOrElse("-")
            authorize *> log(
              s"cmd.dedup.rejected name=${name.value} clientReqId=${clientReqId.value} code=$firstCode"
            ) *>
              IO.raiseError(new CommandRejectedError(ev.errors))
          case Some(_) =>
            val conflict = OperationError.defect(
              DefectCode.ClientReqIdConflict,
              s"clientReqId '${clientReqId.value}' was already used with a different command/args"
            )
            recordDefects(name.value, List(conflict)) *>
              IO.raiseError(new CommandRejectedError(List(conflict)))

          case None =>
            IO.raiseError(
              new RuntimeException(s"corrupt clientReqId index entry for ${clientReqId.value}")
            )

      private def asyncRowGate(principal: JobPrincipal, before: TypedDb[Any]): WriteRowGate =
        principal match
          case JobPrincipal.Actor(Some(actorRef)) =>
            actorUsability(actorRef, before) match
              case ActorUsability.Usable =>
                val (admittedActor, authContext) = actorContext(Some(actorRef), before)
                opts.writePolicy.gate(admittedActor, authContext)
              case ActorUsability.Inactive => WriteRowGate.inactiveActor(actorRef)
              case ActorUsability.NotAdmitted => WriteRowGate.notAdmittedActor(actorRef)
              case ActorUsability.Missing => WriteRowGate.missingActor(actorRef)
          case JobPrincipal.Actor(None) =>
            opts.writePolicy.gate(None, actorContext(None, before)._2)
          case JobPrincipal.System(scope) => WriteRowGate.bounded(scope)

      /** The AuthContext describes the admitted actor, never an unadmitted User. */
      private def actorContext(
          actor: Option[RefTo[User]],
          db: TypedDb[Any],
          requirement: ActorRequirement = ActorRequirement.AdmittedMember
      ): (Option[User], AuthContext) =
        given TypedDb[Any] = db
        val admitted = actor.flatMap(AdmittedUsers.find(_))
        val user = requirement match
          case ActorRequirement.AdmittedMember => admitted
          case ActorRequirement.SignedInUser => actor.flatMap(Users.find(_))
        (user, opts.readPolicy.buildAuthContextForAdmitted(admitted, db))

      private def reportHandlerThrow(
          name: CommandName,
          thrown: Throwable,
          recordWith: IO[Unit] => IO[Unit]
      ): IO[OperationError] =
        val stack = thrown.getStackTrace.take(10).mkString("\n  ")
        val message = Option(thrown.getMessage).getOrElse("(no message)")
        val diagnostic = s"${thrown.getClass.getSimpleName}: $message"
        recordWith(
          IO(
            incidents.record(
              kind = "handler",
              name = name.value,
              message = diagnostic,
              detail = Some(stack)
            )
          )
        ) *> log(
          s"cmd.threw name=${name.value} ${thrown.getClass.getName}: $message\n  $stack"
        ).as(
          OperationError.defect(
            DefectCode.HandlerThrew,
            s"Handler '${name.value}' failed: $diagnostic"
          )
        )

      // Each run is an evaluation of its own, so a discarded one stages nothing.
      private def runHandlerBody(
          name: CommandName,
          callHandle: HandlerCall,
          db: TypedDb[Any],
          invocation: CommandInvocation[CPorts],
          convertThrows: Boolean,
          uploads: StoredFileUploads.Ledger,
          heldIncidents: HeldIncidents,
          mode: CommandRunMode
      ): IO[HandlerResult] =
        mode.tailRecM { mode =>
          IO(invocation.startEvaluation()).flatMap { (evaluation, ports) =>
            blockingAppCode {
              val (ran, stagedPresence) = marcel.effects.PresenceStaging.scope(
                uploads
                  .evaluate(callHandle(db, ports, invocation.clock, mode))(
                    _.toOption.flatMap(_.outcome.toOption).getOrElse(Nil)
                  )
                  .fold(refusal => mode.refused(List(refusal.toOperationError)), identity)
              )
              ran.map(HandlerResult(_, stagedPresence, evaluation))
            }.handleErrorWith { thrown =>
              reportHandlerThrow(name, thrown, heldIncidents.hold).flatMap { error =>
                if convertThrows then
                  IO.pure(mode.refused(List(error)).map(HandlerResult(_, Nil, evaluation)))
                else IO.raiseError(thrown)
              }
            }
          }
        }

      private def uploadDeclaredFiles(
          name: CommandName,
          evaluated: HandlerResult,
          uploads: StoredFileUploads.Ledger,
          convertThrows: Boolean,
          heldIncidents: HeldIncidents
      ): IO[HandlerResult] =
        evaluated.run.outcome match
          case Left(_) => IO.pure(evaluated)
          case Right(drafts) =>
            uploads.perform(drafts, opts.fileStorage).flatMap {
              case Right(rest) =>
                IO.pure(evaluated.copy(run = evaluated.run.copy(outcome = Right(rest))))
              case Left(failure) => uploadRefused(name, failure, convertThrows, heldIncidents)
            }

      private def uploadRefused[A](
          name: CommandName,
          refusal: StoredFileUploads.Refusal,
          convertThrows: Boolean,
          heldIncidents: HeldIncidents
      ): IO[A] =
        val error = refusal.toOperationError
        log(s"cmd.upload_refused name=${name.value} ${OperationError.diagnosticLine(error)}") *>
          heldIncidents.hold(recordDefects(name.value, List(error))) *>
          IO.raiseError(
            if convertThrows then new CommandRejectedError(List(error))
            else new IllegalStateException(OperationError.diagnosticLine(error))
          )

      // Requires the writer lock.
      private def runFullyLocked(
          name: CommandName,
          argsMap: Map[String, Json],
          callHandle: HandlerCall,
          actor: Option[RefTo[User]],
          causation: Option[CausationId],
          clientReqId: ClientReqId,
          isSystemHandler: Boolean,
          overridesWritePolicy: Boolean,
          handed: CatsRef[IO, Boolean],
          invocation: CommandInvocation[CPorts],
          convertThrows: Boolean,
          asyncPrincipal: JobPrincipal,
          uploads: StoredFileUploads.Ledger,
          heldIncidents: HeldIncidents,
          mode: CommandRunMode = CommandRunMode.AsSent
      ): IO[LockedRound[InvocationEnd]] =
        stateRef.get.flatMap { before =>
          runHandlerBody(
            name,
            callHandle,
            before.db,
            invocation,
            convertThrows,
            uploads,
            heldIncidents,
            mode
          )
            .flatMap { evaluated =>
              evaluated.run.outcome.traverse(uploads.committable) match
                case None =>
                  IO.pure(
                    LockedRound.Unwritten(
                      evaluated.run.outcome.getOrElse(Nil),
                      uploadRefused(name, _, convertThrows, heldIncidents)
                    )
                  )
                case Some(outcome) =>
                  commitTail(
                    name,
                    argsMap,
                    actor,
                    causation,
                    clientReqId,
                    isSystemHandler,
                    overridesWritePolicy,
                    evaluated.run.copy(outcome = outcome),
                    before,
                    handed,
                    evaluated.stagedPresence,
                    asyncPrincipal,
                    commit => IO(invocation.recordCommit(evaluated.evaluation, commit)),
                    heldIncidents
                  ).flatMap {
                    case Right(end) => IO.pure(LockedRound.Done(end))
                    case Left(mode) =>
                      logRepeat(name, clientReqId) *> runFullyLocked(
                        name,
                        argsMap,
                        callHandle,
                        actor,
                        causation,
                        clientReqId,
                        isSystemHandler,
                        overridesWritePolicy,
                        handed,
                        invocation,
                        convertThrows,
                        asyncPrincipal,
                        uploads,
                        heldIncidents,
                        mode
                      )
                  }
            }
        }

      // Under the writer lock. `Left` wrote nothing and says how to run again.
      private def commitTail(
          name: CommandName,
          argsMap: Map[String, Json],
          actor: Option[RefTo[User]],
          causation: Option[CausationId],
          clientReqId: ClientReqId,
          isSystemHandler: Boolean,
          overridesWritePolicy: Boolean,
          run: CommandRun,
          committed: CommittedState,
          handed: CatsRef[IO, Boolean],
          stagedPresence: List[(String, String)],
          asyncPrincipal: JobPrincipal,
          onCommit: Commit => IO[Unit],
          heldIncidents: HeldIncidents
      ): IO[Either[CommandRunMode, InvocationEnd]] =
        for
          now <- transactionNow(opts.commandPorts.transactionClock)
          txn <- IO.delay(newTxnId())
          cmdId = newEventId()
          // The "final outcome" — rejection if either the handler returned Left, or structural
          // validation passed but a uniqueness constraint was violated. Uniqueness is enforced
          // *after* the structural check so that the rejected event we persist is well-formed
          // by every other rule.
          finalOutcome <- run.outcome match
            case Left(errors) =>
              val rejEv: Event = Event.CommandRejected(
                EventEnvelope(cmdId, now, txn, causation),
                name,
                argsMap,
                actor,
                errors,
                clientReqId
              )
              IO.pure(
                (
                  List[Event](rejEv),
                  Some(errors): Option[List[OperationError]],
                  Nil: List[(String, String)]
                )
              )
            case Right(drafts) =>
              val before = committed.rows
              val beforeDb = committed.db
              // The row gate binds the app's declared write policy to THIS invocation's
              // principal. System handlers (framework auth) and `overridesWritePolicy` commands
              // run with row checks off; the latter still routes scope grants through the
              // declared scopes rule. Applied after cascade expansion so cascaded child events
              // are judged against the ROOT actor — deleting a parent can't launder privileges
              // over child rows the actor couldn't touch directly.
              val rowGate =
                if isSystemHandler then WriteRowGate.system
                else
                  val (admittedActor, authContext) =
                    actorContext(actor, beforeDb)
                  opts.writePolicy.gate(
                    admittedActor,
                    authContext,
                    skipRowChecks = overridesWritePolicy
                  )
              // Stamp the @ownedBy owner field on creates BEFORE tempid substitution and
              // enrichment: the input shape cannot carry the owner (macro-excluded), so the
              // framework injects the txn actor here — the persisted EntityCreated data is what
              // replay projects, no actor needed at projection time.
              val ownedStamped = stampOwnership(drafts, actor, defs)
              val publicDrafts = dropDuplicatePublicCronDrafts(ownedStamped, before)
              // Resolve tempids once and keep the mint map for staged presence registrations.
              val (resolved, mints) = substituteTempidsWithMints(publicDrafts)
              val cascadeResult: Either[List[OperationError], List[Event]] =
                rejectInternalDraftsForCommand(s"command handler '${name.value}'", drafts).left
                  .map(List(_))
                  .flatMap { _ =>
                    val cmdEv: Event = Event.CommandInvoked(
                      EventEnvelope(cmdId, now, txn, causation),
                      name,
                      argsMap,
                      actor,
                      clientReqId,
                      run.compared
                    )
                    val scheduledErrors =
                      scheduledScopeGrantErrors(resolved) ++
                        unhandledAppEventErrors(resolved, eventHandlerKeysByType) ++
                        unrunnableWorkErrors(
                          resolved,
                          if isSystemHandler then BatchAuthor.SystemCommand else BatchAuthor.App,
                          currentEffectTypes,
                          currentJobTypes
                        ) ++
                        effectDeliveryContractErrors(resolved, currentEffectModes) ++
                        asyncDataContractErrors(
                          resolved,
                          currentEffectDataModes,
                          currentJobDataModes
                        ) ++
                        authorizeScheduledDrafts(resolved, rowGate, beforeDb, defs, refIndex)
                    if scheduledErrors.nonEmpty then Left(scheduledErrors)
                    else
                      val conseq = resolved.map(d =>
                        enrich(
                          d,
                          txn,
                          now,
                          causation = Some(CausationId(cmdId.value)),
                          defs,
                          registry,
                          asyncPrincipal
                        )
                      )
                      RecordCapture
                        .enrichEvents(
                          defs,
                          before,
                          cmdEv :: conseq
                        )
                        .flatMap { captured =>
                          val originalAll =
                            expandBuiltInEvents(
                              captured,
                              before,
                              txn,
                              now,
                              eventHandlerKeysByType,
                              asyncPrincipal
                            )
                          Cascade
                            .expand(defs, refIndex, before, originalAll)((write, _) =>
                              enrich(
                                write.draft,
                                txn,
                                now,
                                causation = Some(CausationId(cmdId.value)),
                                defs,
                                registry,
                                asyncPrincipal
                              )
                            )
                            .left
                            .map(hit => List(hit.toOperationError))
                        }
                  }
              val combined: Either[List[OperationError], List[Event]] = cascadeResult
                .flatMap { all =>
                  asyncScopeErrors(all, asyncPrincipal) match
                    case errors if errors.nonEmpty => Left(errors)
                    case _ =>
                      WriteValidation
                        .validateAll(
                          defs,
                          opts.invariants,
                          opts.writeConstraints,
                          beforeDb,
                          all,
                          rowGate,
                          allowSystemEntities = isSystemHandler,
                          registry = opts.scopeRegistry
                        )
                        .map(_ => all)
                }
              IO.pure(combined).map {
                case Right(all) =>
                  val resolved = stagedPresence.map { (secret, subject) =>
                    (secret, mints.get(subject).map(_.value).getOrElse(subject))
                  }
                  (all, None: Option[List[OperationError]], resolved)
                case Left(errors) =>
                  val rejEv: Event = Event.CommandRejected(
                    EventEnvelope(cmdId, now, txn, causation),
                    name,
                    argsMap,
                    actor,
                    errors,
                    clientReqId
                  )
                  (List[Event](rejEv), Some(errors), Nil)
              }
          (events, finalErr, presenceToApply) = finalOutcome
          // Mask through dedup registration so resends find the handoff.
          refusedByCommit = finalErr.filter(_ => run.outcome.isRight)
          shipped <- refusedByCommit.fold(Right(run))(run.mode.refused).traverse { _ =>
            commitAndShip(events, committed, handed, onCommit)
              .onError { case refused: CommandRejectedError =>
                heldIncidents.hold(recordDefects(name.value, refused.errors))
              }
              .flatTap { (_, done) =>
                // Register presence before a duplicate can return.
                IO.whenA(presenceToApply.nonEmpty)(
                  IO(presenceToApply.foreach { (secret, subject) =>
                    marcel.effects.PresenceRegistry.register(secret, subject, now)
                  })
                ) *> recentCommands.update(
                  _.register(clientReqId, AcceptedCommand.Pending(done, actor))
                )
              }
              .uncancelable
          }
          _ <- shipped.traverse_(_ => logEnd(name, actor, finalErr, events))
        yield shipped.map((commit, done) => InvocationEnd.Committed(commit, finalErr, done))

      private def logEnd(
          name: CommandName,
          actor: Option[RefTo[User]],
          rejection: Option[List[OperationError]],
          events: List[Event]
      ): IO[Unit] =
        val actorId = actor.map(_.value).getOrElse("-")
        rejection match
          case Some(errors) =>
            val reasons = errors.map(OperationError.diagnosticLine).mkString("; ")
            log(s"cmd.rejected name=${name.value} actor=$actorId errors='$reasons'")
          case None =>
            log(s"cmd.invoked name=${name.value} actor=$actorId events=${events.size - 1}") *>
              logEvents(events.tail)

      private def logRepeat(name: CommandName, clientReqId: ClientReqId): IO[Unit] =
        log(s"cmd.newer_values_refused name=${name.value} clientReqId=${clientReqId.value}")

      /** True when the event mutates a row of an `@ephemeral` entity — the events the durable log
        * must skip. Non-entity events (CommandInvoked/Rejected, effects, app events, jobs, scope
        * grants) are never themselves ephemeral; the ephemeral-only-command case (dropping the
        * CommandInvoked) is decided in `commitTail` from the consequence set.
        */
      private def isEphemeralEvent(ev: Event): Boolean = ev match
        case Event.EntityCreated(_, entity, _, _, _) => isEphemeralEntity(entity)
        case Event.FieldUpdated(_, entity, _, _, _, _) => isEphemeralEntity(entity)
        case Event.EntityDeleted(_, entity, _, _) => isEphemeralEntity(entity)
        case _ => false

      private def isEphemeralEntity(entity: EntityName): Boolean =
        defs.get(entity).exists(_.ephemeral)

      /** The command-bookkeeping envelopes (not a consequence of the command). Used to isolate the
        * consequence set when deciding whether a whole command is ephemeral-only.
        */
      private def isCommandEnvelope(ev: Event): Boolean = ev match
        case _: Event.CommandInvoked => true
        case _: Event.CommandRejected => true
        case _ => false

      // Take the slot before the writer lock; an enqueued commit keeps it.
      private def withAdmission[A](body: CatsRef[IO, Boolean] => IO[A]): IO[A] =
        withJobStopAdmission(withShipAdmission(body))

      private def withJobStopAdmission[A](body: IO[A]): IO[A] =
        IO.uncancelable { poll =>
          jobDrainGate.tryEnterWrite.flatMap {
            case marcel.jobs.JobDrainGate.Admission.Accepted =>
              poll(body).guarantee(jobDrainGate.leaveWrite)
            case marcel.jobs.JobDrainGate.Admission.TemporarilyClosed =>
              IO.raiseError(Runtime.StopDrainingException)
            case marcel.jobs.JobDrainGate.Admission.PermanentlyClosed =>
              IO.raiseError(Runtime.QuiescedException)
          }
        }

      /** Job lifecycle writes belong to lanes already counted by the drain gate. They must remain
        * writable while a temporary stop drain waits, or those lanes could never persist outcomes
        * and reach zero. Claims carry the stricter gate condition inside the writer lock.
        */
      private def withInternalAdmission[A](body: CatsRef[IO, Boolean] => IO[A]): IO[A] =
        withShipAdmission(body)

      private def withShipAdmission[A](body: CatsRef[IO, Boolean] => IO[A]): IO[A] =
        requireWritable *> CatsRef.of[IO, Boolean](false).flatMap { handed =>
          IO.bracketFull { poll =>
            shipQueue.admit(
              poll,
              opts.beforeShipQueueAdmission,
              opts.afterRawShipQueueAdmission
            )
          }(_ => opts.afterShipQueueAdmission *> body(handed))((_, _) =>
            handed.get.flatMap(h => if h then IO.unit else shipQueue.release)
          )
        }

      private def requireWritable: IO[Unit] =
        writePoison.check *>
          writerState.get.flatMap(_.writeRefusal.fold(IO.unit)(IO.raiseError))

      /** Per-commit temporal-rule reconcile. Re-evaluates ONLY the rows the commit touched (its
        * entity events), diffs desired timers against the temporal jobs already on those rows, and
        * returns the `JobRequested`/`JobCancelled` events to fold into the same commit. Reconcile
        * events only touch `TrackedJob`, never entity rows, so one pass suffices — no fixpoint.
        * Zero cost (returns `Nil` before any projection scan) when the app declares no temporal
        * rules.
        */
      private def temporalReconcileEvents(
          after: RawDb,
          commitEvents: List[Event],
          txn: TxnId,
          now: Instant
      ): List[Event] =
        val touched: Set[Ref] = commitEvents.collect {
          case e: Event.EntityCreated => e.ref
          case e: Event.FieldUpdated => e.ref
          case e: Event.EntityDeleted => e.ref
        }.toSet
        if touched.isEmpty then Nil
        else
          val desired = TemporalRules.desired(opts.temporalRules, after, Some(touched))
          val jobs = after.temporalJobsFor(touched)
          val (toSchedule, toCancel) = TemporalRules.diff(desired, jobs)
          toSchedule.map(d =>
            temporalScheduleEvent(
              d,
              txn,
              now
            )
          ) ++
            toCancel.map(jobCancelledEvent(_, "temporal-reconcile", txn, now))

      // Requires the writer lock and one admission permit.
      private def commitAndShip(
          events0: List[Event],
          committed: CommittedState,
          handed: CatsRef[IO, Boolean],
          // Runs at ship handoff so a cancelled caller still traces it.
          onCommit: Commit => IO[Unit] = _ => IO.unit
      ): IO[(Commit, Deferred[IO, Either[Throwable, PublishedCommit]])] =
        val before = committed.rows
        val afterBase = events0.foldLeft(before)(Projection.applyEvent(_, _, defs, registry))
        // Temporal reconciliation must share its trigger's publication.
        val reconcile =
          if opts.temporalRules.isEmpty || events0.isEmpty then Nil
          else
            val head = events0.head.envelope
            temporalReconcileEvents(afterBase, events0, head.txn, head.t)
        val events = if reconcile.isEmpty then events0 else events0 ++ reconcile
        val after = storedEntities.asCommitted(
          reconcile.foldLeft(afterBase)(Projection.applyEvent(_, _, defs, registry))
        )
        val durable = NonEmptyList.fromList(durableSlice(events))
        // This check is under the writer lock and fences BOTH durable and ephemeral-only commits.
        // An already-admitted heartbeat may lose the lock race to a background ship poison; it
        // must not advance in-memory state or publish after that linearization point.
        writePoison.check *> refuseTooDeep(durable) *> (durable match
          case None =>
            val next = committed.advance(after, Nil)
            val commit = Commit.between(events, committed, next)
            (stateRef.set(next) *>
              shipQueue
                .enqueueLive(commit)
                .flatMap(done =>
                  handed.set(true) *> onCommit(commit).as((commit, done))
                )).uncancelable
          case Some(durableEvents) =>
            // Once SQLite append/fsync begins, cancellation cannot strand the durable local log
            // between fsync and the state/ship-queue handoff. The caller's pre-lock backpressure
            // admission remains cancelable; masking starts only at the irreversible append.
            commandLog
              .append(durableEvents)
              .flatMap { range =>
                opts.beforeShipQueueHandoff *> {
                  // Shipping a wrong range would corrupt the S3 log silently.
                  val logged = range match
                    case Some((firstSeq, lastSeq))
                        if lastSeq - firstSeq + 1 == durableEvents.size =>
                      LoggedEvents(firstSeq, durableEvents)
                    case _ =>
                      throw new IllegalStateException(
                        s"writer.append returned seq range $range for ${durableEvents.size} events"
                      )
                  val next = committed.advance(after, durableEvents.toList)
                  val commit = Commit.between(events, committed, next)
                  // Enqueue transfers the caller's permit to the ship fiber.
                  stateRef.set(next) *>
                    shipQueue
                      .enqueue(logged, commit)
                      .flatMap(d => handed.set(true) *> onCommit(commit).as((commit, d)))
                }
              }
              // From the first EventStore.append instruction through state + queue handoff,
              // every error has ambiguous durability. Trip directly while still holding the
              // writer lock; using the background callback here would re-enter the same lock.
              .handleErrorWith(error => writePoison.trip(error) *> IO.raiseError(error))
              .uncancelable)

      // A failed append would stop the writer.
      private def refuseTooDeep(events: Option[NonEmptyList[Event]]): IO[Unit] =
        events
          .flatMap(_.find(event => !EventStore.canHold(event)))
          .traverse_(event =>
            IO.raiseError(
              new CommandRejectedError(
                List(
                  OperationError.defect(
                    DefectCode.EventNestedTooDeep,
                    s"a ${event.productPrefix} event holds JSON nested deeper than " +
                      s"${EventStore.MaxLevels} levels"
                  )
                )
              )
            )
          )

      // A rejection stays whole, for the audit.
      private def durableSlice(events: List[Event]): List[Event] =
        if events.exists {
            case _: Event.CommandRejected => true
            case _ => false
          }
        then events
        else
          val consequences = events.filterNot(isCommandEnvelope)
          if consequences.nonEmpty && consequences.forall(isEphemeralEvent) then Nil
          else events.filterNot(isEphemeralEvent)

      def isSystemCommand(name: CommandName): Boolean =
        handlersMap.get(name).exists(_.system)

      private[marcel] def commandByName(name: CommandName): Option[CommandSpec[?, ?, ?, ?]] =
        handlersMap.get(name)

      def webhookByName(name: WebhookName): Option[WebhookHandler[?, ?]] =
        webhooksMap.get(name)

      def invokeWebhook(
          name: WebhookName,
          request: WebhookRequest,
          clientReqId: ClientReqId
      ): IO[List[Event]] =
        webhooksMap.get(name) match
          case None => IO.raiseError(UnknownWebhookError(name))
          case Some(webhook) =>
            // Persist the delivery body as the command args: it is the external fact the log
            // records (audit + what replay explains), and args equality is what dedupe replay
            // checks. A body that `bodyJson` refuses is stored as a JSON string.
            val argsMap = Map(
              "body" -> request.bodyJson.toOption.getOrElse(Json.fromString(request.bodyString))
            )
            log(s"invokeWebhook name=${name.value} clientReqId=${clientReqId.value}") *>
              invokeInternal(
                name = CommandName(s"__webhook.${name.value}"),
                argsMap = argsMap,
                callHandle =
                  (db, ports, _, _) => Right(CommandRun(webhook.handleOn(db, request, ports))),
                actor = None,
                causation = None,
                clientReqId = clientReqId,
                isSystemHandler = false,
                overridesWritePolicy = true,
                // Serialize same-delivery races: a provider redelivery that arrives while the
                // first request is still in flight would otherwise pass the optimistic dedupe
                // check and run the handler a second time (the log stays single-append either
                // way — the in-lock recheck guarantees that — but inline `ReadEffect` calls
                // would fire twice). Keyed FIFO makes the second wait and replay the first
                // commit without running the handler. Deliveries without a dedupeKey carry a
                // fresh UUID, so the key never contends there.
                serializationKey = Some(clientReqId.value),
                asyncPrincipal =
                  JobPrincipal.System(AppCodeFailure.contained(webhook.asyncWriteScope)),
                kind = InvocationKind.Webhook
              ).map(_.events)

      private[marcel] def state: IO[RawDb] = publishedState.map(_.rows)

      private[marcel] def writerRowsIfWritable: IO[Option[RawDb]] =
        (writerState.get, currentLease.get, writePoison.check.attempt).flatMapN {
          (current, lease, poison) =>
            val hasLease = s3State.isEmpty || lease.nonEmpty
            if current != WriterState.Writer || !hasLease || poison.isLeft then IO.pure(None)
            else stateRef.get.map(committed => Some(committed.rows))
        }

      private[marcel] def uploadsInFlight: StoredFileUploads.InFlight = inFlight

      private[marcel] val fileFields: StoredFileUploads.FileFields =
        StoredFileUploads.FileFields.of(defs.values)

      def currentDb: IO[TypedDb[Any]] = publishedState.map(_.db)

      private[marcel] def settledDb: IO[TypedDb[Any]] =
        requireWritable *> opts.beforeShipQueueAdmission *> shipQueue.settled(currentDb)

      private[marcel] def writerDb: IO[TypedDb[Any]] = stateRef.get.map(_.db)

      private[marcel] def activeJobsSnapshot
          : IO[(Map[RefTo[TrackedJob], TrackedJob], EventId, Long)] = activeJobsRef.get

      private[marcel] def awaitFatalWriteFailure: IO[Throwable] = writePoison.await

      def snapshot: IO[(RawDb, EventId)] =
        publishedState.map(state => (state.rows, state.cursor))

      private[marcel] def publishedState: IO[PublishedState] = publishedRef.get

      private[marcel] def commandRecovery(
          ids: Set[ClientReqId],
          actor: RefTo[User],
          cutoff: PublishedState
      ): IO[Map[ClientReqId, CommandRecoveryDecision]] =
        for
          recent <- recentCommands.get
          (held, others) = ids.toList.partitionMap(id => recent.get(id).map(id -> _).toLeft(id))
          logged <- others.traverse(id => commandLog.find(id).map(_.map(id -> _)))
          fromLog <- recoverLogged(logged.flatten, actor, cutoff)
        yield held
          .flatMap((id, command) => recoverHeld(command, actor, cutoff).map(id -> _))
          .toMap ++ fromLog

      private def recoverHeld(
          command: AcceptedCommand.Pending | AcceptedCommand.Settled,
          actor: RefTo[User],
          cutoff: PublishedState
      ): Option[CommandRecoveryDecision] = command match
        case AcceptedCommand.Pending(_, owner) =>
          Option.when(owner.contains(actor))(CommandRecoveryDecision.AwaitingPublication)
        case AcceptedCommand.Settled(commit) =>
          Option
            .when(commit.cursor != commit.baseCursor)(commit)
            .flatMap(CommandRecoveryDecision.ownedBy(_, actor))
            .map { decision =>
              if !cutoff.includes(commit) then CommandRecoveryDecision.AwaitingPublication
              else
                decision match
                  case CommandRecoveryDecision.Applied(applied) =>
                    val canonical = durableSlice(applied.events)
                    if canonical.size == applied.events.size then decision
                    else
                      CommandRecoveryDecision.Applied(
                        applied.copy(
                          events = canonical,
                          after = project(applied.before, canonical)
                        )
                      )
                  case _ => decision
            }

      // One replay rebuilds every applied command.
      private def recoverLogged(
          commands: List[(ClientReqId, List[Event])],
          actor: RefTo[User],
          cutoff: PublishedState
      ): IO[Map[ClientReqId, CommandRecoveryDecision]] =
        val (decided, applied) = commands
          .flatMap { (id, events) =>
            val isPublished = isPublishedBy(cutoff, events)
            events.headOption.collect {
              case invoked: Event.CommandInvoked if invoked.actor.contains(actor) =>
                if isPublished then Right(id -> events)
                else Left(id -> CommandRecoveryDecision.AwaitingPublication)
              case rejected: Event.CommandRejected if rejected.actor.contains(actor) =>
                if isPublished then Left(id -> CommandRecoveryDecision.Rejected(rejected.errors))
                else Left(id -> CommandRecoveryDecision.AwaitingPublication)
            }
          }
          .partitionMap(identity)
        commandLog.rebuild(applied.map((_, events) => events), cutoff.state).map { commits =>
          val commitByEvents = commits.map(commit => commit.events -> commit).toMap
          decided.toMap ++ applied.flatMap((id, events) =>
            commitByEvents.get(events).map(id -> CommandRecoveryDecision.Applied(_))
          )
        }

      def stateAt(at: EventId): IO[RawDb] =
        // UUIDv7 event ids sort lexicographically in time order (same invariant the `?since=`
        // catch-up relies on), so a string `<=` selects the prefix up to and including `at`.
        publishedState.flatMap { current =>
          // Common case: the as-of point is at/after the latest event (e.g. the user clicked a
          // recent event) — that's just the live projection, no full re-read/re-fold needed.
          if at.value >= current.cursor.value then IO.pure(current.rows)
          else
            writer.readAll.map { events =>
              Projection.projectAll(events.filter(_.envelope.id.value <= at.value), defs, registry)
            }
        }

      def eventsSince(cursor: EventId): IO[Option[List[Event]]] =
        // Durable-log readers must wait for canonical upload.
        durableCursor.get.flatMap { dc =>
          writer.eventsSince(cursor).map(_.map(_.filter(_.envelope.id.value <= dc.value)))
        }

      private[marcel] def recordHistoryEvents[E](
          entityDef: EntityDef[E],
          ref: RefTo[E],
          cursor: EventId
      ): IO[List[Event]] =
        writer.readRecordHistory(entityDef, ref, cursor)

      private[marcel] def durableEventPage(
          query: Runtime.OperatorEventLogQuery
      ): IO[Runtime.OperatorEventLogResponse] =
        durableCursor.get.flatMap(writer.readAdminPage(_, query)).map { page =>
          val events = page.map(Runtime.OperatorEventRow.apply)
          val nextCursor = query.filter match
            case _: Runtime.OperatorEventFilter.Tail if events.size == query.limit =>
              events.lastOption.map(_.seq)
            case _ => None
          Runtime.OperatorEventLogResponse(events, nextCursor)
        }

      private[marcel] def operatorStats: IO[Runtime.OperatorStatsResponse] =
        for
          eventCount <- eventCountRef.get
          dbBytes <- IO.blocking(
            if Files.exists(opts.dbPath) then Files.size(opts.dbPath)
            else 0L
          )
        yield Runtime.OperatorStatsResponse(eventCount, dbBytes)

      private[marcel] def operatorEffectTraces(
          limit: EffectTraceTailLimit
      ): IO[List[EffectTraceLine]] =
        effectTraceLog.tail(limit)

      private[marcel] def operatorEntityRows(
          appDefs: Map[EntityName, EntityDef[?]],
          entity: EntityName,
          at: Option[EventId],
          query: OperatorEntityRowsQuery
      ): IO[Option[OperatorEntityRowsResponse]] =
        appDefs.get(entity).filter(!_.system) match
          case None => IO.pure(None)
          case Some(_) =>
            snapshot
              .flatMap { case (durableDb, durableCursor) =>
                at match
                  case Some(asOf) if asOf.value < durableCursor.value => stateAt(asOf)
                  case _ => IO.pure(durableDb)
              }
              .map(db =>
                Some(OperatorEntityRowsResponse.window(db.getOrElse(entity, Map.empty), query))
              )

      private[marcel] def project(before: RawDb, events: List[Event]): RawDb =
        events.foldLeft(before)(Projection.applyEvent(_, _, defs, registry))

      def viewState(lens: Lens): IO[RawDb] =
        state.map(Lens.view(_, lens))

      def subscribe(maxQueued: Int = 32): Resource[IO, Stream[IO, Commit]] =
        subscribePublished(maxQueued).map(_.map(_.commit))

      private[marcel] def subscribePublished(
          maxQueued: Int = 32
      ): Resource[IO, Stream[IO, PublishedCommit]] =
        topic.subscribeAwait(maxQueued)

  private[marcel] def appliedMigrationNames(db: RawDb): Set[String] =
    val definition = MarcelEntity.of[MigrationRecord]
    db.get(definition.name)
      .map(
        _.values
          .map { fields =>
            definition.decoder.decodeJson(Json.fromFields(fields)) match
              case Right(record) => record.name
              case Left(error) =>
                throw IllegalStateException(s"invalid MigrationRecord marker: ${error.getMessage}")
          }
          .toSet
      )
      .getOrElse(Set.empty)

  /** Integrity check fired at boot: every name in `MigrationRecord.all` on the replayed db must
    * still be declared in `AppMain.migrations`. Migrations are immutable once shipped — deleting
    * one breaks replay determinism (the version derivation shifts under existing events). Surface
    * this loud rather than letting projection produce silently-wrong data.
    */
  private[marcel] def assertNoMissingMigrations(
      db: RawDb,
      declared: List[Migration[?]]
  ): IO[Unit] =
    val recorded = appliedMigrationNames(db)
    val declaredNames = declared.map(_.name).toSet
    val missing = (recorded -- declaredNames).toList.sorted
    if missing.isEmpty then IO.unit
    else
      IO.raiseError(
        new RuntimeException(
          s"""Migrations recorded in this app's log but missing from AppMain.migrations:
             |${missing.map("  - " + _).mkString("\n")}
             |
             |Migrations are immutable once shipped. To restore: re-add the Migration objects
             |exactly as they were (same name, same schemaEvolutions). To "undo" a migration on
             |a fresh log: delete the log file and start over.
             |""".stripMargin
        )
      )

  private def effectJobRequest(
      job: EffectJob,
      effect: TrackedEffect,
      txn: TxnId,
      now: Instant,
      causation: CausationId
  ): Event.JobRequested =
    job.requested(
      effect.context,
      effect.principal,
      EventEnvelope(newEventId(), t = now, txn = txn, causation = Some(causation))
    )

  private def expandBuiltInEvents(
      events: List[Event],
      before: RawDb,
      txn: TxnId,
      now: Instant,
      eventHandlerKeysByType: Map[String, List[String]],
      principal: JobPrincipal
  ): List[Event] =
    events.flatMap {
      case event @ Event.EffectRequested(
            envelope,
            trackedEffectId,
            _,
            _,
            _,
            _,
            context,
            effectPrincipal,
            _,
            _
          ) =>
        List(
          event,
          EffectJob
            .Execution(trackedEffectId)
            .requested(
              context,
              effectPrincipal,
              EventEnvelope(
                newEventId(),
                t = now,
                txn = txn,
                causation = Some(CausationId(envelope.id.value))
              )
            )
        )
      case event: Event.EffectAutoReconciliationStarted =>
        event :: Carrier
          .effectRow(before, event.trackedEffectId)
          .toList
          .map(effect =>
            effectJobRequest(
              EffectJob.Reconciliation(effect.id),
              effect,
              txn,
              now,
              CausationId(event.envelope.id.value)
            )
          )
      case event @ Event.AppEventProduced(envelope, eventType, payload, context) =>
        event :: eventHandlerKeysByType.getOrElse(eventType, Nil).map { handlerKey =>
          val jobId = RefTo[TrackedJob](newEventId().value)
          Event.JobRequested(
            eventEnvelope = EventEnvelope(
              id = EventId(jobId.value),
              t = now,
              txn = txn,
              causation = Some(CausationId(envelope.id.value))
            ),
            trackedJobId = jobId,
            jobType = BuiltInJobTypes.EventHandling,
            payload = marcel.jobs.EventHandling(envelope.id, eventType, handlerKey, payload).asJson,
            context = context,
            runAt = now,
            groupKey = context.headOption.map(_.value).getOrElse(""),
            priority = 0,
            principal = principal,
            dataMode = PersistedAsyncDataMode.BuiltInJob
          )
        }
      // A FieldUpdated carrying a transition name doubles as a framework-synthesized domain event
      // (`TransitionOccurred`) — dispatched to subscribed `OnTransition` handlers through the same
      // durable EventHandling jobs as AppEventProduced above.
      case event @ Event.FieldUpdated(envelope, entity, ref, _, _, Some(transitionName)) =>
        val eventType = marcel.events.TransitionOccurred.eventTypeFor(entity, transitionName)
        event :: eventHandlerKeysByType.getOrElse(eventType, Nil).map { handlerKey =>
          val jobId = RefTo[TrackedJob](newEventId().value)
          Event.JobRequested(
            eventEnvelope = EventEnvelope(
              id = EventId(jobId.value),
              t = now,
              txn = txn,
              causation = Some(CausationId(envelope.id.value))
            ),
            trackedJobId = jobId,
            jobType = BuiltInJobTypes.EventHandling,
            payload = marcel.jobs
              .EventHandling(
                envelope.id,
                eventType,
                handlerKey,
                marcel.events.TransitionOccurred(entity, ref, transitionName).asJson
              )
              .asJson,
            context = List(ref),
            runAt = now,
            groupKey = ref.value,
            priority = 0,
            principal = principal,
            dataMode = PersistedAsyncDataMode.BuiltInJob
          )
        }
      case event => List(event)
    }

  private def activeCronJobs(db: RawDb): List[TrackedJob] =
    db.trackedJobs.ofType(BuiltInJobTypes.CronExecution).pending.filter(_.groupKey.nonEmpty)

  private def dropDuplicatePublicCronDrafts(drafts: List[EventDraft], db: RawDb): List[EventDraft] =
    drafts.filterNot {
      case EventDraft.CronScheduled(_, _, _, _, groupKey, _) => hasActiveCron(db, groupKey)
      case EventDraft.CronScheduledAfter(_, _, _, _, groupKey, _) => hasActiveCron(db, groupKey)
      case _ => false
    }

  private def hasActiveCron(db: RawDb, groupKey: String): Boolean =
    groupKey.nonEmpty && db.trackedJobs
      .ofType(BuiltInJobTypes.CronExecution)
      .forGroup(groupKey)
      .pending
      .nonEmpty

  private def validateAppCronKeys(crons: List[marcel.jobs.AppCron]): IO[Unit] =
    val duplicates = crons.groupBy(_.key).collect { case (key, rows) if rows.size > 1 => key }
    if duplicates.isEmpty then IO.unit
    else
      IO.raiseError(
        new RuntimeException(
          s"duplicate app cron key(s): ${duplicates.toList.sorted.mkString(", ")}"
        )
      )

  // Runs at draft→event conversion on append (never on replay — replay only applies
  // persisted events), so the floor here backstops every cron path, including raw
  // EventDraft.CronScheduled/CronScheduledAfter constructed without the Cron facade.
  private def validateCronEmission(
      drafts: List[EventDraft],
      intervalMs: Long,
      remainingRuns: Option[Int]
  ): Unit =
    require(drafts.nonEmpty, "Cron must emit at least one EventDraft")
    require(
      intervalMs >= 60000L,
      "cron interval must be >= 1 minute — if you are polling for a known instant, schedule it once with EventDraft.emitAt instead (see the scheduling skill)"
    )
    require(remainingRuns.forall(_ > 0), "Cron remainingRuns must be positive when provided")

  private def eventHandlerKey(eventType: String, handlerKey: String): String =
    s"$eventType:$handlerKey"

  private def duplicateEventKeys[H](entries: List[(String, String, H)]): List[String] =
    entries
      .groupBy(_._2)
      .collect { case (key, duplicates) if duplicates.sizeIs > 1 => key }
      .toList
      .sorted

  private def effectJobRegistryErrors[EPorts](
      effectHandlers: EffectHandlerRegistry[EPorts],
      appJobHandlers: List[marcel.jobs.JobHandler[?, EPorts, ?]],
      systemJobTypes: Set[String]
  ): List[String] =
    val duplicateAppJobTypes = appJobHandlers
      .groupBy(_.jobType)
      .collect { case (jobType, handlers) if handlers.sizeIs > 1 => jobType }
      .toList
      .sorted
    val appSystemJobCollisions =
      appJobHandlers.map(_.jobType).distinct.filter(systemJobTypes).sorted

    effectHandlers.registrationErrors.map(_.operatorMessage) ++ duplicateAppJobTypes.map(jobType =>
      s"job handler type '$jobType' is registered more than once in RuntimeOptions.jobHandlers; " +
        "job types must be unique"
    ) ++ appSystemJobCollisions.map(jobType =>
      s"app job handler type '$jobType' collides with a framework built-in job type; " +
        "rename the app job"
    )

  private def reconcileAppCrons(
      appName: Option[String],
      state: CommittedState,
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      registry: MigrationRegistry,
      crons: List[marcel.jobs.AppCron],
      eventHandlerKeysByType: Map[String, List[String]],
      registeredEffectTypes: Set[String],
      registeredJobTypes: Set[String],
      registeredEffectModes: Map[String, EffectDeliveryMode],
      transactionClock: marcel.effects.Clock,
      writer: EventStore
  ): IO[CommittedState] =
    def log(msg: String): IO[Unit] = MarcelLog.line(appName, msg)
    val rows = state.rows
    for
      _ <- validateAppCronKeys(crons)
      _ <-
        if crons.exists(cron => EventDraft.containsInternal(cron.drafts)) then
          IO.raiseError(
            new RuntimeException("app crons cannot emit framework-internal EventDrafts")
          )
        else IO.unit
      // The cron's first-run time derives from THIS instant, so it must come from the transaction
      // clock: a runtime booted on an injected clock arms its crons on that clock's time.
      now <- transactionNow(transactionClock)
      activeRuns <- IO.fromEither(
        activeCronJobs(rows)
          .traverse(job => job.payload.as[CronExecution].map(AppCronPlan.ActiveRun(job, _)))
      )
      plan = AppCronPlan.of(crons, activeRuns, now)
      result <-
        if plan.toSchedule.isEmpty && plan.toCancel.isEmpty then
          if crons.isEmpty then IO.pure(state)
          else log(s"app.crons reconciled scheduled=0 active=${activeRuns.size}").as(state)
        else
          for
            txn <- IO.delay(newTxnId())
            drafts = plan.toSchedule.map(_.toDraft(now))
            _ <- IO.fromEither(
              scheduledScopeGrantErrors(drafts) ++
                unhandledAppEventErrors(drafts, eventHandlerKeysByType) ++
                unrunnableWorkErrors(
                  drafts,
                  BatchAuthor.App,
                  registeredEffectTypes,
                  registeredJobTypes
                ) ++
                effectDeliveryContractErrors(drafts, registeredEffectModes) match
                case Nil => Right(())
                case errors =>
                  Left(
                    new RuntimeException(
                      s"app cron reconciliation rejected: " +
                        errors.map(OperationError.diagnosticLine).mkString("; ")
                    )
                  )
            )
            cancellations = plan.toCancel.map(jobCancelledEvent(_, "app-cron-reconcile", txn, now))
            events = cancellations ++ plan.toSchedule.map(cron =>
              enrich(
                cron.toDraft(now),
                txn,
                now,
                causation = None,
                defs,
                registry,
                JobPrincipal.System(cron.systemWriteScope)
              )
            )
            _ <- IO.fromEither(
              WriteValidation
                .validateAll(
                  defs,
                  invariants,
                  constraints,
                  state.db,
                  events,
                  WriteRowGate.system,
                  allowSystemEntities = true
                )
                .left
                .map(errors =>
                  new RuntimeException(
                    s"app cron reconciliation rejected by write validation: " +
                      s"${errors.map(OperationError.diagnosticLine).mkString("; ")}"
                  )
                )
            )
            _ <- writer.append(events)
            after = events.foldLeft(rows)(Projection.applyEvent(_, _, defs, registry))
            _ <- log(
              s"app.crons reconciled scheduled=${plan.toSchedule.size} " +
                s"cancelled=${plan.toCancel.size} " +
                s"keys=${plan.toSchedule.map(_.key).mkString(",")}"
            )
          yield state.advance(after, events)
    yield result

  private def validateTemporalRules(
      rules: TemporalRuleSet[?],
      defs: Map[EntityName, EntityDef[?]]
  ): IO[Unit] =
    val duplicates = rules.rules
      .groupBy(r => (r.entityName, r.key))
      .collect { case (key, rs) if rs.sizeIs > 1 => key }
      .toList
      .map((entity, key) => s"${entity.value}/$key")
      .sorted
    val dupErrors =
      if duplicates.isEmpty then Nil
      else List(s"duplicate temporal rule key(s) (entity/key): ${duplicates.mkString(", ")}")
    val entityErrors = rules.rules.flatMap { r =>
      defs.get(r.entityName) match
        case None =>
          Some(s"temporal rule '${r.key}' targets unknown entity '${r.entityName.value}'")
        case Some(d) if d.system =>
          Some(s"temporal rule '${r.key}' targets system entity '${r.entityName.value}'")
        case Some(d) if d.ephemeral =>
          Some(
            s"temporal rule '${r.key}' targets ephemeral entity '${r.entityName.value}' " +
              "(ephemeral rows do not survive restart — nothing durable to anchor a timer to)"
          )
        case Some(_) => None
    }.distinct
    val errors = dupErrors ++ entityErrors
    if errors.isEmpty then IO.unit
    else IO.raiseError(new RuntimeException(s"temporal rules invalid: ${errors.mkString("; ")}"))

  /** Build the `JobRequested` for a desired temporal timer. Shared by the boot full-scan reconcile
    * and the per-commit reconcile so the payload/context/groupKey shape is identical on both paths.
    */
  private def temporalScheduleEvent(
      d: TemporalRules.DesiredTimer,
      txn: TxnId,
      now: Instant
  ): Event =
    val jobId = RefTo[TrackedJob](newEventId().value)
    Event.JobRequested(
      eventEnvelope = EventEnvelope(EventId(jobId.value), t = now, txn = txn, causation = None),
      trackedJobId = jobId,
      jobType = BuiltInJobTypes.TemporalRuleExecution,
      payload = marcel.jobs
        .TemporalRuleExecution(d.entity.value, d.ref, d.ruleKey, d.runAt)
        .asJson,
      context = List(d.ref),
      runAt = d.runAt,
      groupKey = d.groupKey,
      priority = 0,
      principal = JobPrincipal.System(d.systemWriteScope),
      dataMode = PersistedAsyncDataMode.BuiltInJob
    )

  private def jobCancelledEvent(
      job: TrackedJob,
      reason: String,
      txn: TxnId,
      now: Instant
  ): Event =
    Event.JobCancelled(
      eventEnvelope = EventEnvelope(newEventId(), t = now, txn = txn, causation = None),
      trackedJobId = job.id,
      reason = reason,
      cancelledAt = now
    )

  private def reconcileTemporalRules(
      appName: Option[String],
      state: CommittedState,
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      registry: MigrationRegistry,
      rules: TemporalRuleSet[?],
      transactionClock: marcel.effects.Clock,
      writer: EventStore
  ): IO[CommittedState] =
    def log(msg: String): IO[Unit] = MarcelLog.line(appName, msg)
    val rows = state.rows
    for
      _ <- validateTemporalRules(rules, defs)
      result <-
        if rules.isEmpty then IO.pure(state)
        else
          for
            // Boot reconciliation only writes framework-owned TrackedJob rows; app write
            // constraints cannot target system entities. The transaction clock, not wall time:
            // these rows are stamped into the same log the app's own commits share.
            now <- transactionNow(transactionClock)
            desired = TemporalRules.desired(rules, rows, None)
            jobs = rows.trackedJobs.ofType(BuiltInJobTypes.TemporalRuleExecution).all
            diffed = TemporalRules.diff(desired, jobs)
            (toSchedule, toCancel) = diffed
            out <-
              if toSchedule.isEmpty && toCancel.isEmpty then
                log(
                  s"temporal rules reconciled scheduled=0 cancelled=0 desired=${desired.size}"
                ).as(state)
              else
                applyTemporalDiff(
                  appName,
                  state,
                  defs,
                  invariants,
                  constraints,
                  registry,
                  toSchedule,
                  toCancel,
                  now,
                  writer
                )
          yield out
    yield result

  private def applyTemporalDiff(
      appName: Option[String],
      state: CommittedState,
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      registry: MigrationRegistry,
      toSchedule: List[TemporalRules.DesiredTimer],
      toCancel: List[TrackedJob],
      now: Instant,
      writer: EventStore
  ): IO[CommittedState] =
    for
      txn <- IO.delay(newTxnId())
      events = toSchedule.map(desired => temporalScheduleEvent(desired, txn, now)) ++
        toCancel.map(jobCancelledEvent(_, "temporal-reconcile", txn, now))
      _ <- IO.fromEither(
        WriteValidation
          .validateAll(
            defs,
            invariants,
            constraints,
            state.db,
            events,
            WriteRowGate.system,
            allowSystemEntities = true
          )
          .left
          .map(errors =>
            new RuntimeException(
              s"temporal rule reconciliation rejected by write validation: " +
                s"${errors.map(OperationError.diagnosticLine).mkString("; ")}"
            )
          )
      )
      _ <- writer.append(events)
      after = events.foldLeft(state.rows)(Projection.applyEvent(_, _, defs, registry))
      _ <- MarcelLog.line(
        appName,
        s"temporal rules reconciled scheduled=${toSchedule.size} cancelled=${toCancel.size}"
      )
    yield state.advance(after, events)

  private def reconcileTrackedEffectJobs(
      appName: Option[String],
      state: CommittedState,
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      registry: MigrationRegistry,
      registeredEffectTypes: Set[String],
      transactionClock: marcel.effects.Clock,
      writer: EventStore
  ): IO[CommittedState] =
    def log(msg: String): IO[Unit] = MarcelLog.line(appName, msg)
    val rows = state.rows

    val activeJobsByEffect = rows.trackedJobs.pending
      .flatMap(job => Carrier.carriedBy(job).map(_ -> job.id))
      .groupMap(_._1)(_._2)

    val openEffects = TrackedEffectKey
      .effectsIn(TrackedEffectKey.rowsOf(rows), TrackedEffectKey.Pending)
      .flatMap(_._2.toOption)
      .filter(effect => registeredEffectTypes(effect.effectType))

    val needsReconciliation = openEffects.filterNot(effect =>
      Carrier
        .activeOf(rows, effect)
        .exists(carrier => activeJobsByEffect.getOrElse(effect.id, Nil) == List(carrier))
    )

    if needsReconciliation.isEmpty then IO.pure(state)
    else
      for
        // Recovery deadlines must use the clock the worker measures dueness on.
        now <- transactionNow(transactionClock)
        txn <- IO.delay(newTxnId())
        envelope = (causation: RefTo[TrackedEffect]) =>
          EventEnvelope(
            id = newEventId(),
            t = now,
            txn = txn,
            causation = Some(CausationId(causation.value))
          )
        events = needsReconciliation.flatMap { effect =>
          val keptCarrier = Carrier.activeOf(rows, effect)
          val lostClose = Carrier
            .lostAttempt(rows, effect)
            .flatMap(lostRetry(effect, _, envelope(effect.id), now))
          val strays = activeJobsByEffect
            .getOrElse(effect.id, Nil)
            .filterNot(keptCarrier.contains)
            .map(stray =>
              Event.JobCancelled(
                eventEnvelope = envelope(effect.id),
                trackedJobId = stray,
                reason = s"TrackedEffect '${effect.id.value}' has another carrier",
                cancelledAt = now
              )
            )
          val carrier =
            if effect.status.isAutoReconciling then EffectJob.Reconciliation(effect.id)
            else EffectJob.Execution(effect.id)
          val request = Option.when(keptCarrier.isEmpty)(
            effectJobRequest(carrier, effect, txn, now, CausationId(effect.id.value))
          )
          lostClose.toList ++ strays ++ request.toList
        }
        _ <- IO.fromEither(
          WriteValidation
            .validateAll(
              defs,
              invariants,
              constraints,
              state.db,
              events,
              WriteRowGate.system,
              allowSystemEntities = true
            )
            .left
            .map(errors =>
              new RuntimeException(
                s"tracked effect job reconciliation rejected by write validation: " +
                  s"${errors.map(OperationError.diagnosticLine).mkString("; ")}"
              )
            )
        )
        _ <- writer.append(events)
        after = events.foldLeft(rows)(Projection.applyEvent(_, _, defs, registry))
        _ <- log(s"tracked effects reconciled effects=${needsReconciliation.size}")
      yield state.advance(after, events)

  // An at-most-once attempt waits for the recovering carrier the request links.
  private def lostRetry(
      effect: TrackedEffect,
      held: CarrierAttempt,
      envelope: EventEnvelope,
      now: Instant
  ): Option[Event] =
    effect.deliveryMode match
      case EffectDeliveryMode.ProviderIdempotent =>
        effect
          .attemptMadeBy(held)
          .map(open =>
            Event.EffectAttemptFailed(
              eventEnvelope = envelope,
              trackedEffectId = effect.id,
              attemptNumber = open.attemptNumber,
              error = s"carrier ${held.carrier.value} ended while attempt " +
                s"${held.attemptNumber} held the provider attempt; retrying with the same " +
                "provider key",
              finishedAt = now,
              retryAt = Some(now),
              outcomeUnknown = true,
              carrierClose = Some(CarrierClose.Lost(held))
            )
          )
      case EffectDeliveryMode.AtMostOnce => None

  private def validateActiveWorkHandlers[EPorts](
      db: RawDb,
      effectHandlers: Map[String, EffectHandler[?, ?, ?, ?]],
      jobHandlers: Map[String, JobHandler[?, EPorts, ?]],
      eventHandlers: Map[String, EventHandler[?, EPorts, ?]]
  ): Either[String, Unit] =
    val errors = activeEffectHandlerErrors(db, effectHandlers) ++
      activeJobHandlerErrors(db, effectHandlers, jobHandlers, eventHandlers)
    if errors.isEmpty then Right(())
    else
      Left(
        "active work handler check failed:\n" + errors.map(error => s"  - $error").mkString("\n")
      )

  private def activeEffectHandlerErrors(
      db: RawDb,
      effectHandlers: Map[String, EffectHandler[?, ?, ?, ?]]
  ): List[String] =
    TrackedEffectKey
      .effectsIn(TrackedEffectKey.rowsOf(db), TrackedEffectKey.Pending)
      .flatMap { (ref, decoded) =>
        decoded match
          case Left(err) =>
            List(s"TrackedEffect '${ref.value}' is malformed: ${err.getMessage}")
          case Right(effect) =>
            effectHandlers.get(effect.effectType) match
              case None =>
                List(
                  s"nonterminal TrackedEffect '${effect.id.value}' requires missing effect handler " +
                    s"'${effect.effectType}'; restore/register it in effectHandlers or complete " +
                    "the work before removing the handler"
                )
              case Some(handler) =>
                val modeErrors = Option
                  .unless(handler.meta.acceptsPersistedDataMode(effect.dataMode))(
                    s"nonterminal TrackedEffect '${effect.id.value}' persisted data mode " +
                      s"${effect.dataMode} differs from handler metadata " +
                      s"${handler.meta.persistedDataMode}; use a new effect wire type"
                  )
                  .toList
                val decodeErrors = handler.meta.decoder.decodeJson(effect.payload) match
                  case Left(err) =>
                    List(
                      s"nonterminal TrackedEffect '${effect.id.value}' has malformed payload for " +
                        s"'${effect.effectType}': ${err.getMessage}"
                    )
                  case Right(_) => Nil
                modeErrors ++ decodeErrors
      }

  /** Why the tracked effects in `db` break the one-active-carrier invariant or their carrier links;
    * boot checks it after the repair pass.
    */
  private[marcel] def validateCarriers(db: RawDb): Either[String, Unit] =
    val linkErrors = TrackedEffectKey
      .effectsIn(TrackedEffectKey.rowsOf(db), TrackedEffectKey.Flawed)
      .flatMap(_._2.toOption)
      .sortBy(_.id.value)
      .flatMap(effect =>
        effect.executionErrors.map(error => s"${effect.id.value}/${effect.effectType}: $error")
      )
    val errors = duplicateEffectExecutionErrors(db) ++ linkErrors
    Either.cond(
      errors.isEmpty,
      (),
      errors.mkString("tracked effect carriers invalid:\n  - ", "\n  - ", "")
    )

  private def duplicateEffectExecutionErrors(db: RawDb): List[String] =
    TrackedJobKey
      .jobsIn(db, TrackedJobKey.Pending)
      .flatMap(_._2.toOption)
      .flatMap(job => Carrier.carriedBy(job).map(_ -> job.id))
      .groupMap(_._1)(_._2)
      .toList
      .collect {
        case (effectId, jobIds) if jobIds.sizeIs > 1 =>
          s"nonterminal TrackedEffect '${effectId.value}' has multiple active effect jobs " +
            s"(${jobIds.map(_.value).sorted.mkString(", ")}); one effect may have only one active " +
            "carrier"
      }
      .sorted

  private def activeJobHandlerErrors[EPorts](
      db: RawDb,
      effectHandlers: Map[String, EffectHandler[?, ?, ?, ?]],
      jobHandlers: Map[String, JobHandler[?, EPorts, ?]],
      eventHandlers: Map[String, EventHandler[?, EPorts, ?]]
  ): List[String] =
    TrackedJobKey
      .jobsIn(db, TrackedJobKey.Pending)
      .flatMap { (ref, decoded) =>
        decoded match
          case Left(err) =>
            List(s"TrackedJob '${ref.value}' is malformed: ${err.getMessage}")
          case Right(job) =>
            jobHandlers.get(job.jobType) match
              case None =>
                List(
                  s"nonterminal TrackedJob '${job.id.value}' requires missing job handler " +
                    s"'${job.jobType}'; restore/register it in jobHandlers or complete the work " +
                    "before removing the handler"
                )
              case Some(handler) =>
                val modeErrors = Option
                  .unless(handler.acceptsPersistedDataMode(job.dataMode))(
                    s"nonterminal TrackedJob '${job.id.value}' persisted data mode ${job.dataMode} " +
                      s"differs from handler metadata ${handler.dataMode}; use a new job wire type"
                  )
                  .toList
                modeErrors ++ activeJobPayloadErrors(
                  db,
                  job,
                  handler,
                  effectHandlers,
                  jobHandlers,
                  eventHandlers
                )
      }

  private def activeJobPayloadErrors[EPorts](
      db: RawDb,
      job: TrackedJob,
      handler: JobHandler[?, EPorts, ?],
      effectHandlers: Map[String, EffectHandler[?, ?, ?, ?]],
      jobHandlers: Map[String, JobHandler[?, EPorts, ?]],
      eventHandlers: Map[String, EventHandler[?, EPorts, ?]]
  ): List[String] =
    handler.decoder.decodeJson(job.payload) match
      case Left(err) =>
        List(
          s"nonterminal TrackedJob '${job.id.value}' has malformed payload for " +
            s"'${job.jobType}': ${err.getMessage}"
        )
      case Right(value: EventHandling) =>
        activeEventHandlingErrors(job.id, value, eventHandlers)
      case Right(value: DelayedEmission) =>
        activeSchedulingDraftErrors(
          job.id,
          value.drafts,
          effectHandlers.keySet,
          jobHandlers.keySet,
          eventHandlers
        )
      case Right(value: CronExecution) =>
        activeSchedulingDraftErrors(
          job.id,
          value.drafts,
          effectHandlers.keySet,
          jobHandlers.keySet,
          eventHandlers
        )
      case Right(value: EffectExecution) =>
        validateActiveEffectExecution(job.id, value, db, effectHandlers)
      case Right(_) => Nil

  private def activeEventHandlingErrors[EPorts](
      jobId: RefTo[TrackedJob],
      value: EventHandling,
      eventHandlers: Map[String, EventHandler[?, EPorts, ?]]
  ): List[String] =
    eventHandlers.get(value.handlerKey) match
      case None =>
        List(
          s"nonterminal EventHandling job '${jobId.value}' requires missing event " +
            s"handler key '${value.handlerKey}' for '${value.eventType}'; restore " +
            "the handler until this work is terminal"
        )
      case Some(eventHandler) if eventHandler.meta.eventType != value.eventType =>
        List(
          s"nonterminal EventHandling job '${jobId.value}' names event type " +
            s"'${value.eventType}', but handler key '${value.handlerKey}' is " +
            s"registered for '${eventHandler.meta.eventType}'"
        )
      case Some(eventHandler) =>
        eventHandler.meta.decoder.decodeJson(value.payload) match
          case Left(err) =>
            List(
              s"nonterminal EventHandling job '${jobId.value}' has malformed " +
                s"inner payload for '${value.eventType}' / '${value.handlerKey}': " +
                err.getMessage
            )
          case Right(_) => Nil

  private def activeSchedulingDraftErrors[EPorts](
      jobId: RefTo[TrackedJob],
      drafts: List[EventDraft],
      registeredEffectTypes: Set[String],
      registeredJobTypes: Set[String],
      eventHandlers: Map[String, EventHandler[?, EPorts, ?]]
  ): List[String] =
    val eventHandlerKeysByType = eventHandlers.values.toList.distinct
      .groupMap(_.meta.eventType)(handler => handler.handlerKey)
    val errors =
      unhandledAppEventErrors(drafts, eventHandlerKeysByType) ++
        unrunnableWorkErrors(drafts, BatchAuthor.App, registeredEffectTypes, registeredJobTypes)
    errors.map(error =>
      s"nonterminal scheduling job '${jobId.value}' contains invalid nested work: " +
        OperationError.diagnosticLine(error)
    )

  private def validateActiveEffectExecution(
      jobId: RefTo[TrackedJob],
      execution: EffectExecution,
      db: RawDb,
      effectHandlers: Map[String, EffectHandler[?, ?, ?, ?]]
  ): List[String] =
    db.getOrElse(EntityName("trackedEffect"), Map.empty).get(execution.trackedEffectId.toRef) match
      case None =>
        List(
          s"nonterminal effect job '${jobId.value}' references missing TrackedEffect " +
            s"'${execution.trackedEffectId.value}'"
        )
      case Some(raw) =>
        TrackedEffectCodec.decodeFromMap(raw) match
          case Left(err) =>
            List(
              s"nonterminal effect job '${jobId.value}' references malformed " +
                s"TrackedEffect '${execution.trackedEffectId.value}': ${err.getMessage}"
            )
          case Right(effect) =>
            Carrier.closedEffectError(jobId, effect) match
              case Some(closed) => List(closed)
              case None =>
                effectHandlers.get(effect.effectType) match
                  case None =>
                    List(
                      s"nonterminal effect job '${jobId.value}' references TrackedEffect " +
                        s"'${effect.id.value}' whose effect handler '${effect.effectType}' is missing"
                    )
                  case Some(handler) =>
                    handler.meta.decoder.decodeJson(effect.payload) match
                      case Left(err) =>
                        List(
                          s"nonterminal effect job '${jobId.value}' references " +
                            s"TrackedEffect '${effect.id.value}' with malformed " +
                            s"'${effect.effectType}' payload: ${err.getMessage}"
                        )
                      case Right(_) => Nil
  private[marcel] def validateTrackedEffectContracts(
      db: RawDb,
      declaredModes: Map[String, EffectDeliveryMode]
  ): Either[String, Unit] =
    val inOtherMode = declaredModes.toList.flatMap((effectType, current) =>
      EffectDeliveryMode.values.toList
        .filterNot(_ == current)
        .map(TrackedEffectKey.OfType(effectType, _))
    )
    val suspects = TrackedEffectKey
      .effectsIn(
        TrackedEffectKey.rowsOf(db),
        TrackedEffectKey.Flawed :: TrackedEffectKey.Pending :: inOtherMode*
      )
      .traverse(_._2)
      .left
      .map(err => s"tracked effect contract validation could not decode a row: ${err.getMessage}")

    suspects.flatMap { effects =>
      val errors = effects.flatMap { effect =>
        val registrationErrors = declaredModes.get(effect.effectType) match
          case None if !effect.status.isTerminal =>
            List("active tracked effect has no registered handler")
          case Some(current) if current != effect.deliveryMode =>
            List(
              s"persisted delivery mode ${effect.deliveryMode} differs from current metadata " +
                s"$current; use a new effect wire type instead of changing historical delivery " +
                "semantics"
            )
          case Some(_) | None => Nil
        (registrationErrors ++ effect.recordErrors)
          .map(error => s"${effect.id.value}/${effect.effectType}: $error")
      }
      Either.cond(
        errors.isEmpty,
        (),
        errors.mkString("tracked effect contracts invalid:\n  - ", "\n  - ", "")
      )
    }

  /** Walk `migrations` in lex order by name (derived from `date + "_" + slug`). For each migration:
    *   - skip if its name is already in `MigrationRecord.all` on the running db (calls `onSkip`);
    *   - otherwise prepare its batch (validate + project) and call `onBatch` with the produced
    *     events and elapsed duration before moving on.
    *
    * Returns the post-fold rows plus all events produced (in order across migrations). The caller
    * picks what `onBatch` does — write to disk + log (boot path), or nothing (pure tests).
    *
    * Each migration's batch is atomic: `[…N emitted events…, EntityCreated(MigrationRecord)]` — the
    * marker LAST so a crash mid-write leaves no marker and the migration retries on the next boot.
    * Schema-only migrations emit no extra events, only the marker; the marker alone records that
    * the version bump was observed (Rails/Flyway-style). Failures (handler IO error, structural
    * rejection, uniqueness violation) raise a `RuntimeException` with a clear message and abort the
    * fold.
    */
  private[marcel] def foldPendingMigrations(
      initialDb: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      migrations: List[Migration[?]],
      registry: MigrationRegistry,
      eventHandlerKeysByType: Map[String, List[String]] = Map.empty,
      registeredEffectTypes: Set[String] = Set.empty,
      registeredJobTypes: Set[String] = Set(
        BuiltInJobTypes.EventHandling,
        BuiltInJobTypes.DelayedEmission,
        BuiltInJobTypes.CronExecution,
        BuiltInJobTypes.TemporalRuleExecution
      ),
      effectDeliveryModes: Option[Map[String, EffectDeliveryMode]] = None,
      onSkip: Migration[?] => IO[Unit] = _ => IO.unit,
      onBatch: (
          Migration[?],
          List[Event],
          scala.concurrent.duration.FiniteDuration
      ) => IO[Unit] = (_, _, _) => IO.unit,
      clock: marcel.effects.Clock = marcel.effects.SystemClock,
      random: marcel.effects.Random = marcel.effects.SecureRandomPort
  ): IO[(RawDb, List[Event])] =
    val sorted = migrations.sortBy(_.name)
    sorted
      .foldLeft(IO.pure((initialDb, List.empty[Event]))) { (accIO, migration) =>
        accIO.flatMap { case (db, acc) =>
          if appliedMigrationNames(db.rawDb).contains(migration.name) then
            onSkip(migration).as((db, acc))
          else
            for
              t0 <- IO.realTime
              result <- prepareMigrationBatch(
                migration,
                db,
                defs,
                invariants,
                constraints,
                registry,
                eventHandlerKeysByType,
                registeredEffectTypes,
                registeredJobTypes,
                effectDeliveryModes,
                clock,
                random
              )
              (events, after) = result
              t1 <- IO.realTime
              _ <- onBatch(migration, events, t1 - t0)
            yield (after, acc ++ events)
        }
      }
      .map((db, events) => (db.rawDb, events))

  private def runPendingMigrations(
      appName: Option[String],
      initial: CommittedState,
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      migrations: List[Migration[?]],
      registry: MigrationRegistry,
      eventHandlerKeysByType: Map[String, List[String]],
      registeredEffectTypes: Set[String],
      registeredJobTypes: Set[String],
      effectDeliveryModes: Option[Map[String, EffectDeliveryMode]],
      clock: marcel.effects.Clock,
      writer: EventStore
  ): IO[CommittedState] =
    def log(msg: String): IO[Unit] = MarcelLog.line(appName, msg)
    foldPendingMigrations(
      initial.db,
      defs,
      invariants,
      constraints,
      migrations,
      registry,
      eventHandlerKeysByType,
      registeredEffectTypes,
      registeredJobTypes,
      effectDeliveryModes,
      clock = clock,
      onSkip = m => log(s"migration skip name=${m.name} already-applied"),
      onBatch = (m, events, dur) =>
        writer.append(events) *>
          log(
            s"migration done name=${m.name} events=${events.size} duration=${dur.toMillis}ms"
          )
    ).map(initial.advance)

  /** Build the events for a single migration: invoke `run`, append the marker, substitute tempids,
    * enrich with envelope, validate (structural + uniqueness with `allowSystemEntities = true`),
    * and project the events into a post-migration db. Pure with respect to disk — no
    * `writer.append`, no `stateRef`, no topic. Used by both the boot path (which then writes via
    * `writer`) and the test helper `Migration.runAllPure`.
    *
    * Failures (handler IO error, structural rejection, uniqueness violation) raise a
    * `RuntimeException` with a clear message. Marker is the LAST event in the returned batch.
    */
  private[marcel] def prepareMigrationBatch(
      migration: Migration[?],
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      registry: MigrationRegistry,
      eventHandlerKeysByType: Map[String, List[String]] = Map.empty,
      registeredEffectTypes: Set[String] = Set.empty,
      registeredJobTypes: Set[String] = Set(
        BuiltInJobTypes.EventHandling,
        BuiltInJobTypes.DelayedEmission,
        BuiltInJobTypes.CronExecution,
        BuiltInJobTypes.TemporalRuleExecution
      ),
      effectDeliveryModes: Option[Map[String, EffectDeliveryMode]] = None,
      clock: marcel.effects.Clock = marcel.effects.SystemClock,
      random: marcel.effects.Random = marcel.effects.SecureRandomPort
  ): IO[(List[Event], TypedDb[Any])] =
    val rows = db.rawDb
    for
      // Migrations are synchronous; wrap in IO.blocking so any HTTP/IO inside `run` doesn't hold
      // a compute thread, and so we can `.attempt` to surface throws as a clean RuntimeException.
      // Only ReadEffect: a crash before the marker fsync re-runs `run` on boot.
      transactionInstant <- transactionNow(clock)
      drafts <- {
        given marcel.effects.ReadEffect = marcel.effects.ReadEffect.grant
        val transactionClock = new marcel.effects.Clock:
          def now_!()(using marcel.effects.ReadEffect): java.time.Instant =
            transactionInstant
        blockingAppCode(migration.runOn(db, transactionClock, random))
      }.attempt.flatMap {
        case Right(d) => IO.pure(d)
        case Left(thr) =>
          IO.raiseError(
            new RuntimeException(
              s"migration '${migration.name}' failed during run: " +
                s"${thr.getClass.getSimpleName}: ${Option(thr.getMessage).getOrElse("(no message)")}",
              thr
            )
          )
      }
      // Marker LAST in the batch: a crash mid-write leaves no marker, and the migration retries
      // on the next boot. (Reverse order would silently strand half-applied state.) Schema-only
      // migrations have `drafts = Nil` — the batch is `[marker]`.
      markerDraft = EventDraft
        .createEntity[MigrationRecord](NewMigrationRecord(name = migration.name))
        .draft
      now = transactionInstant
      txn <- IO.delay(newTxnId())
      publicDrafts = dropDuplicatePublicCronDrafts(drafts, rows)
      resolved = substituteTempids(publicDrafts :+ markerDraft)
      _ <- IO.fromEither(
        scheduledScopeGrantErrors(resolved) ++
          migrationAdmissionWriteErrors(resolved) ++
          unhandledAppEventErrors(resolved, eventHandlerKeysByType) ++
          unrunnableWorkErrors(
            resolved,
            BatchAuthor.App,
            registeredEffectTypes,
            registeredJobTypes
          ) ++
          effectDeliveryModes.toList.flatMap(effectDeliveryContractErrors(resolved, _)) match
          case Nil => Right(())
          case errors =>
            Left(
              new RuntimeException(
                s"migration '${migration.name}' rejected: " + errors
                  .map(OperationError.diagnosticLine)
                  .mkString("; ")
              )
            )
      )
      migrationPrincipal = JobPrincipal.System(migration.asyncWriteScope)
      draftEvents = resolved.map(d =>
        enrich(d, txn, now, causation = None, defs, registry, migrationPrincipal)
      )
      capturedEvents <- IO.fromEither(
        RecordCapture
          .enrichEvents(defs, rows, draftEvents)
          .left
          .map(errors =>
            new RuntimeException(
              s"migration '${migration.name}' capture enrichment failed: " + errors
                .map(OperationError.diagnosticLine)
                .mkString("; ")
            )
          )
      )
      originalEvents = expandBuiltInEvents(
        capturedEvents,
        rows,
        txn,
        now,
        eventHandlerKeysByType,
        migrationPrincipal
      )
      refIndex = Cascade.buildIndex(defs)
      events <- IO.fromEither(
        Cascade
          .expand(defs, refIndex, rows, originalEvents)((write, _) =>
            enrich(write.draft, txn, now, causation = None, defs, registry, migrationPrincipal)
          )
          .left
          .map { hit =>
            val err = hit.toOperationError
            new RuntimeException(
              s"migration '${migration.name}' rejected by cascade: " +
                OperationError.diagnosticLine(err)
            )
          }
      )
      _ <- IO.fromEither(
        asyncScopeErrors(events, migrationPrincipal) match
          case Nil => Right(())
          case errors =>
            Left(
              new RuntimeException(
                s"migration '${migration.name}' exceeded its async write scope: " + errors
                  .map(OperationError.diagnosticLine)
                  .mkString("; ")
              )
            )
      )
      _ <- IO.fromEither(
        WriteValidation
          .validateAll(
            defs,
            invariants,
            constraints,
            db,
            events,
            WriteRowGate.system,
            allowSystemEntities = true
          )
          .left
          .map(errors =>
            new RuntimeException(
              s"migration '${migration.name}' rejected by write validation: " +
                errors
                  .map(OperationError.diagnosticLine)
                  .mkString("; ")
            )
          )
      )
      after = events.foldLeft(rows)(Projection.applyEvent(_, _, defs, registry))
    yield (events, db.advancedPast(after, events))

  // complexity-allow: one flat case per Event variant.
  private[marcel] def describe(event: Event): String = event match
    case event: Event.EntityCreated =>
      s"type=EntityCreated entity=${event.entity.value} ref=${event.ref.value}"
    case event: Event.FieldUpdated =>
      s"type=FieldUpdated entity=${event.entity.value} ref=${event.ref.value} fields=${event.data.keys.mkString(",")}"
    case event: Event.EntityDeleted =>
      s"type=EntityDeleted entity=${event.entity.value} ref=${event.ref.value}"
    case event: Event.CommandInvoked =>
      s"type=CommandInvoked name=${event.name.value}"
    case event: Event.CommandRejected =>
      val codes = event.errors.map(OperationError.code).mkString(",")
      s"type=CommandRejected name=${event.name.value} codes=${if codes.isEmpty then "-" else codes}"
    case event: Event.EffectRequested =>
      s"type=EffectRequested effect=${event.effectType} te=${event.trackedEffectId.value}"
    case event: Event.EffectMaterialized =>
      s"type=EffectMaterialized te=${event.trackedEffectId.value} version=${event.preparedVersion}"
    case event: Event.EffectSkipped =>
      s"type=EffectSkipped te=${event.trackedEffectId.value} reason=${event.reason}"
    case event: Event.AppEventProduced =>
      s"type=AppEventProduced event=${event.eventType}"
    case event: Event.UserScopesGranted =>
      s"type=UserScopesGranted user=${event.userId.value} scopes=${event.scopes.map(_.value).mkString(",")}"
    case event: Event.UserScopesRevoked =>
      s"type=UserScopesRevoked user=${event.userId.value} scopes=${event.scopes.map(_.value).mkString(",")}"
    case event: Event.EffectAttempted =>
      s"type=EffectAttempted te=${event.trackedEffectId.value} attempt=${event.attemptNumber}"
    case event: Event.EffectAttemptSucceeded =>
      s"type=EffectAttemptSucceeded te=${event.trackedEffectId.value} attempt=${event.attemptNumber}" +
        closedCarrierLog(event)
    case event: Event.EffectLocalCompletionRejected =>
      s"type=EffectLocalCompletionRejected te=${event.trackedEffectId.value} attempt=${event.attemptNumber}"
    case event: Event.EffectAttemptFailed =>
      val retry = event.retryAt.fold("none")(t => s"retryAt=$t")
      s"type=EffectAttemptFailed te=${event.trackedEffectId.value} attempt=${event.attemptNumber} $retry" +
        closedCarrierLog(event)
    case event: Event.EffectDispatchFailed =>
      s"type=EffectDispatchFailed te=${event.trackedEffectId.value}"
    case event: Event.EffectNeedsManualReconciliation =>
      s"type=EffectNeedsManualReconciliation te=${event.trackedEffectId.value} attempt=${event.attemptNumber}" +
        closedCarrierLog(event)
    case event: Event.EffectReconciliationResolved =>
      s"type=EffectReconciliationResolved te=${event.trackedEffectId.value} resolution=${event.resolution}"
    case event: Event.EffectAutoReconciliationStarted =>
      s"type=EffectAutoReconciliationStarted te=${event.trackedEffectId.value} attempt=${event.attemptNumber}" +
        closedCarrierLog(event)
    case event: Event.EffectReconciled =>
      s"type=EffectReconciled te=${event.trackedEffectId.value} attempt=${event.attemptNumber}" +
        closedCarrierLog(event)
    case event: Event.JobRequested =>
      s"type=JobRequested job=${event.trackedJobId.value} jobType=${event.jobType}"
    case event: Event.JobMaterialized =>
      s"type=JobMaterialized job=${event.trackedJobId.value} version=${event.preparedVersion}"
    case event: Event.JobSkipped =>
      s"type=JobSkipped job=${event.trackedJobId.value} reason=${event.reason}"
    case event: Event.JobAttempted =>
      s"type=JobAttempted job=${event.trackedJobId.value} attempt=${event.attemptNumber}"
    case event: Event.JobLeaseRenewed =>
      s"type=JobLeaseRenewed job=${event.trackedJobId.value} attempt=${event.attemptNumber} leaseUntil=${event.leaseUntil}"
    case event: Event.JobSucceeded =>
      s"type=JobSucceeded job=${event.trackedJobId.value} attempt=${event.attemptNumber}"
    case event: Event.JobFailed =>
      val retry = event.retryAt.fold("none")(t => s"retryAt=$t")
      s"type=JobFailed job=${event.trackedJobId.value} attempt=${event.attemptNumber} $retry " +
        s"error='${event.error}'"
    case event: Event.JobCancelled =>
      s"type=JobCancelled job=${event.trackedJobId.value} reason=${event.reason}"

  private def closedCarrierLog(event: Event): String =
    Carrier
      .closedBy(event)
      .fold("")(closing =>
        s" closesJob=${closing.producer.carrier.value} jobAttempt=${closing.producer.attemptNumber}"
      )

  private[marcel] def newEventId(): EventId =
    EventId(UuidCreator.getTimeOrderedEpoch().toString)

  private def newTxnId(): TxnId =
    TxnId(UuidCreator.getTimeOrderedEpoch().toString)

  /** Inject the txn actor into the `@ownedBy` owner field of every `EntityCreated` draft whose
    * entity declares ownership and whose data does not already carry the field. The typed input
    * shapes cannot carry the owner (macro-excluded), so for command-path creates this stamp is the
    * ONLY way the field gets populated — by the framework, from the verified JWT actor, never from
    * the wire. Data that already has the key (raw `EventDraft.EntityCreated` escape hatch) is left
    * alone; the write rule then judges the candidate row, so a foreign owner is rejected with
    * `NOT_OWNER` rather than silently overwritten. With no actor the field stays absent and the
    * writer rejects the create (`REQUIRED_FIELD_MISSING`) — anonymous callers cannot create owned
    * rows.
    */
  private def stampOwnership(
      drafts: List[EventDraft],
      actor: Option[RefTo[User]],
      defs: Map[EntityName, EntityDef[?]]
  ): List[EventDraft] =
    actor match
      case None => drafts
      case Some(a) =>
        // Recurses into scheduled batches (delayed emissions, crons): their nested creates are
        // persisted inside the JobRequested payload, so the stable owner must be captured now.
        def stamp(batch: List[EventDraft]): List[EventDraft] =
          batch.map {
            case ec @ EventDraft.EntityCreated(entity, data, _) =>
              defs.get(entity).flatMap(_.ownership) match
                case Some(field) if !data.contains(field) =>
                  ec.copy(data = data.updated(field, Json.fromString(a.value)))
                case _ => ec
            case de: EventDraft.DelayedEmission => de.copy(drafts = stamp(de.drafts))
            case de: EventDraft.DelayedEmissionAfter => de.copy(drafts = stamp(de.drafts))
            case cs: EventDraft.CronScheduled => cs.copy(drafts = stamp(cs.drafts))
            case cs: EventDraft.CronScheduledAfter => cs.copy(drafts = stamp(cs.drafts))
            case other => other
          }
        stamp(drafts)

  /** Scope grants are deliberately never schedulable: authority changes must name and validate a
    * live grantor in the foreground command. This scan runs on every enqueue path.
    */
  private def scheduledScopeGrantErrors(drafts: List[EventDraft]): List[OperationError] =
    def scan(batch: List[EventDraft], insideSchedule: Boolean): List[OperationError] =
      batch.flatMap {
        case _: EventDraft.ScopesGranted | _: EventDraft.ScopesRevoked if insideSchedule =>
          List(
            OperationError.defect(
              DefectCode.ScopesWriteForbidden,
              "scope grants cannot be scheduled — the fire-time path has no grantor to judge; " +
                "grant directly from the gated command"
            )
          )
        case de: EventDraft.DelayedEmission => scan(de.drafts, insideSchedule = true)
        case de: EventDraft.DelayedEmissionAfter => scan(de.drafts, insideSchedule = true)
        case cs: EventDraft.CronScheduled => scan(cs.drafts, insideSchedule = true)
        case cs: EventDraft.CronScheduledAfter => scan(cs.drafts, insideSchedule = true)
        case _ => Nil
      }
    scan(drafts, insideSchedule = false)

  private def migrationAdmissionWriteErrors(
      drafts: List[EventDraft],
      isScheduled: Boolean = false
  ): List[OperationError] =
    def refused(entity: EntityName): List[OperationError] =
      if entity == MarcelEntity.of[BuilderBootstrap].name ||
        (isScheduled && SystemEntities.admissionEntityNames.contains(entity))
      then List(WriterError.SystemEntityNotWritable(entity).toOperationError)
      else Nil
    drafts.flatMap {
      case EventDraft.EntityCreated(entity, _, _) => refused(entity)
      case EventDraft.FieldUpdated(entity, _, _, _) => refused(entity)
      case EventDraft.EntityDeleted(entity, _) => refused(entity)
      case scheduled: EventDraft.DelayedEmission =>
        migrationAdmissionWriteErrors(scheduled.drafts, isScheduled = true)
      case scheduled: EventDraft.DelayedEmissionAfter =>
        migrationAdmissionWriteErrors(scheduled.drafts, isScheduled = true)
      case scheduled: EventDraft.CronScheduled =>
        migrationAdmissionWriteErrors(scheduled.drafts, isScheduled = true)
      case scheduled: EventDraft.CronScheduledAfter =>
        migrationAdmissionWriteErrors(scheduled.drafts, isScheduled = true)
      case _ => Nil
    }

  /** An `AppEventProduced` whose eventType has no registered `EventHandler` would persist and then
    * dispatch to nobody — expansion enqueues zero jobs, so the work the event requested silently
    * never happens (the emitting command still succeeds). There is no produce-side registry to
    * check against at boot (`.produced` only needs an `AppEventMeta` given in scope), so the gate
    * is here at append, on every path, naming the missing handler. Schedule templates are scanned
    * too — a delayed/cron emission of an unhandled event would otherwise surface only at fire time.
    * Framework-synthesized `TransitionOccurred` events never appear as drafts, so transitions
    * without `OnTransition` reactions — the normal case — are unaffected.
    */
  private def unhandledAppEventErrors(
      drafts: List[EventDraft],
      eventHandlerKeysByType: Map[String, List[String]]
  ): List[OperationError] =
    def scan(batch: List[EventDraft]): List[OperationError] =
      batch.flatMap {
        case EventDraft.AppEventProduced(eventType, _, _)
            if !eventHandlerKeysByType.contains(eventType) =>
          val registered = eventHandlerKeysByType.keys.filterNot(_.startsWith("__marcel."))
          val hint =
            if registered.isEmpty then "no app event handlers are registered"
            else s"registered event types: ${registered.toList.sorted.mkString(", ")}"
          List(
            OperationError.defect(
              DefectCode.AppEventUnhandled,
              s"app event '$eventType' has no registered EventHandler — it would be persisted " +
                s"and dispatched to nobody; register a handler in eventHandlers ($hint)"
            )
          )
        case de: EventDraft.DelayedEmission => scan(de.drafts)
        case de: EventDraft.DelayedEmissionAfter => scan(de.drafts)
        case cs: EventDraft.CronScheduled => scan(cs.drafts)
        case cs: EventDraft.CronScheduledAfter => scan(cs.drafts)
        case _ => Nil
      }
    scan(drafts)

  private enum BatchAuthor:
    case App, SystemCommand

  private def unrunnableWorkErrors(
      drafts: List[EventDraft],
      author: BatchAuthor,
      registeredEffectTypes: Set[String],
      registeredJobTypes: Set[String]
  ): List[OperationError] =
    def scan(batch: List[EventDraft], canRequestFrameworkEffects: Boolean): List[OperationError] =
      batch.flatMap {
        case EventDraft.EffectRequested(effectType, _, _, _, _, _)
            if TrackedEffect.isReservedEffectType(effectType) && !canRequestFrameworkEffects =>
          List(
            OperationError.defect(
              DefectCode.EffectTypeReserved,
              s"effect '$effectType' uses the framework-reserved 'Marcel' prefix: only a " +
                "framework system command may request it, directly and never inside a delayed " +
                "or cron schedule"
            )
          )
        case EventDraft.EffectRequested(effectType, _, _, _, _, _)
            if !registeredEffectTypes(effectType) =>
          val requestableTypes = registeredEffectTypes.filter(registeredType =>
            canRequestFrameworkEffects || !TrackedEffect.isReservedEffectType(registeredType)
          )
          val hint =
            if requestableTypes.isEmpty then "no effect handlers are registered"
            else s"registered effect types: ${requestableTypes.toList.sorted.mkString(", ")}"
          List(
            OperationError.defect(
              DefectCode.EffectHandlerUnregistered,
              s"effect '$effectType' has no registered EffectHandler — it would be persisted " +
                s"without an executable destination; register it in effectHandlers ($hint)"
            )
          )
        case EventDraft.JobRequested(jobType, _, _, _, _, _, _)
            if reservedBuiltInJobTypes(jobType) =>
          List(
            OperationError.defect(
              DefectCode.JobTypeReserved,
              s"job '$jobType' is framework-reserved and cannot be requested directly through " +
                "EventDraft.JobRequested; use the dedicated EffectRequested, AppEventProduced, " +
                "DelayedEmission, or CronScheduled draft so the runtime owns its payload and " +
                "deduplication invariants"
            )
          )
        case EventDraft.JobRequested(jobType, _, _, _, _, _, _) if !registeredJobTypes(jobType) =>
          val appTypes = registeredJobTypes.filterNot(_.startsWith("__marcel."))
          val hint =
            if appTypes.isEmpty then "no app job handlers are registered"
            else s"registered app job types: ${appTypes.toList.sorted.mkString(", ")}"
          List(
            OperationError.defect(
              DefectCode.JobHandlerUnregistered,
              s"job '$jobType' has no registered JobHandler — it would be persisted without a " +
                s"dispatch target; register it in jobHandlers ($hint)"
            )
          )
        case de: EventDraft.DelayedEmission => scan(de.drafts, canRequestFrameworkEffects = false)
        case de: EventDraft.DelayedEmissionAfter =>
          scan(de.drafts, canRequestFrameworkEffects = false)
        case cs: EventDraft.CronScheduled => scan(cs.drafts, canRequestFrameworkEffects = false)
        case cs: EventDraft.CronScheduledAfter =>
          scan(cs.drafts, canRequestFrameworkEffects = false)
        case _ => Nil
      }
    scan(drafts, canRequestFrameworkEffects = author == BatchAuthor.SystemCommand) ++
      StoredFileUploads.unperformedErrors(drafts)

  /** Effect delivery semantics belong to the registered wire type, not to an individual request.
    * Scan direct and scheduled drafts before enrichment so a raw constructor cannot switch modes.
    * Registry totality separately rejects missing handlers. The same scans run on command,
    * internal, appendBatch, and migration paths; a rejected batch never reaches the append-only
    * log.
    */
  private[marcel] def effectDeliveryContractErrors(
      drafts: List[EventDraft],
      registeredModes: Map[String, EffectDeliveryMode]
  ): List[OperationError] =
    def scan(batch: List[EventDraft]): List[OperationError] =
      batch.flatMap {
        case EventDraft.EffectRequested(effectType, _, _, actualMode, _, _) =>
          registeredModes.get(effectType) match
            // Registry totality owns the missing-handler diagnostic so combined scans return one
            // actionable error rather than duplicate EFFECT_HANDLER_UNREGISTERED entries.
            case None => Nil
            case Some(expectedMode) if expectedMode != actualMode =>
              List(
                OperationError.defect(
                  DefectCode.EffectDeliveryModeMismatch,
                  s"effect '$effectType' declares $expectedMode but the draft requested " +
                    s"$actualMode; delivery mode is fixed by EffectRequested.captured/materialized"
                )
              )
            case Some(_) => Nil
        case de: EventDraft.DelayedEmission => scan(de.drafts)
        case de: EventDraft.DelayedEmissionAfter => scan(de.drafts)
        case cs: EventDraft.CronScheduled => scan(cs.drafts)
        case cs: EventDraft.CronScheduledAfter => scan(cs.drafts)
        case _ => Nil
      }
    scan(drafts)

  /** Data timing is part of the registered wire contract. Raw draft constructors cannot silently
    * switch a type from captured to latest/materialized semantics.
    */
  private[marcel] def asyncDataContractErrors(
      drafts: List[EventDraft],
      registeredEffectModes: Map[String, PersistedAsyncDataMode],
      registeredJobModes: Map[String, PersistedAsyncDataMode]
  ): List[OperationError] =
    def scan(batch: List[EventDraft]): List[OperationError] =
      batch.flatMap {
        case EventDraft.EffectRequested(effectType, _, _, _, actualMode, _) =>
          registeredEffectModes.get(effectType) match
            case Some(expectedMode) if expectedMode != actualMode =>
              List(
                OperationError.defect(
                  DefectCode.EffectDataModeMismatch,
                  s"effect '$effectType' declares $expectedMode but the draft requested " +
                    s"$actualMode; data timing is fixed by EffectRequested metadata"
                )
              )
            case _ => Nil
        case EventDraft.JobRequested(jobType, _, _, _, _, _, _)
            if reservedBuiltInJobTypes(jobType) =>
          // The direct-construction scan owns the single actionable JOB_TYPE_RESERVED diagnostic.
          // A raw reserved draft must not also leak an internal carrier-mode mismatch to app code.
          Nil
        case EventDraft.JobRequested(jobType, _, _, _, _, _, actualMode) =>
          registeredJobModes.get(jobType) match
            case Some(expectedMode) if expectedMode != actualMode =>
              List(
                OperationError.defect(
                  DefectCode.JobDataModeMismatch,
                  s"job '$jobType' declares $expectedMode but the draft requested $actualMode; " +
                    "data timing is fixed by JobRequested metadata"
                )
              )
            case _ => Nil
        case delayed: EventDraft.DelayedEmission => scan(delayed.drafts)
        case delayed: EventDraft.DelayedEmissionAfter => scan(delayed.drafts)
        case cron: EventDraft.CronScheduled => scan(cron.drafts)
        case cron: EventDraft.CronScheduledAfter => scan(cron.drafts)
        case _ => Nil
      }
    scan(drafts)

  private val reservedBuiltInJobTypes: Set[String] = BuiltInJobTypes.All

  /** Early row-level authorization for command-scheduled writes. Fire time repeats authorization
    * against the actor's current user and auth context; this enqueue check rejects work that is
    * already known to be forbidden instead of persisting a doomed timer.
    *
    * Semantics mirror the cascade rule — scheduled writes are authorized against the SCHEDULING
    * actor, against scheduling-time state:
    *   - nested creates: the candidate row (defaults applied, owner already stamped) must satisfy
    *     the entity's `Create` rule — a foreign owner dies here with `NOT_OWNER`;
    *   - nested updates/deletes: the target row must exist NOW and satisfy `Update`/`Delete`.
    *     Tempid refs are never rewritten into `FieldUpdated.ref`/`EntityDeleted.ref`, so a target
    *     absent from current state is a row this actor cannot vouch for — rejected with
    *     `SCHEDULED_WRITE_TARGET_MISSING`;
    *   - cascade expansion runs at enqueue too: a scheduled delete is expanded against current
    *     state and every cascaded child / nullified referrer must satisfy the actor's rules —
    *     deleting a parent on a delay cannot launder privileges over children the actor couldn't
    *     touch directly. Children attached between enqueue and fire are checked again at fire time
    *     against the rehydrated actor or bounded system principal.
    *   - the `@ownedBy` owner field stays immutable through scheduled updates.
    *
    * No-op for non-enforcing principals (system handlers, `overridesWritePolicy` commands,
    * `unguarded` fixtures) — the same opt-outs as the immediate row checks. The scope-grant scan is
    * NOT here for that reason: it applies to every principal (see `scheduledScopeGrantErrors`).
    */
  private def authorizeScheduledDrafts(
      drafts: List[EventDraft],
      gate: WriteRowGate,
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]],
      refIndex: Cascade.ReverseRefIndex
  ): List[OperationError] =
    if !gate.enforcesRowPolicies then Nil
    else
      val rows = db.rawDb
      val syntheticEnvelope =
        EventEnvelope(EventId("scheduled-auth"), Instant.EPOCH, TxnId("scheduled-auth"), None)

      def subjectErrors(
          ed: EntityDef[?],
          entity: EntityName,
          ref: Ref,
          verb: WriteVerb
      ): List[OperationError] =
        rows.get(entity).flatMap(_.get(ref)) match
          case Some(row) => gate.check(verb, ed, row, db).map(_.toOperationError)
          case None =>
            List(
              OperationError.defect(
                DefectCode.ScheduledWriteTargetMissing,
                s"cannot schedule a write to ${entity.value}/${ref.value}: the row does not " +
                  "exist at scheduling time, so the write rule cannot be checked. Schedule " +
                  "writes against rows that already exist. If the target row is created by this " +
                  "same command, schedule a delayed AppEvent and perform the write in its event " +
                  "handler; the persisted causal principal will be rehydrated and its current " +
                  "write rules applied when that handler's drafts are appended."
              )
            )

      def checkDraft(draft: EventDraft): List[OperationError] = draft match
        case EventDraft.EntityCreated(entity, data, refOverride) =>
          defs.get(entity) match
            // Unknown/system entities are rejected structurally when the job fires
            // (allowSystemEntities = false on the internal append path).
            case None => Nil
            case Some(ed) if ed.system => Nil
            case Some(ed) =>
              val ref = refOverride match
                case Some(RefTarget.Resolved(rt)) => rt.toRef
                case _ => Ref(s"scheduled-auth:${java.util.UUID.randomUUID()}")
              // Project a synthetic create so the rule sees the same candidate the fire-time
              // projection will materialize (defaults applied, framework fields injected).
              val ev: Event =
                Event.EntityCreated(syntheticEnvelope, entity, ref, data, Version(1))
              val candidate =
                Projection.applyEvent(rows, ev, defs).get(entity).flatMap(_.get(ref))
              candidate.toList.flatMap(row =>
                gate.check(WriteVerb.Create, ed, row, db).map(_.toOperationError)
              )

        case EventDraft.FieldUpdated(entity, ref, data, _) =>
          defs.get(entity) match
            case None => Nil
            // System entities: the scopes grant is rejected for every principal by
            // `scheduledScopeGrantErrors`; anything else dies structurally at fire time.
            case Some(ed) if ed.system => Nil
            case Some(ed) =>
              val ownerErrors = ed.ownership match
                case Some(field) if data.contains(field) && !gate.allowsOwnerReassignment =>
                  List(WriterError.OwnerFieldImmutable(ed.name, field).toOperationError)
                case _ => Nil
              if ownerErrors.nonEmpty then ownerErrors
              else subjectErrors(ed, entity, ref, WriteVerb.Update)

        case EventDraft.EntityDeleted(entity, ref) =>
          defs.get(entity) match
            case None => Nil
            case Some(ed) if ed.system => Nil
            case Some(ed) => subjectErrors(ed, entity, ref, WriteVerb.Delete)

        case _ => Nil

      def checkNested(batch: List[EventDraft]): List[OperationError] =
        val direct = batch.flatMap {
          case de: EventDraft.DelayedEmission => checkNested(de.drafts)
          case de: EventDraft.DelayedEmissionAfter => checkNested(de.drafts)
          case cs: EventDraft.CronScheduled => checkNested(cs.drafts)
          case cs: EventDraft.CronScheduledAfter => checkNested(cs.drafts)
          case other => checkDraft(other)
        }
        val syntheticDeletes: List[Event] = batch.collect {
          case EventDraft.EntityDeleted(entity, ref) if defs.contains(entity) =>
            Event.EntityDeleted(syntheticEnvelope, entity, ref, Version(1))
        }
        val cascaded = Cascade.derive(defs, refIndex, rows, syntheticDeletes) match
          // Not a rejection: fire time expands and validates again.
          case Left(_: Cascade.RestrictHit) => Nil
          case Right(writes) => writes.flatMap(write => checkDraft(write.draft))
        direct ++ cascaded

      drafts.flatMap {
        case de: EventDraft.DelayedEmission => checkNested(de.drafts)
        case de: EventDraft.DelayedEmissionAfter => checkNested(de.drafts)
        case cs: EventDraft.CronScheduled => checkNested(cs.drafts)
        case cs: EventDraft.CronScheduledAfter => checkNested(cs.drafts)
        case _ => Nil
      }

  /** Enforce the non-row namespaces of a bounded system async capability. Entity mutations are
    * checked by `WriteRowGate.bounded` after cascade expansion; this check covers delegation and
    * outbound async/event surfaces. Framework carrier/lifecycle jobs are ignored because they
    * preserve the persisted scope rather than granting a new app capability.
    */
  private def asyncScopeErrors(
      events: List[Event],
      principal: JobPrincipal
  ): List[OperationError] = principal match
    case _: JobPrincipal.Actor => Nil
    case JobPrincipal.System(scope) =>
      def denied(kind: String, name: String) =
        OperationError.defect(
          DefectCode.AsyncWriteScopeDenied,
          s"system async authority does not permit $kind '$name'"
        )
      events.flatMap {
        case Event.AppEventProduced(_, eventType, _, _) if !scope.permitsAppEvent(eventType) =>
          List(denied("app event", eventType))
        case Event.EffectRequested(_, _, effectType, _, _, _, _, _, _, _)
            if !scope.permitsEffect(effectType) =>
          List(denied("effect", effectType))
        case Event.JobRequested(_, _, jobType, _, _, _, _, _, _, _, _)
            if !reservedBuiltInJobTypes(jobType) && !scope.permitsJob(jobType) =>
          List(denied("job", jobType))
        case _ => Nil
      }

  // complexity-allow: one flat case per EventDraft variant.
  private def enrich(
      eventDraft: EventDraft,
      txn: TxnId,
      t: Instant,
      causation: Option[CausationId],
      defs: Map[EntityName, EntityDef[?]],
      registry: MigrationRegistry,
      principal: JobPrincipal
  ): Event =
    val id = newEventId()
    val eventEnvelope = EventEnvelope(id, t, txn, causation)
    def vOf(entity: EntityName): Version =
      if defs.contains(entity) then registry.currentVersionOf(entity) else Version(1)
    eventDraft match
      case EventDraft.EntityCreated(entity, data, refOverride) =>
        val ref = refOverride match
          case None => Ref(id.value)
          case Some(RefTarget.Resolved(rt)) => rt.toRef
          case Some(RefTarget.Pending(_)) =>
            sys.error(
              s"BUG: pending tempid reached enrich for entity '${entity.value}'; " +
                "substituteTempids should have run first."
            )
        Event.EntityCreated(eventEnvelope, entity, ref, data, vOf(entity))
      case EventDraft.FieldUpdated(entity, ref, data, transition) =>
        Event.FieldUpdated(eventEnvelope, entity, ref, data, vOf(entity), transition)
      case EventDraft.EntityDeleted(entity, ref) =>
        Event.EntityDeleted(eventEnvelope, entity, ref, vOf(entity))
      case _: EventDraft.FileUploadRequested =>
        sys.error("BUG: an upload reached enrich; unrunnableWorkErrors refuses it first.")
      case EventDraft.EffectRequested(
            effectType,
            payload,
            context,
            deliveryMode,
            dataMode,
            awaitedForMs
          ) =>
        // Mint a fresh ref for the TrackedEffect row. Provider-idempotent delivery persists this
        // same value as the key exposed through EffectCtx and the tracked effect's write
        // capability on every attempt; at-most-once delivery persists/exposes no provider key.
        val teId = RefTo[TrackedEffect](id.value)
        val providerIdempotencyKey = deliveryMode match
          case EffectDeliveryMode.ProviderIdempotent => Some(teId.value)
          case EffectDeliveryMode.AtMostOnce => None
        Event.EffectRequested(
          eventEnvelope,
          teId,
          effectType,
          deliveryMode,
          providerIdempotencyKey,
          payload,
          context,
          principal,
          dataMode,
          awaitedForMs
        )
      case EventDraft.AppEventProduced(eventType, payload, context) =>
        Event.AppEventProduced(eventEnvelope, eventType, payload, context)
      case EventDraft.ScopesGranted(user, scopes, _) =>
        Event.UserScopesGranted(eventEnvelope, user, scopes)
      case EventDraft.ScopesRevoked(user, scopes, _) =>
        Event.UserScopesRevoked(eventEnvelope, user, scopes)
      case EventDraft.JobRequested(
            jobType,
            payload,
            context,
            runAt,
            groupKey,
            priority,
            dataMode
          ) =>
        val jobId = RefTo[TrackedJob](id.value)
        Event.JobRequested(
          eventEnvelope,
          jobId,
          jobType,
          payload,
          context,
          EpochMillis.storable(runAt),
          groupKey,
          priority,
          principal,
          dataMode
        )
      case EventDraft.DelayedEmission(drafts, runAt, groupKey, priority) =>
        val jobId = RefTo[TrackedJob](id.value)
        Event.JobRequested(
          eventEnvelope,
          jobId,
          BuiltInJobTypes.DelayedEmission,
          marcel.jobs.DelayedEmission(drafts).asJson,
          Nil,
          EpochMillis.storable(runAt),
          groupKey,
          priority,
          principal,
          PersistedAsyncDataMode.BuiltInJob
        )
      case EventDraft.DelayedEmissionAfter(drafts, delayMs, groupKey, priority) =>
        val jobId = RefTo[TrackedJob](id.value)
        Event.JobRequested(
          eventEnvelope,
          jobId,
          BuiltInJobTypes.DelayedEmission,
          marcel.jobs.DelayedEmission(drafts).asJson,
          Nil,
          t.plusMillis(delayMs),
          groupKey,
          priority,
          principal,
          PersistedAsyncDataMode.BuiltInJob
        )
      case EventDraft.CronScheduled(
            drafts,
            firstRunAt,
            intervalMs,
            remainingRuns,
            groupKey,
            priority
          ) =>
        validateCronEmission(drafts, intervalMs, remainingRuns)
        val jobId = RefTo[TrackedJob](id.value)
        Event.JobRequested(
          eventEnvelope,
          jobId,
          BuiltInJobTypes.CronExecution,
          marcel.jobs
            .CronExecution(drafts, intervalMs, remainingRuns, groupKey, priority)
            .asJson,
          Nil,
          EpochMillis.storable(firstRunAt),
          groupKey,
          priority,
          principal,
          PersistedAsyncDataMode.BuiltInJob
        )
      case EventDraft.CronScheduledAfter(
            drafts,
            firstDelayMs,
            intervalMs,
            remainingRuns,
            groupKey,
            priority
          ) =>
        require(firstDelayMs > 0, "Cron first delay must be positive")
        validateCronEmission(drafts, intervalMs, remainingRuns)
        val jobId = RefTo[TrackedJob](id.value)
        Event.JobRequested(
          eventEnvelope,
          jobId,
          BuiltInJobTypes.CronExecution,
          marcel.jobs
            .CronExecution(drafts, intervalMs, remainingRuns, groupKey, priority)
            .asJson,
          Nil,
          t.plusMillis(firstDelayMs),
          groupKey,
          priority,
          principal,
          PersistedAsyncDataMode.BuiltInJob
        )
      case EventDraft.EffectAttempted(
            trackedEffectId,
            attemptNumber,
            executionJobId,
            executionAttemptNumber,
            startedAt
          ) =>
        Event.EffectAttempted(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          executionJobId,
          executionAttemptNumber,
          startedAt
        )
      case EventDraft.EffectMaterialized(
            trackedEffectId,
            preparedPayload,
            preparedVersion,
            schemaFingerprint,
            payloadFingerprint,
            materializedAt
          ) =>
        Event.EffectMaterialized(
          eventEnvelope,
          trackedEffectId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        )
      case EventDraft.EffectSkipped(trackedEffectId, reason, skippedAt) =>
        Event.EffectSkipped(eventEnvelope, trackedEffectId, reason, skippedAt)
      case EventDraft.EffectAttemptSucceeded(
            trackedEffectId,
            attemptNumber,
            finishedAt,
            carrierClose,
            isParkRepairSuperseded
          ) =>
        Event.EffectAttemptSucceeded(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          finishedAt,
          carrierClose,
          isParkRepairSuperseded
        )
      case EventDraft.EffectLocalCompletionRejected(
            trackedEffectId,
            attemptNumber,
            reason,
            rejectedAt
          ) =>
        Event.EffectLocalCompletionRejected(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          reason,
          rejectedAt
        )
      case EventDraft.EffectAttemptFailed(
            trackedEffectId,
            attemptNumber,
            error,
            finishedAt,
            retryAt,
            outcomeUnknown,
            knownError,
            carrierClose
          ) =>
        Event.EffectAttemptFailed(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          error,
          finishedAt,
          retryAt.map(EpochMillis.storable),
          outcomeUnknown,
          knownError,
          carrierClose
        )
      case EventDraft.EffectDispatchFailed(trackedEffectId, reason, failedAt, knownError) =>
        Event.EffectDispatchFailed(eventEnvelope, trackedEffectId, reason, failedAt, knownError)
      case EventDraft.EffectNeedsManualReconciliation(
            trackedEffectId,
            attemptNumber,
            parkReason,
            reason,
            detectedAt,
            carrierClose
          ) =>
        Event.EffectNeedsManualReconciliation(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          parkReason,
          reason,
          detectedAt,
          carrierClose
        )
      case EventDraft.EffectReconciliationResolved(
            trackedEffectId,
            resolution,
            explanation,
            resolvedBy,
            resolvedAt,
            isParkRepairSuperseded
          ) =>
        Event.EffectReconciliationResolved(
          eventEnvelope,
          trackedEffectId,
          resolution,
          explanation,
          resolvedBy,
          resolvedAt,
          isParkRepairSuperseded
        )
      case EventDraft.EffectAutoReconciliationStarted(
            trackedEffectId,
            attemptNumber,
            start,
            reason,
            startedAt,
            carrierClose
          ) =>
        Event.EffectAutoReconciliationStarted(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          start,
          reason,
          startedAt,
          carrierClose
        )
      case EventDraft.EffectReconciled(
            trackedEffectId,
            attemptNumber,
            finding,
            reconciledAt,
            carrierClose
          ) =>
        Event.EffectReconciled(
          eventEnvelope,
          trackedEffectId,
          attemptNumber,
          finding,
          reconciledAt,
          carrierClose
        )
      case EventDraft.JobAttempted(trackedJobId, attemptNumber, workerId, startedAt, leaseUntil) =>
        Event.JobAttempted(
          eventEnvelope,
          trackedJobId,
          attemptNumber,
          workerId,
          startedAt,
          leaseUntil
        )
      case EventDraft.JobMaterialized(
            trackedJobId,
            preparedPayload,
            preparedVersion,
            schemaFingerprint,
            payloadFingerprint,
            materializedAt
          ) =>
        Event.JobMaterialized(
          eventEnvelope,
          trackedJobId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          materializedAt
        )
      case EventDraft.JobSkipped(trackedJobId, reason, skippedAt) =>
        Event.JobSkipped(eventEnvelope, trackedJobId, reason, skippedAt)
      case EventDraft.JobSucceeded(trackedJobId, attemptNumber, finishedAt) =>
        Event.JobSucceeded(eventEnvelope, trackedJobId, attemptNumber, finishedAt)
      case EventDraft.JobFailed(trackedJobId, attemptNumber, error, finishedAt, retryAt) =>
        Event.JobFailed(
          eventEnvelope,
          trackedJobId,
          attemptNumber,
          error,
          finishedAt,
          retryAt.map(EpochMillis.storable)
        )
      case EventDraft.JobCancelled(trackedJobId, reason, cancelledAt) =>
        Event.JobCancelled(eventEnvelope, trackedJobId, reason, cancelledAt)

  /** Walk the batch, mint a real UUIDv7 ref for each unique tempid, and rewrite every occurrence
    * (both `refOverride` and JSON sentinels in `data`). Identity is `sentinelId`-keyed via
    * `TempidSubstitution`, so a parent's `refOverride = Some(temp)` and a child's `NewChild(parent
    * \= Some(temp))` resolve to the same `Ref` — that's the whole point of the API.
    */
  private def substituteTempids(drafts: List[EventDraft]): List[EventDraft] =
    substituteTempidsWithMints(drafts)._1

  /** Same as [[substituteTempids]] but also returns the `sentinelId -> Ref` mint map used by the
    * command path to resolve staged presence registrations.
    */
  private def substituteTempidsWithMints(
      drafts: List[EventDraft]
  ): (List[EventDraft], Map[String, Ref]) =
    val ids = TempidSubstitution.collect(drafts)
    if ids.isEmpty then (drafts, Map.empty)
    else
      val mints = ids.map(id => id -> Ref(newEventId().value)).toMap
      (TempidSubstitution.rewrite(drafts, mints), mints)
