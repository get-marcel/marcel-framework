package marcel.async

import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.FormPath
import marcel.jobs.*
import marcel.policy.RowReader
import marcel.read.*
import marcel.rules.*
import marcel.sync.*
import marcel.write.*

import java.time.Instant

import io.circe.Json
import marcel.effects.Clock
import marcel.i18n.{FrameworkCopy, Message}
import io.circe.syntax.*

object Optimistic:

  private def provisionalEnvelope(clientReqId: ClientReqId, idx: Int): EventEnvelope =
    EventEnvelope(
      id = EventId(s"local:${clientReqId.value}:$idx"),
      t = Instant.ofEpochMilli(System.currentTimeMillis()),
      txn = TxnId(s"local:${clientReqId.value}"),
      causation = None
    )

  // complexity-allow: one flat case per EventDraft variant.
  def draftsToEvents(
      drafts: List[EventDraft],
      clientReqId: ClientReqId,
      defs: Map[EntityName, EntityDef[?]],
      actor: Option[RefTo[User]] = None,
      state: RawDb = Map.empty
  ): List[Event] =
    // Optimistic events are local-only and project against `MigrationRegistry.empty` (see
    // `displayDb` below — Projection.applyEvent's default param). With an empty registry the
    // target version of every entity is 1, so stamping v=1 here ensures the projection passes
    // the event through unmodified. Apps with evolutions still see correct UI: handlers produce
    // data in the CURRENT shape, optimistic preview keeps that shape, and the server's authorized
    // patch replaces the optimistic rows at their real (current) version.
    val v1 = Version(1)
    val resolved = substituteTempids(drafts, clientReqId)
    val rawEvents = resolved.zipWithIndex.flatMap { case (eventDraft, i) =>
      val eventEnvelope = provisionalEnvelope(clientReqId, i)
      eventDraft match
        case EventDraft.EntityCreated(entity, data, refOverride) =>
          val ref = refOverride match
            case None => Ref(eventEnvelope.id.value)
            case Some(RefTarget.Resolved(rt)) => rt.toRef
            case Some(RefTarget.Pending(_)) =>
              sys.error(
                s"BUG: pending tempid reached optimistic enrich for entity '${entity.value}'; " +
                  "substituteTempids should have run first."
              )
          // Stamp the @ownedBy owner field from the logged-in viewer, mirroring the server's
          // `stampOwnership` — owner-filtered views ("my items") show the optimistic row
          // immediately instead of after server confirmation.
          val stamped = (defs.get(entity).flatMap(_.ownership), actor) match
            case (Some(field), Some(a)) if !data.contains(field) =>
              data.updated(field, Json.fromString(a.value))
            case _ => data
          List(Event.EntityCreated(eventEnvelope, entity, ref, stamped, v1))
        case EventDraft.FieldUpdated(entity, ref, data, transition) =>
          List(Event.FieldUpdated(eventEnvelope, entity, ref, data, v1, transition))
        case EventDraft.EntityDeleted(entity, ref) =>
          List(Event.EntityDeleted(eventEnvelope, entity, ref, v1))
        case EventDraft.EffectRequested(
              effectType,
              payload,
              context,
              deliveryMode,
              dataMode,
              awaitedForMs
            ) =>
          // The server re-mints this id; the confirming patch replaces the row.
          val teId = RefTo[TrackedEffect](eventEnvelope.id.value)
          val jobEnvelope = EventEnvelope(
            id = EventId(s"${eventEnvelope.id.value}:job"),
            t = eventEnvelope.t,
            txn = eventEnvelope.txn,
            causation = Some(CausationId(eventEnvelope.id.value))
          )
          val jobId = RefTo[TrackedJob](jobEnvelope.id.value)
          val providerIdempotencyKey = deliveryMode match
            case EffectDeliveryMode.ProviderIdempotent => Some(teId.value)
            case EffectDeliveryMode.AtMostOnce => None
          List(
            Event.EffectRequested(
              eventEnvelope,
              teId,
              effectType,
              deliveryMode,
              providerIdempotencyKey,
              payload,
              context,
              JobPrincipal.Actor(actor),
              dataMode,
              awaitedForMs
            ),
            Event.JobRequested(
              jobEnvelope,
              jobId,
              BuiltInJobTypes.EffectExecution,
              Json.obj("trackedEffectId" -> teId.asJson),
              context,
              eventEnvelope.t,
              context.headOption.map(_.value).getOrElse(""),
              0,
              JobPrincipal.Actor(actor),
              PersistedAsyncDataMode.BuiltInJob
            )
          )
        case _: EventDraft.FileUploadRequested => Nil
        case _: EventDraft.ScopesGranted | _: EventDraft.ScopesRevoked =>
          // Scope grants never appear in optimistic hints (the sealing capability is JVM-only)
          // and the system User row is hidden from the client db regardless — nothing to preview.
          Nil
        case _: EventDraft.EffectMaterialized | _: EventDraft.EffectSkipped |
            _: EventDraft.JobMaterialized | _: EventDraft.JobSkipped |
            _: EventDraft.EffectDispatchFailed | _: EventDraft.EffectNeedsManualReconciliation |
            _: EventDraft.EffectReconciliationResolved |
            _: EventDraft.EffectAutoReconciliationStarted | _: EventDraft.EffectReconciled |
            _: EventDraft.EffectLocalCompletionRejected =>
          Nil
        case EventDraft.AppEventProduced(eventType, payload, context) =>
          val jobEnvelope = EventEnvelope(
            id = EventId(s"${eventEnvelope.id.value}:job"),
            t = eventEnvelope.t,
            txn = eventEnvelope.txn,
            causation = Some(CausationId(eventEnvelope.id.value))
          )
          val jobId = RefTo[TrackedJob](jobEnvelope.id.value)
          List(
            Event.AppEventProduced(eventEnvelope, eventType, payload, context),
            Event.JobRequested(
              jobEnvelope,
              jobId,
              BuiltInJobTypes.EventHandling,
              Json.obj(
                "eventId" -> eventEnvelope.id.asJson,
                "eventType" -> eventType.asJson,
                "payload" -> payload
              ),
              context,
              eventEnvelope.t,
              context.headOption.map(_.value).getOrElse(""),
              0,
              JobPrincipal.Actor(actor),
              PersistedAsyncDataMode.BuiltInJob
            )
          )
        case EventDraft.JobRequested(
              jobType,
              payload,
              context,
              runAt,
              groupKey,
              priority,
              dataMode
            ) =>
          val jobId = RefTo[TrackedJob](eventEnvelope.id.value)
          List(
            Event.JobRequested(
              eventEnvelope,
              jobId,
              jobType,
              payload,
              context,
              runAt,
              groupKey,
              priority,
              JobPrincipal.Actor(actor),
              dataMode
            )
          )
        case EventDraft.DelayedEmission(drafts, runAt, groupKey, priority) =>
          val jobId = RefTo[TrackedJob](eventEnvelope.id.value)
          import Codecs.given
          List(
            Event.JobRequested(
              eventEnvelope,
              jobId,
              BuiltInJobTypes.DelayedEmission,
              Json.obj("drafts" -> drafts.asJson),
              Nil,
              runAt,
              groupKey,
              priority,
              JobPrincipal.Actor(actor),
              PersistedAsyncDataMode.BuiltInJob
            )
          )
        case EventDraft.DelayedEmissionAfter(drafts, delayMs, groupKey, priority) =>
          val jobId = RefTo[TrackedJob](eventEnvelope.id.value)
          import Codecs.given
          List(
            Event.JobRequested(
              eventEnvelope,
              jobId,
              BuiltInJobTypes.DelayedEmission,
              Json.obj("drafts" -> drafts.asJson),
              Nil,
              eventEnvelope.t.plusMillis(delayMs),
              groupKey,
              priority,
              JobPrincipal.Actor(actor),
              PersistedAsyncDataMode.BuiltInJob
            )
          )
        case EventDraft.CronScheduled(
              drafts,
              firstRunAt,
              intervalMs,
              remainingRuns,
              groupKey,
              priority
            ) =>
          val jobId = RefTo[TrackedJob](eventEnvelope.id.value)
          import Codecs.given
          List(
            Event.JobRequested(
              eventEnvelope,
              jobId,
              BuiltInJobTypes.CronExecution,
              Json.obj(
                "drafts" -> drafts.asJson,
                "intervalMs" -> intervalMs.asJson,
                "remainingRuns" -> remainingRuns.asJson,
                "groupKey" -> groupKey.asJson,
                "priority" -> priority.asJson
              ),
              Nil,
              firstRunAt,
              groupKey,
              priority,
              JobPrincipal.Actor(actor),
              PersistedAsyncDataMode.BuiltInJob
            )
          )
        case EventDraft.CronScheduledAfter(
              drafts,
              firstDelayMs,
              intervalMs,
              remainingRuns,
              groupKey,
              priority
            ) =>
          val jobId = RefTo[TrackedJob](eventEnvelope.id.value)
          import Codecs.given
          List(
            Event.JobRequested(
              eventEnvelope,
              jobId,
              BuiltInJobTypes.CronExecution,
              Json.obj(
                "drafts" -> drafts.asJson,
                "intervalMs" -> intervalMs.asJson,
                "remainingRuns" -> remainingRuns.asJson,
                "groupKey" -> groupKey.asJson,
                "priority" -> priority.asJson
              ),
              Nil,
              eventEnvelope.t.plusMillis(firstDelayMs),
              groupKey,
              priority,
              JobPrincipal.Actor(actor),
              PersistedAsyncDataMode.BuiltInJob
            )
          )
        case _: EventDraft.EffectAttempted | _: EventDraft.EffectAttemptSucceeded |
            _: EventDraft.EffectAttemptFailed | _: EventDraft.JobAttempted |
            _: EventDraft.JobSucceeded | _: EventDraft.JobFailed | _: EventDraft.JobCancelled =>
          sys.error("BUG: internal EventDraft reached optimistic projection")
    }
    RecordCapture.enrichOptimistic(defs, state, rawEvents)

  /** Mint a stable provisional ref per unique tempid in the batch and rewrite every occurrence
    * (typed `refOverride` and JSON sentinels in `data`). Same `sentinelId` across drafts ⇒ same
    * `local:<clientReqId>:temp<n>` ref. Mirrors the runtime substitution but emits provisional
    * `local:` refs rather than UUIDv7s, so the optimistic preview before server confirmation links
    * parent and child the same way the persisted state will after commit.
    */
  private def substituteTempids(
      drafts: List[EventDraft],
      clientReqId: ClientReqId
  ): List[EventDraft] =
    val ids = TempidSubstitution.collect(drafts)
    if ids.isEmpty then drafts
    else
      val mints = ids.zipWithIndex.map { case (id, i) =>
        id -> Ref(s"local:${clientReqId.value}:temp$i")
      }.toMap
      TempidSubstitution.rewrite(drafts, mints)

  final case class Pending(
      clientReqId: ClientReqId,
      handlerName: CommandName,
      argsJson: Json,
      events: List[Event]
  )

  final case class State(
      confirmed: TypedDb[Any],
      pending: List[Pending]
  ):
    /** The confirmed rows with every pending preview applied, at the confirmed basis. */
    def displayDb(defs: Map[EntityName, EntityDef[?]]): TypedDb[Any] =
      confirmed.previewing(pending.foldLeft(confirmed.rawDb) { (db, p) =>
        p.events.foldLeft(db)(Projection.applyEvent(_, _, defs))
      })

  /** Checks a command against the optimistic view (`state.displayDb`). It refuses args carrying a
    * provisional `local:` ref, unless it is only what a patch saw and the spec would overwrite,
    * runs `validate`, expands the hint's deletes by their `OnDeleteRule` as the writer does, and
    * checks the client-safe invariants over the expanded batch, which the returned `Pending`
    * carries. A `Restrict` referrer means the hint may omit deletes its handler runs, so the final
    * batch is unknown: the `Pending` carries only the hint's events, no invariant is checked, and
    * the server decides.
    */
  def dispatch[S, A](
      state: State,
      defs: Map[EntityName, EntityDef[?]],
      spec: CommandSpec[S, ?, A, ?],
      args: A,
      actor: Option[RefTo[User]],
      clientReqId: ClientReqId,
      clock: Clock,
      invariants: InvariantSet = InvariantSet.empty
  ): Either[List[OperationError], (State, Pending)] =
    val argsJson = spec.argsEncoder(args)
    val ignoredRefs = provisionalRefsSeen(spec, args)
    // The server cannot resolve a provisional local: ref.
    val pendingRefs = scanLocalRefs(argsJson).diff(ignoredRefs).distinct
    if pendingRefs.nonEmpty then Left(pendingRefs.map(refError(_, state.pending)))
    else
      val view = state.displayDb(defs)
      val typedView = view.as[S]
      val patches = PatchConflicts.in(args, view, RowReader.EveryRow)
      // The server records a defect; a client only knows the conflicts it can show.
      val conflicts = ConflictRefusal
        .of(spec, patches, patchFacts(patches.changes, view))
        .filterNot(_.isDefect)
      val refusals = if conflicts.nonEmpty then conflicts else spec.validate(args, typedView, clock)
      if refusals.nonEmpty then Left(refusals)
      else
        val drafts = spec.optimisticHint(args, typedView)
        val hintEvents = draftsToEvents(drafts, clientReqId, defs, actor, state = view.rawDb)
        // Keep in step with the writer: expansion runs before the invariant check.
        val expansion = Cascade.expand(defs, Cascade.buildIndex(defs), view.rawDb, hintEvents) {
          (write, index) =>
            write.toEvent(provisionalEnvelope(clientReqId, drafts.size + index), Version(1))
        }
        val checked = expansion match
          case Right(events) =>
            Invariants
              .validate(InvariantSet.clientSafe(invariants, defs), defs, view, events)
              .map(_ => events)
          case Left(_: Cascade.RestrictHit) => Right(hintEvents)
        checked match
          case Left(err) => Left(List(err))
          case Right(events) =>
            val p = Pending(clientReqId, spec.name, argsJson, events)
            Right((state.copy(pending = state.pending :+ p), p))

  private def patchFacts(changes: List[ConflictFacts.Change], view: TypedDb[Any]): ConflictFacts =
    ConflictFacts(Conflict.Kind.Changed, changes, Nil, view.basis.cursorOrStart)

  // The server always takes a provisional ref for a value that changed.
  private def provisionalRefsSeen[A](spec: CommandSpec[?, ?, A, ?], args: A): List[String] =
    val changes = PatchConflicts.patchesIn(args).flatMap { (argument, patch) =>
      patch.seen.collect {
        case (name, seen) if scanLocalRefs(seen).nonEmpty =>
          ConflictFacts.Change(FormPath.patchField(argument, name), Some(seen), seen)
      }
    }
    val facts = ConflictFacts(Conflict.Kind.Changed, changes, Nil, EventId.logStart)
    if ConflictRefusal.of(spec, PatchConflicts.Found.nothing, facts).isEmpty then
      changes.flatMap(_.seen).flatMap(scanLocalRefs)
    else Nil

  /** Full shape of every provisional identifier this file mints: `local:` + the UUID-shaped
    * `ClientReqId` (always `ClientReqId.fresh()` in the real client — lowercase hex), optionally
    * followed by an event index (`:<n>`) or a tempid slot (`:temp<n>`), optionally followed by the
    * `:job` suffix stamped on job envelopes. Matching the FULL shape — not just the `local:` prefix
    * — is load-bearing: user-typed strings like `"local:8080"` in a URL field are ordinary data and
    * must not be mistaken for pending optimistic refs (which would block dispatch with
    * REFERENCED_ENTITY_PENDING). Keep this in sync with the mint sites above
    * (`provisionalEnvelope`, `substituteTempids`).
    */
  private val LocalRefShape =
    """local:[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}(?::(?:\d+|temp\d+)(?::job)?)?""".r

  private[marcel] def isLocalRef(s: String): Boolean = LocalRefShape.matches(s)

  /** Walk an args JSON tree and collect every string matching the full minted local-ref shape (see
    * `LocalRefShape`). Recurses into objects and arrays so refs nested anywhere in the args shape
    * get caught, not just top-level fields. Strings that merely start with `local:` but don't match
    * the minted shape are user data and pass through.
    */
  private[marcel] def scanLocalRefs(json: Json): List[String] =
    json.asObject match
      case Some(obj) => obj.values.toList.flatMap(scanLocalRefs)
      case None =>
        json.asArray match
          case Some(arr) => arr.toList.flatMap(scanLocalRefs)
          case None =>
            json.asString match
              case Some(s) if isLocalRef(s) => List(s)
              case _ => Nil

  // A local ref can outlive its Pending entry.
  private def refError(localRef: String, pending: List[Pending]): OperationError =
    val entityOpt = pending.iterator
      .flatMap(_.events)
      .collectFirst {
        case ec: Event.EntityCreated if ec.ref.value == localRef => ec.entity
      }
    OperationError.Reference(
      entity = entityOpt.getOrElse(EntityName("")),
      ref = Ref(localRef),
      code = FrameworkErrors.ReferencedEntityPending,
      message = Message(FrameworkCopy.referencedEntityPending)
    )
