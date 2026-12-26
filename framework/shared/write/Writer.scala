package marcel.write

import java.time.Instant
import scala.math.Ordering.Implicits.infixOrderingOps

import io.circe.Json
import marcel.async.*
import marcel.auth.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.core.WriterError.TypeMismatchReason
import marcel.appaccess.{AccessApplication, AccessIdentity, AppMembership}

object Writer:

  /** Validate a batch of events against the schema and current state.
    *
    * `allowSystemEntities` defaults to `false` — events touching a `system = true` entity are
    * rejected. The internal `runPendingMigrations` boot path passes `true` so it can write
    * `MigrationRecord` markers; the public command-handler path always passes `false`, which is
    * what protects the framework's invariants from app code.
    *
    * `gate` is the row-level write-authorization principal. It defaults to `WriteRowGate.system`
    * (everything allowed) at THIS structural layer so direct writer tests stay terse; every runtime
    * write path goes through `WriteValidation.validateAll`, where the gate is a required parameter
    * — command invocations bind the app's declared `WriteRules` to the actor there.
    */
  def validateBatch(
      defs: Map[EntityName, EntityDef[?]],
      state: TypedDb[Any],
      events: List[Event],
      allowSystemEntities: Boolean = false,
      gate: WriteRowGate = WriteRowGate.system,
      registry: ScopeRegistry[Any] = ScopeRegistry.empty
  ): Either[WriterError, Unit] =
    validateBatchErrors(defs, state, events, allowSystemEntities, gate, registry).left.map(_.head)

  def validateBatchErrors(
      defs: Map[EntityName, EntityDef[?]],
      state: TypedDb[Any],
      events: List[Event],
      allowSystemEntities: Boolean = false,
      gate: WriteRowGate = WriteRowGate.system,
      registry: ScopeRegistry[Any] = ScopeRegistry.empty
  ): Either[List[WriterError], Unit] =
    val accessEntities = Set(
      MarcelEntity.of[User].name,
      MarcelEntity.of[AppMembership].name,
      MarcelEntity.of[AccessApplication].name
    )
    val touchesAccess = events.exists {
      case Event.EntityCreated(_, entity, _, _, _) =>
        accessEntities.contains(entity)
      case Event.FieldUpdated(_, entity, _, _, _, _) =>
        accessEntities.contains(entity)
      case Event.EntityDeleted(_, entity, _, _) => accessEntities.contains(entity)
      case _ => false
    }
    val submittedErrors = trackedEffectUpdateErrors(defs, events, allowSystemEntities)
    lazy val factErrors = transitionFactErrors(defs, state.rawDb, events)
    if submittedErrors.nonEmpty then Left(submittedErrors)
    else if factErrors.nonEmpty then Left(factErrors)
    else
      events
        .foldLeft[Either[List[WriterError], TypedDb[Any]]](Right(state)) { (accE, ev) =>
          accE.flatMap { acc =>
            validateEventErrors(defs, acc, ev, allowSystemEntities, gate, registry) match
              case Nil => Right(acc.withRows(Projection.applyEvent(acc.rawDb, ev, defs)))
              case errors => Left(errors)
          }
        }
        .flatMap { completed =>
          val accessErrors =
            if touchesAccess then
              AccessIdentity.registeredEmailErrors(completed) ++
                AccessIdentity.batchReassignmentErrors(state, completed)
            else Nil
          val carrierErrors =
            Carrier.batchErrors(
              state.rawDb,
              completed.rawDb,
              events.flatMap(Projection.changedRows)
            )
          accessErrors.map(WriterError.ValidationFailed.apply) ++ carrierErrors match
            case Nil => Right(())
            case errors => Left(errors)
        }

  private def validateEventErrors(
      defs: Map[EntityName, EntityDef[?]],
      db: TypedDb[Any],
      ev: Event,
      allowSystemEntities: Boolean,
      gate: WriteRowGate,
      registry: ScopeRegistry[Any]
  ): List[WriterError] =
    val state = db.rawDb
    validateEntityMutationEventErrors(defs, db, ev, allowSystemEntities, gate)
      .orElse(validateScopeMutationEventErrors(db, ev, allowSystemEntities, gate, registry))
      .orElse(validateEffectRequestEventErrors(ev))
      .orElse(validateEffectLifecycleEventErrors(state, ev))
      .orElse(validateJobEventErrors(state, ev))
      .orElse(validateAuditEventErrors(ev))
      .getOrElse(throw MatchError(ev))

  private def validateEntityMutationEventErrors(
      defs: Map[EntityName, EntityDef[?]],
      db: TypedDb[Any],
      event: Event,
      allowSystemEntities: Boolean,
      gate: WriteRowGate
  ): Option[List[WriterError]] = event match
    case Event.EntityCreated(_, entity, ref, data, _) =>
      Some(
        validateEntityCreatedErrors(
          defs,
          db,
          event,
          entity,
          ref,
          data,
          allowSystemEntities,
          gate
        )
      )

    case Event.FieldUpdated(_, entity, ref, data, _, transition) =>
      Some(
        validateFieldUpdatedErrors(
          defs,
          db,
          event,
          entity,
          ref,
          data,
          transition,
          allowSystemEntities,
          gate
        )
      )

    case Event.EntityDeleted(_, entity, ref, _) =>
      Some(validateEntityDeletedErrors(defs, db, entity, ref, allowSystemEntities, gate))
    case _ => None

  /** Scope mutations are re-checked below the ScopeGrant capability on every append, inside the
    * writer lock. System paths bypass authorization like every other system write, but not the
    * mutation's structural checks.
    */
  private def validateScopeMutationEventErrors(
      db: TypedDb[Any],
      event: Event,
      allowSystemEntities: Boolean,
      gate: WriteRowGate,
      registry: ScopeRegistry[Any]
  ): Option[List[WriterError]] = event match
    case Event.UserScopesGranted(_, userId, scopes) =>
      Some(scopeMutationErrors(db, userId, scopes, allowSystemEntities, gate, registry))
    case Event.UserScopesRevoked(_, userId, scopes) =>
      Some(scopeMutationErrors(db, userId, scopes, allowSystemEntities, gate, registry))
    case _ => None

  /** Effect lifecycle events are framework-emitted and intentionally bypass the system-entity gate.
    * A command handler may enqueue an effect, but it cannot write any other system entity.
    */
  private def validateEffectRequestEventErrors(event: Event): Option[List[WriterError]] =
    event match
      case Event.EffectRequested(
            _,
            trackedEffectId,
            _,
            deliveryMode,
            providerIdempotencyKey,
            _,
            _,
            _,
            dataMode,
            _
          ) =>
        Some(
          effectRequestErrors(
            trackedEffectId,
            deliveryMode,
            providerIdempotencyKey,
            dataMode
          )
        )
      case _ => None

  private def effectRequestErrors(
      trackedEffectId: RefTo[TrackedEffect],
      deliveryMode: EffectDeliveryMode,
      providerIdempotencyKey: Option[String],
      dataMode: PersistedAsyncDataMode
  ): List[WriterError] =
    effectRequestDataModeErrors(trackedEffectId, dataMode) ++
      effectRequestDeliveryErrors(trackedEffectId, deliveryMode, providerIdempotencyKey)

  private def effectRequestDataModeErrors(
      trackedEffectId: RefTo[TrackedEffect],
      dataMode: PersistedAsyncDataMode
  ): List[WriterError] = dataMode match
    case PersistedAsyncDataMode.CapturedAtRequest => Nil
    case PersistedAsyncDataMode.MaterializeOnceAtExecution(version, fingerprint)
        if version > 0 && fingerprint.trim.nonEmpty =>
      Nil
    case PersistedAsyncDataMode.MaterializeOnceAtExecution(_, _) =>
      List(
        WriterError.InvalidEffectLifecycle(
          trackedEffectId.toRef,
          "materialized effect requires a positive prepared version and schema fingerprint"
        )
      )
    case other =>
      List(
        WriterError.InvalidEffectLifecycle(
          trackedEffectId.toRef,
          s"effect requests cannot use data mode $other"
        )
      )

  private def effectRequestDeliveryErrors(
      trackedEffectId: RefTo[TrackedEffect],
      deliveryMode: EffectDeliveryMode,
      providerIdempotencyKey: Option[String]
  ): List[WriterError] = deliveryMode match
    case EffectDeliveryMode.ProviderIdempotent
        if providerIdempotencyKey.contains(trackedEffectId.value) =>
      Nil
    case EffectDeliveryMode.AtMostOnce if providerIdempotencyKey.isEmpty => Nil
    case EffectDeliveryMode.ProviderIdempotent =>
      List(
        WriterError.InvalidEffectLifecycle(
          trackedEffectId.toRef,
          "ProviderIdempotent requires providerIdempotencyKey equal to the tracked effect id"
        )
      )
    case EffectDeliveryMode.AtMostOnce =>
      List(
        WriterError.InvalidEffectLifecycle(
          trackedEffectId.toRef,
          "AtMostOnce must not carry a provider idempotency key"
        )
      )

  private def validateEffectLifecycleEventErrors(
      state: RawDb,
      event: Event
  ): Option[List[WriterError]] = event match
    case lifecycle: EffectLifecycleEvent => Some(effectLifecycleErrors(state, lifecycle))
    case _ => None

  private def effectLifecycleErrors(
      state: RawDb,
      event: EffectLifecycleEvent
  ): List[WriterError] = event match
    case Event.EffectMaterialized(
          _,
          trackedEffectId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          _
        ) =>
      effectMaterializationErrors(
        state,
        trackedEffectId,
        preparedPayload,
        preparedVersion,
        schemaFingerprint,
        payloadFingerprint
      )
    case Event.EffectSkipped(_, trackedEffectId, reason, _) =>
      effectSkipErrors(state, trackedEffectId, reason)
    case Event.EffectAttempted(
          _,
          trackedEffectId,
          attemptNumber,
          executionJobId,
          executionAttemptNumber,
          _
        ) =>
      effectAttemptStartErrors(
        state,
        trackedEffectId,
        attemptNumber,
        CarrierAttempt(executionJobId, executionAttemptNumber)
      )
    case Event.EffectAttemptSucceeded(
          _,
          trackedEffectId,
          attemptNumber,
          _,
          carrierClose,
          isParkRepairSuperseded
        ) =>
      effectAttemptSuccessErrors(
        state,
        trackedEffectId,
        attemptNumber,
        carrierClose,
        isParkRepairSuperseded
      )
    case Event.EffectLocalCompletionRejected(
          _,
          trackedEffectId,
          attemptNumber,
          reason,
          rejectedAt
        ) =>
      effectLocalCompletionRejectionErrors(
        state,
        trackedEffectId,
        attemptNumber,
        reason,
        rejectedAt
      )
    case Event.EffectAttemptFailed(
          _,
          trackedEffectId,
          attemptNumber,
          _,
          _,
          retryAt,
          outcomeUnknown,
          knownError,
          carrierClose
        ) =>
      effectAttemptFailureErrors(
        state,
        trackedEffectId,
        attemptNumber,
        retryAt,
        outcomeUnknown,
        knownError
      ) ++ carrierCloseErrors(
        state,
        trackedEffectId,
        attemptNumber,
        carrierClose,
        AttemptEnd.Failed(outcomeUnknown, hasRetry = retryAt.isDefined)
      )
    case Event.EffectDispatchFailed(_, trackedEffectId, _, _, _) =>
      effectDispatchFailureErrors(state, trackedEffectId)
    case Event.EffectNeedsManualReconciliation(
          _,
          trackedEffectId,
          attemptNumber,
          parkReason,
          _,
          _,
          carrierClose
        ) =>
      effectParkErrors(state, trackedEffectId, attemptNumber, parkReason) ++
        carrierCloseErrors(state, trackedEffectId, attemptNumber, carrierClose, AttemptEnd.Parked)
    case phase @ (_: Event.EffectAutoReconciliationStarted | _: Event.EffectReconciled) =>
      reconciliationPhaseErrors(state, phase)
    case Event.EffectReconciliationResolved(
          _,
          trackedEffectId,
          resolution,
          explanation,
          resolvedBy,
          _,
          isParkRepairSuperseded
        ) =>
      effectReconciliationResolutionErrors(
        state,
        trackedEffectId,
        resolution,
        explanation,
        resolvedBy,
        isParkRepairSuperseded
      )

  private def reconciliationPhaseErrors(
      state: RawDb,
      event: Event.EffectAutoReconciliationStarted | Event.EffectReconciled
  ): List[WriterError] = event match
    case Event.EffectAutoReconciliationStarted(
          _,
          trackedEffectId,
          attemptNumber,
          start,
          reason,
          _,
          carrierClose
        ) =>
      autoReconciliationStartErrors(state, trackedEffectId, attemptNumber, start, reason) ++
        carrierCloseErrors(
          state,
          trackedEffectId,
          attemptNumber,
          carrierClose,
          AttemptEnd.AutoReconciliationStarted
        )
    case Event.EffectReconciled(_, trackedEffectId, attemptNumber, finding, _, carrierClose) =>
      reconciledErrors(state, trackedEffectId, attemptNumber, finding) ++
        carrierCloseErrors(
          state,
          trackedEffectId,
          attemptNumber,
          carrierClose,
          AttemptEnd.Reconciled
        )

  private def carrierCloseErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      carrierClose: Option[CarrierClose],
      end: AttemptEnd
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId)(
      Carrier.closeErrors(state, _, attemptNumber, carrierClose, end)
    )

  private def autoReconciliationStartErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      start: AutoReconciliationStart,
      reason: String
  ): List[WriterError] =
    val effectErrors = trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      val unknownAttemptErrors = unknownAttemptError(trackedEffect, attemptNumber).toList
      val statusErrors = (start, trackedEffect.status) match
        case (AutoReconciliationStart.UnknownOutcome(_), EffectStatus.Attempting) =>
          openAttemptCloseErrors(trackedEffect, attemptNumber)
        case (AutoReconciliationStart.UnknownOutcome(_), failed: EffectStatus.Failed) =>
          unknownAttemptErrors ++
            Option.unless(isEndedByLastAttempt(trackedEffect, failed))(
              "a failed effect reconciles only in the write of the attempt that ended it"
            )
        case (
              AutoReconciliationStart.OperatorConfirmedSuccess(explanation, _),
              _: EffectStatus.NeedsManualReconciliation
            ) =>
          Option
            .unless(
              trackedEffect.consultableUnknownAttempt.exists(_.attemptNumber == attemptNumber)
            )(
              s"attempt $attemptNumber must be the parked attempt a lookup can find"
            )
            .toList ++
            Option.when(explanation.trim.isEmpty)("an operator's success needs an explanation")
        case (_, status) => List(s"$start cannot start automatic reconciliation from $status")
      val causeErrors = start match
        case AutoReconciliationStart.UnknownOutcome(cause) =>
          Option.unless(cause.canReconcileAutomatically)(
            s"a lookup cannot find the outcome of a call that ended with $cause"
          )
        case _: AutoReconciliationStart.OperatorConfirmedSuccess => None
      statusErrors ++ causeErrors.toList ++
        Option.when(reason.trim.isEmpty)("the reason must be non-empty").toList
    }
    val principalErrors = start match
      case AutoReconciliationStart.OperatorConfirmedSuccess(_, resolvedBy) =>
        effectReconciliationPrincipalErrors(state, resolvedBy)
      case _: AutoReconciliationStart.UnknownOutcome => Nil
    effectErrors ++ principalErrors

  private def unknownAttemptError(
      trackedEffect: TrackedEffect,
      attemptNumber: Int
  ): Option[String] =
    Option.unless(trackedEffect.unknownAttempt.exists(_.attemptNumber == attemptNumber))(
      s"attempt $attemptNumber must be the attempt whose provider outcome is unknown"
    )

  private def parkRepairError(
      trackedEffect: TrackedEffect,
      isParkRepairSuperseded: Boolean
  ): Option[String] =
    Option.unless(isParkRepairSuperseded == trackedEffect.hasParkRepairMark)(
      s"isParkRepairSuperseded must be ${trackedEffect.hasParkRepairMark} when leaving " +
        trackedEffect.status
    )

  private def reconciledErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      finding: ReconciliationFinding
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      val findingErrors = (finding, trackedEffect.status) match
        case (
              ReconciliationFinding.OperatorConfirmedUnverified,
              EffectStatus.AutoReconciling(_: AutoReconciliationTrigger.UnknownOutcome, _)
            ) =>
          Some("only an operator's success is confirmed without a lookup")
        case (ReconciliationFinding.ProviderFailed(error, _), _) if error.trim.isEmpty =>
          Some("the provider failure must be non-empty")
        case _ => None
      List(
        Option.unless(trackedEffect.status.isAutoReconciling)(
          s"cannot reconcile an effect from ${trackedEffect.status}"
        ),
        unknownAttemptError(trackedEffect, attemptNumber),
        findingErrors
      ).flatten
    }

  private def effectMaterializationErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      preparedPayload: Json,
      preparedVersion: Int,
      schemaFingerprint: String,
      payloadFingerprint: String
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      val isDeclaredDataMode = trackedEffect.dataMode match
        case PersistedAsyncDataMode.MaterializeOnceAtExecution(version, fingerprint) =>
          version == preparedVersion && fingerprint == schemaFingerprint
        case _ => false
      List(
        Option.unless(isDeclaredDataMode)(
          "prepared version/schema does not match the requested data mode"
        ),
        Option.unless(trackedEffect.preparedPayload.isEmpty)(
          "effect payload is already materialized"
        ),
        Option.unless(
          trackedEffect.status.isAwaitingDispatch
        )(s"cannot materialize an effect from ${trackedEffect.status}"),
        Option.unless(payloadFingerprint == AsyncPayloadFingerprint(preparedPayload))(
          "prepared payload fingerprint does not match canonical JSON"
        )
      ).flatten
    }

  private def effectSkipErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      reason: String
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      List(
        Option.unless(reason.trim.nonEmpty)("skip reason must be non-empty"),
        Option.unless(
          trackedEffect.status.isAwaitingDispatch
        )(s"cannot skip an effect from ${trackedEffect.status}"),
        Option.unless(trackedEffect.attempts.forall(_.outcome.isDefined))(
          "cannot skip while a provider attempt remains open"
        ),
        Option.unless(!trackedEffect.hasUnknownOutcome)(
          "cannot skip after a provider attempt has an unknown outcome"
        )
      ).flatten
    }

  private def effectAttemptStartErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      carrierAttempt: CarrierAttempt
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      val openAttemptCount = trackedEffect.attempts.count(_.outcome.isEmpty)
      val isPayloadPrepared = trackedEffect.dataMode match
        case _: PersistedAsyncDataMode.MaterializeOnceAtExecution =>
          trackedEffect.preparedPayload.nonEmpty
        case _ => true
      List(
        Option.unless(trackedEffect.status.isAwaitingDispatch)(
          s"cannot open an attempt from ${trackedEffect.status}"
        ),
        Option.unless(openAttemptCount == 0)(
          s"cannot open an attempt while $openAttemptCount prior attempt(s) remain open"
        ),
        Option.unless(isPayloadPrepared)(
          "cannot open a materialized effect attempt before its payload is persisted"
        ),
        Option.unless(trackedEffect.execution == ExecutionLink.Queued(carrierAttempt.carrier))(
          s"$carrierAttempt cannot open an attempt of an effect linked as " +
            trackedEffect.execution.toString
        ),
        Option.unless(
          Carrier.isActive(state, carrierAttempt.carrier, trackedEffectId) &&
            Carrier.isOpenAttempt(state, carrierAttempt)
        )(s"$carrierAttempt is not an open attempt of an active carrier of this effect"),
        trackedEffect
          .attemptMadeBy(carrierAttempt)
          .map(made => s"$carrierAttempt already opened attempt ${made.attemptNumber}"),
        Option.unless(attemptNumber == trackedEffect.attempts.size + 1)(
          s"attempt number $attemptNumber must equal ${trackedEffect.attempts.size + 1}"
        )
      ).flatten
    }

  private def effectAttemptSuccessErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      carrierClose: Option[CarrierClose],
      isParkRepairSuperseded: Boolean
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      val attemptErrors =
        if trackedEffect.status.isAwaitingLateSuccess then Nil
        else openAttemptCloseErrors(trackedEffect, attemptNumber)
      val anonymous = Option.when(carrierClose.isEmpty)(
        "a provider success must name the carrier attempt that produced it"
      )
      attemptErrors ++ anonymous.toList ++
        parkRepairError(trackedEffect, isParkRepairSuperseded).toList ++
        Carrier.closeErrors(state, trackedEffect, attemptNumber, carrierClose, AttemptEnd.Succeeded)
    }

  private def effectLocalCompletionRejectionErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      reason: String,
      rejectedAt: Instant
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      val status = trackedEffect.status
      val isSinceLastRefire = trackedEffect.reconciledThroughAttempt.forall(attemptNumber > _)
      val settledAt: Option[Instant] = trackedEffect.attempts
        .find(_.attemptNumber == attemptNumber)
        .filter(_ => isSinceLastRefire)
        .flatMap(_.outcome)
        .flatMap {
          case AttemptOutcome.Succeeded(at) => Option.when(status.isSent)(at)
          case AttemptOutcome.FailedAttempt(_, _, at, _) =>
            Option.when(status.isFailed || status.isParkedForReconciliation)(at)
          case unknown: AttemptOutcome.OutcomeUnknown =>
            Option.when(status.canRejectLocalCompletion)(unknown.at)
        }
      val hasMatchingSettlement = settledAt.exists(rejectedAt >= _)
      List(
        Option.unless(status.canRejectLocalCompletion)(
          s"cannot reject local completion from ${trackedEffect.status}; provider outcome must be terminal first"
        ),
        Option.unless(hasMatchingSettlement)(
          s"attempt $attemptNumber must already have a settled provider outcome"
        ),
        Option.unless(reason.trim.nonEmpty)(
          "local completion rejection reason must be non-empty"
        ),
        Option.unless(trackedEffect.localCompletionFailure.isEmpty)(
          "local completion failure is already recorded"
        )
      ).flatten
    }

  private def effectAttemptFailureErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      retryAt: Option[Instant],
      outcomeUnknown: Boolean,
      knownError: Option[Json]
  ): List[WriterError] =
    closeEffectAttemptErrors(state, trackedEffectId, attemptNumber) ++
      unknownEffectOutcomeErrors(state, trackedEffectId, retryAt, outcomeUnknown) ++
      Option
        .when(knownError.isDefined && (retryAt.isDefined || outcomeUnknown))(
          WriterError.InvalidEffectLifecycle(
            trackedEffectId.toRef,
            "an attempt that ended with a known error cannot retry or have an unknown outcome"
          )
        )
        .toList

  private def unknownEffectOutcomeErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      retryAt: Option[Instant],
      outcomeUnknown: Boolean
  ): List[WriterError] =
    if !outcomeUnknown then Nil
    else
      state
        .getOrElse(EntityName("trackedEffect"), Map.empty)
        .get(trackedEffectId.toRef)
        .flatMap(TrackedEffectCodec.decodeFromMap(_).toOption) match
        // Retrying an unknown provider outcome is safe only when the provider contract is
        // idempotent. At-most-once work must park so a human can resolve the ambiguity.
        case Some(trackedEffect) if trackedEffect.deliveryMode == EffectDeliveryMode.AtMostOnce =>
          List(
            WriterError.InvalidEffectLifecycle(
              trackedEffectId.toRef,
              "an outcome-unknown AtMostOnce attempt must use EffectNeedsManualReconciliation"
            )
          )
        case Some(trackedEffect)
            if retryAt.isEmpty && !trackedEffect.canFailTerminallyWhenOutcomeUnknown =>
          List(
            WriterError.InvalidEffectLifecycle(
              trackedEffectId.toRef,
              "an outcome-unknown attempt without a retry must use EffectNeedsManualReconciliation"
            )
          )
        case _ => Nil

  private def effectDispatchFailureErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect]
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      List(
        Option.unless(
          trackedEffect.status.isAwaitingDispatch
        )(s"cannot fail dispatch from ${trackedEffect.status}"),
        Option.unless(trackedEffect.attempts.forall(_.outcome.isDefined))(
          "cannot record a known dispatch failure while a provider attempt remains open"
        ),
        Option.when(
          trackedEffect.hasUnknownOutcome && !trackedEffect.canFailTerminallyWhenOutcomeUnknown
        )("a dispatch after an unknown provider outcome must park, not fail")
      ).flatten
    }

  private def effectReconciliationResolutionErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      resolution: EffectReconciliationResolution,
      explanation: String,
      resolvedBy: RefTo[User],
      isParkRepairSuperseded: Boolean
  ): List[WriterError] =
    val explanationErrors =
      if explanation.trim.nonEmpty then Nil
      else List(WriterError.EmptyEffectReconciliationExplanation)
    val stateErrors = state
      .getOrElse(EntityName("trackedEffect"), Map.empty)
      .get(trackedEffectId.toRef)
      .flatMap(TrackedEffectCodec.decodeFromMap(_).toOption) match
      case Some(trackedEffect) if trackedEffect.status.isParkedForReconciliation =>
        val repairError = resolution match
          case EffectReconciliationResolution.Refire =>
            Option.when(isParkRepairSuperseded)("a refire always ends the park's repair mark")
          case EffectReconciliationResolution.ConfirmedSucceeded |
              EffectReconciliationResolution.ConfirmedFailed =>
            parkRepairError(trackedEffect, isParkRepairSuperseded)
        repairError.toList.map(WriterError.InvalidEffectLifecycle(trackedEffectId.toRef, _))
      case Some(trackedEffect) =>
        List(
          WriterError.InvalidEffectReconciliationState(
            trackedEffectId.toRef,
            trackedEffect.status.toString
          )
        )
      case None =>
        List(WriterError.MissingRef(EntityName("trackedEffect"), trackedEffectId.toRef))
    val principalErrors = effectReconciliationPrincipalErrors(state, resolvedBy)
    explanationErrors ++ stateErrors ++ principalErrors

  private def effectReconciliationPrincipalErrors(
      state: RawDb,
      resolvedBy: RefTo[User]
  ): List[WriterError] =
    if resolvedBy == FrameworkPrincipal.SupervisorAdmin then Nil
    else
      state.get(EntityName("user")).flatMap(_.get(resolvedBy.toRef)) match
        case Some(_) => Nil
        case None => List(WriterError.MissingRef(EntityName("user"), resolvedBy.toRef))

  private def validateJobEventErrors(
      state: RawDb,
      event: Event
  ): Option[List[WriterError]] = event match
    case request @ Event.JobRequested(_, jobId, jobType, _, _, _, _, _, _, dataMode, _) =>
      Some(jobRequestErrors(jobId, jobType, dataMode) ++ carrierRequestErrors(state, request))
    case Event.JobMaterialized(
          _,
          jobId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint,
          _
        ) =>
      Some(
        jobMaterializationErrors(
          state,
          jobId,
          preparedPayload,
          preparedVersion,
          schemaFingerprint,
          payloadFingerprint
        )
      )
    case Event.JobSkipped(_, jobId, reason, _) =>
      Some(jobSkipErrors(state, jobId, reason))
    case Event.JobAttempted(_, jobId, attemptNumber, workerId, startedAt, leaseUntil) =>
      Some(jobAttemptErrors(state, jobId, attemptNumber, workerId, startedAt, leaseUntil))
    case Event.JobLeaseRenewed(
          _,
          jobId,
          attemptNumber,
          workerId,
          previousLeaseUntil,
          renewedAt,
          leaseUntil
        ) =>
      Some(
        jobLeaseRenewalErrors(
          state,
          jobId,
          attemptNumber,
          workerId,
          previousLeaseUntil,
          renewedAt,
          leaseUntil
        )
      )
    case Event.JobSucceeded(_, jobId, attemptNumber, _) =>
      Some(closeJobAttemptErrors(state, jobId, attemptNumber))
    case Event.JobFailed(_, jobId, attemptNumber, _, _, _) =>
      Some(closeJobAttemptErrors(state, jobId, attemptNumber))
    case Event.JobCancelled(_, jobId, _, _) => Some(cancelJobErrors(state, jobId))
    case _ => None

  private def jobRequestErrors(
      jobId: RefTo[TrackedJob],
      jobType: String,
      dataMode: PersistedAsyncDataMode
  ): List[WriterError] = dataMode match
    case PersistedAsyncDataMode.MaterializeOnceAtExecution(version, fingerprint)
        if version <= 0 || fingerprint.trim.isEmpty =>
      List(
        WriterError.InvalidJobLifecycle(
          jobId.toRef,
          "materialized job requires a positive prepared version and schema fingerprint"
        )
      )
    case PersistedAsyncDataMode.BuiltInJob if !jobType.startsWith("__marcel.") =>
      List(
        WriterError.InvalidJobLifecycle(
          jobId.toRef,
          "BuiltInJob is reserved for built-in job types"
        )
      )
    case PersistedAsyncDataMode.BuiltInJob if jobType.startsWith("__marcel.") => Nil
    case PersistedAsyncDataMode.CapturedAtRequest if jobType.startsWith("__marcel.") => Nil
    case _ if jobType.startsWith("__marcel.") =>
      List(
        WriterError.InvalidJobLifecycle(
          jobId.toRef,
          "built-in job types must use BuiltInJob"
        )
      )
    case _ => Nil

  private def carrierRequestErrors(state: RawDb, request: Event.JobRequested): List[WriterError] =
    Carrier.requestedFor(request).toList.flatMap { job =>
      Carrier
        .effectRow(state, job.effect)
        .flatMap(effect => Carrier.requestError(state, effect, job))
        .map(WriterError.InvalidEffectLifecycle(job.effect.toRef, _))
    }

  private def jobMaterializationErrors(
      state: RawDb,
      jobId: RefTo[TrackedJob],
      preparedPayload: Json,
      preparedVersion: Int,
      schemaFingerprint: String,
      payloadFingerprint: String
  ): List[WriterError] =
    trackedJobLifecycleErrors(state, jobId) { job =>
      val isDeclaredDataMode = job.dataMode match
        case PersistedAsyncDataMode.MaterializeOnceAtExecution(version, fingerprint) =>
          version == preparedVersion && fingerprint == schemaFingerprint
        case _ => false
      List(
        Option.unless(isDeclaredDataMode)(
          "prepared version/schema does not match the requested data mode"
        ),
        Option.unless(job.preparedPayload.isEmpty)("job payload is already materialized"),
        Option.when(job.status.isTerminal)(s"cannot materialize a job from ${job.status}"),
        Option.unless(payloadFingerprint == AsyncPayloadFingerprint(preparedPayload))(
          "prepared payload fingerprint does not match canonical JSON"
        )
      ).flatten
    }

  private def jobSkipErrors(
      state: RawDb,
      jobId: RefTo[TrackedJob],
      reason: String
  ): List[WriterError] =
    trackedJobLifecycleErrors(state, jobId) { job =>
      List(
        Option.unless(reason.trim.nonEmpty)("skip reason must be non-empty"),
        Option.when(job.status.isTerminal)(s"cannot skip a job from ${job.status}")
      ).flatten
    }

  private def validateAuditEventErrors(event: Event): Option[List[WriterError]] = event match
    case Event.CommandInvoked(_, _, _, _, _) => Some(Nil)
    case Event.CommandRejected(_, _, _, _, _, _) => Some(Nil)
    case Event.AppEventProduced(_, _, _, _) => Some(Nil)
    case _ => None

  private def validateEntityCreatedErrors(
      defs: Map[EntityName, EntityDef[?]],
      db: TypedDb[Any],
      event: Event,
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      allowSystemEntities: Boolean,
      gate: WriteRowGate
  ): List[WriterError] =
    val state = db.rawDb
    defs.get(entity).fold(List(WriterError.UnknownEntity(entity))) { entityDef =>
      firstNonEmptyErrors(
        () => guardSystem(entityDef, allowSystemEntities).fold(List(_), _ => Nil),
        () => ensureNotExists(state, entity, ref).fold(List(_), _ => Nil),
        () => validateAllFieldsErrors(entityDef, data, ref, requireAllRequired = true, state),
        () => captureCreateErrors(entityDef, state, data),
        () => workflowCreateErrors(entityDef, data, allowSystemEntities),
        () => validateCandidateErrors(defs, db, event, entityDef),
        () => gateCreateErrors(defs, db, event, entityDef, gate)
      )
    }

  private def validateFieldUpdatedErrors(
      defs: Map[EntityName, EntityDef[?]],
      db: TypedDb[Any],
      event: Event,
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      transition: Option[String],
      allowSystemEntities: Boolean,
      gate: WriteRowGate
  ): List[WriterError] =
    val state = db.rawDb
    defs.get(entity).fold(List(WriterError.UnknownEntity(entity))) { entityDef =>
      firstNonEmptyErrors(
        () => guardSystemFieldUpdate(entityDef, allowSystemEntities).fold(List(_), _ => Nil),
        () => ensureExists(state, entity, ref).fold(List(_), _ => Nil),
        () => recordUpdateErrors(entityDef, data, allowSystemEntities),
        () =>
          // Authorization runs before field-level validation so out-of-scope rows do not leak
          // validation details through error codes.
          val preRow = state.get(entity).flatMap(_.get(ref)).getOrElse(Map.empty)
          updateAuthorizationErrors(entityDef, data, preRow, db, allowSystemEntities, gate)
        ,
        () => validateAllFieldsErrors(entityDef, data, ref, requireAllRequired = false, state),
        () =>
          workflowUpdateErrors(
            entityDef,
            state,
            entity,
            ref,
            data,
            transition,
            allowSystemEntities
          ),
        () => validateCandidateErrors(defs, db, event, entityDef)
      )
    }

  // Runs before any fold: replay translates attempts a live write must not need.
  private def trackedEffectUpdateErrors(
      defs: Map[EntityName, EntityDef[?]],
      events: List[Event],
      allowSystemEntities: Boolean
  ): List[WriterError] =
    events.flatMap {
      case Event.FieldUpdated(_, entity, ref, data, _, _)
          if entity == Projection.TrackedEffectEntity =>
        defs.get(entity).toList.flatMap { entityDef =>
          guardSystemFieldUpdate(entityDef, allowSystemEntities).fold(
            List(_),
            _ =>
              val linkError = Option.when(data.contains("execution"))(
                "only effect and job lifecycle events change an effect's execution link"
              )
              val attemptsError = data
                .get("attempts")
                .flatMap(_.as[List[EffectAttempt]].left.toOption)
                .map(failure => s"attempts must be effect attempts: ${failure.getMessage}")
              (linkError.toList ++ attemptsError.toList)
                .map(WriterError.InvalidEffectLifecycle(ref, _))
          )
        }
      case _ => Nil
    }

  private def validateEntityDeletedErrors(
      defs: Map[EntityName, EntityDef[?]],
      db: TypedDb[Any],
      entity: EntityName,
      ref: Ref,
      allowSystemEntities: Boolean,
      gate: WriteRowGate
  ): List[WriterError] =
    val state = db.rawDb
    defs.get(entity).fold(List(WriterError.UnknownEntity(entity))) { entityDef =>
      firstNonEmptyErrors(
        () => guardSystem(entityDef, allowSystemEntities).fold(List(_), _ => Nil),
        () => ensureExists(state, entity, ref).fold(List(_), _ => Nil),
        () =>
          val preRow = state.get(entity).flatMap(_.get(ref)).getOrElse(Map.empty)
          recordDeleteErrors(entityDef, preRow, allowSystemEntities)
        ,
        () =>
          val preRow = state.get(entity).flatMap(_.get(ref)).getOrElse(Map.empty)
          if entityDef.system then Nil else gate.check(WriteVerb.Delete, entityDef, preRow, db)
        ,
        () => workflowDeleteErrors(entityDef, state, entity, ref)
      )
    }

  private def firstNonEmptyErrors(
      validations: (() => List[WriterError])*
  ): List[WriterError] =
    validations.iterator.map(_()).find(_.nonEmpty).getOrElse(Nil)

  private def trackedEffectLifecycleErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect]
  )(check: TrackedEffect => List[String]): List[WriterError] =
    state
      .getOrElse(EntityName("trackedEffect"), Map.empty)
      .get(trackedEffectId.toRef)
      .flatMap(TrackedEffectCodec.decodeFromMap(_).toOption) match
      case None => List(WriterError.MissingRef(EntityName("trackedEffect"), trackedEffectId.toRef))
      case Some(trackedEffect) =>
        check(trackedEffect).map(WriterError.InvalidEffectLifecycle(trackedEffectId.toRef, _))

  private def closeEffectAttemptErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId)(openAttemptCloseErrors(_, attemptNumber))

  private def openAttemptCloseErrors(
      trackedEffect: TrackedEffect,
      attemptNumber: Int
  ): List[String] =
    val open = trackedEffect.attempts.filter(_.outcome.isEmpty)
    List(
      Option.unless(trackedEffect.status.isAttempting)(
        s"cannot close attempt $attemptNumber from ${trackedEffect.status}"
      ),
      Option.unless(
        trackedEffect.execution.openAttemptMaker == open.headOption.map(_.carrierAttempt)
      )("cannot close an attempt that no carrier attempt holds"),
      Option.unless(open.size == 1 && open.head.attemptNumber == attemptNumber)(
        s"attempt $attemptNumber must be the one matching open attempt"
      )
    ).flatten

  private def isEndedByLastAttempt(
      trackedEffect: TrackedEffect,
      failed: EffectStatus.Failed
  ): Boolean =
    trackedEffect.attempts.lastOption.exists {
      case EffectAttempt(_, _, _, Some(AttemptOutcome.FailedAttempt(_, _, at, knownError))) =>
        at == failed.at && knownError == failed.knownError
      case _ => false
    }

  private def effectParkErrors(
      state: RawDb,
      trackedEffectId: RefTo[TrackedEffect],
      attemptNumber: Int,
      parkReason: ManualParkReason
  ): List[WriterError] =
    trackedEffectLifecycleErrors(state, trackedEffectId) { trackedEffect =>
      trackedEffect.status match
        case EffectStatus.AutoReconciling(_, _) =>
          List(
            unknownAttemptError(trackedEffect, attemptNumber),
            parkReason match
              case _: ManualParkReason.AutomaticGaveUp => None
              case _: ManualParkReason.Unconsultable =>
                Some("automatic reconciliation hands an effect to a person only when it gives up")
          ).flatten
        case failed @ EffectStatus.Failed(_, _, _) =>
          val isClosedByThatFailure = isEndedByLastAttempt(trackedEffect, failed) &&
            trackedEffect.attempts.lastOption.exists(_.attemptNumber == attemptNumber)
          List(
            Option.unless(isClosedByThatFailure)(
              s"attempt $attemptNumber must be the failed attempt that ended the effect"
            ),
            Option.unless(trackedEffect.hasUnknownOutcome)(
              "a failed effect parks only when an earlier attempt's outcome is unknown"
            )
          ).flatten
        case EffectStatus.Queued | _: EffectStatus.Retrying
            if trackedEffect.attempts.forall(_.outcome.isDefined) =>
          List(
            Option.unless(trackedEffect.hasUnknownOutcome)(
              s"a ${trackedEffect.status} effect parks only after an unknown provider outcome"
            ),
            Option.unless(
              trackedEffect.attempts.lastOption.exists(_.attemptNumber == attemptNumber)
            )(
              s"attempt $attemptNumber must be the effect's last attempt"
            )
          ).flatten
        case EffectStatus.Queued | EffectStatus.Attempting | _: EffectStatus.Retrying |
            _: EffectStatus.Sent | _: EffectStatus.Skipped |
            _: EffectStatus.NeedsManualReconciliation =>
          openAttemptCloseErrors(trackedEffect, attemptNumber)
    }

  private def trackedJobLifecycleErrors(
      state: RawDb,
      trackedJobId: RefTo[TrackedJob]
  )(check: TrackedJob => List[String]): List[WriterError] =
    state
      .getOrElse(EntityName("trackedJob"), Map.empty)
      .get(trackedJobId.toRef)
      .flatMap(TrackedJobCodec.decodeFromMap(_).toOption) match
      case None => List(WriterError.MissingRef(EntityName("trackedJob"), trackedJobId.toRef))
      case Some(job) =>
        check(job).map(WriterError.InvalidJobLifecycle(trackedJobId.toRef, _))

  /** Structural floor for every NEW job claim. Due-time/lease-expiry races remain the worker's
    * atomic compare-and-append responsibility; this check only rejects shapes that can never be a
    * valid claim. Legacy ownerless/unleased attempts remain replayable because replay does not run
    * the writer.
    */
  private def jobAttemptErrors(
      state: RawDb,
      jobId: RefTo[TrackedJob],
      attemptNumber: Int,
      workerId: Option[String],
      startedAt: Instant,
      leaseUntil: Option[Instant]
  ): List[WriterError] =
    val shapeErrors = List(
      Option.when(attemptNumber <= 0)(
        WriterError.InvalidJobAttempt(jobId.toRef, "attemptNumber must be positive")
      ),
      Option.when(workerId.forall(_.trim.isEmpty))(
        WriterError.InvalidJobAttempt(jobId.toRef, "workerId must be concrete and non-blank")
      ),
      Option.when(leaseUntil.forall(_ <= startedAt))(
        WriterError.InvalidJobAttempt(
          jobId.toRef,
          "leaseUntil must be concrete and after startedAt"
        )
      )
    ).flatten

    val current = state
      .get(EntityName("trackedJob"))
      .flatMap(_.get(jobId.toRef))
    val stateErrors = current match
      case None => List(WriterError.MissingRef(EntityName("trackedJob"), jobId.toRef))
      case Some(raw) =>
        TrackedJobCodec.decodeFromMap(raw) match
          case Left(error) =>
            List(
              WriterError.InvalidJobAttempt(
                jobId.toRef,
                s"current row is not decodable: ${error.getMessage}"
              )
            )
          case Right(job) =>
            val expected = job.attempts.size + 1
            val sequenceErrors = Option
              .when(attemptNumber != expected)(
                WriterError.InvalidJobAttempt(
                  jobId.toRef,
                  s"attemptNumber must be the next number $expected, got $attemptNumber"
                )
              )
              .toList
            val eligible = job.status match
              case JobStatus.Queued | JobStatus.Retrying(_) => true
              case JobStatus.Attempting(_, _) =>
                job.attempts.lastOption.exists(_.outcome.isEmpty)
              case JobStatus.Succeeded(_) | JobStatus.Failed(_, _) | JobStatus.Cancelled(_, _) =>
                false
              case JobStatus.Skipped(_, _) => false
            val statusErrors = Option
              .when(!eligible)(
                WriterError.InvalidJobAttempt(
                  jobId.toRef,
                  s"job status ${job.status} is not eligible for a new attempt"
                )
              )
              .toList
            sequenceErrors ++ statusErrors

    shapeErrors ++ stateErrors

  /** Structural floor for every NEW heartbeat. The worker's conditional append decides ownership
    * atomically under the writer lock; these checks make malformed direct/internal writes fail
    * closed instead of silently changing a live attempt's fence.
    */
  private def jobLeaseRenewalErrors(
      state: RawDb,
      jobId: RefTo[TrackedJob],
      attemptNumber: Int,
      workerId: String,
      previousLeaseUntil: Instant,
      renewedAt: Instant,
      leaseUntil: Instant
  ): List[WriterError] =
    def invalid(reason: String): WriterError =
      WriterError.InvalidJobLeaseRenewal(jobId.toRef, reason)

    val shapeErrors = List(
      Option.when(attemptNumber <= 0)(invalid("attemptNumber must be positive")),
      Option.when(workerId.trim.isEmpty)(invalid("workerId must be non-blank")),
      Option.when(renewedAt >= previousLeaseUntil)(
        invalid("renewedAt must be before the current lease expiry")
      ),
      Option.when(leaseUntil <= previousLeaseUntil)(
        invalid("leaseUntil must strictly extend the current lease")
      )
    ).flatten

    val stateErrors = state
      .get(EntityName("trackedJob"))
      .flatMap(_.get(jobId.toRef)) match
      case None => List(WriterError.MissingRef(EntityName("trackedJob"), jobId.toRef))
      case Some(raw) =>
        TrackedJobCodec.decodeFromMap(raw) match
          case Left(error) =>
            List(invalid(s"current row is not decodable: ${error.getMessage}"))
          case Right(job) =>
            val currentAttempt = job.attempts.lastOption
            val exactStatus =
              job.status == JobStatus.Attempting(Some(workerId), Some(previousLeaseUntil))
            val exactAttempt = currentAttempt.exists { attempt =>
              attempt.attemptNumber == attemptNumber &&
              attempt.workerId.contains(workerId) &&
              attempt.leaseUntil.contains(previousLeaseUntil) &&
              attempt.outcome.isEmpty &&
              renewedAt >= attempt.startedAt
            }
            Option
              .when(!exactStatus || !exactAttempt)(
                invalid(
                  "attempt number, owner, previous lease, and open status must match current state"
                )
              )
              .toList

    shapeErrors ++ stateErrors

  /** A job outcome may close only the exact attempt currently owned by the projection. Worker
    * lease/time fencing stays in the writer-locked conditional append; this structural floor
    * prevents malformed internal callers from closing an old, missing, or already-closed attempt.
    */
  private def closeJobAttemptErrors(
      state: RawDb,
      jobId: RefTo[TrackedJob],
      attemptNumber: Int
  ): List[WriterError] =
    def invalid(reason: String): WriterError =
      WriterError.InvalidJobOutcome(jobId.toRef, reason)

    state.get(EntityName("trackedJob")).flatMap(_.get(jobId.toRef)) match
      case None => List(WriterError.MissingRef(EntityName("trackedJob"), jobId.toRef))
      case Some(raw) =>
        TrackedJobCodec.decodeFromMap(raw) match
          case Left(error) => List(invalid(s"current row is not decodable: ${error.getMessage}"))
          case Right(job) =>
            val exactOpenAttempt = job.attempts.lastOption.exists { attempt =>
              attempt.attemptNumber == attemptNumber && attempt.outcome.isEmpty
            }
            Option
              .when(!job.status.isAttempting || !exactOpenAttempt)(
                invalid(s"attempt $attemptNumber must be the exact currently open attempt")
              )
              .toList

  /** Cancellation terminalizes active work but may never rewrite an existing terminal result. */
  private def cancelJobErrors(
      state: RawDb,
      jobId: RefTo[TrackedJob]
  ): List[WriterError] =
    def invalid(reason: String): WriterError =
      WriterError.InvalidJobOutcome(jobId.toRef, reason)

    state.get(EntityName("trackedJob")).flatMap(_.get(jobId.toRef)) match
      case None => List(WriterError.MissingRef(EntityName("trackedJob"), jobId.toRef))
      case Some(raw) =>
        TrackedJobCodec.decodeFromMap(raw) match
          case Left(error) => List(invalid(s"current row is not decodable: ${error.getMessage}"))
          case Right(job) =>
            Option
              .when(job.status.isTerminal)(invalid(s"job status ${job.status} is already terminal"))
              .toList

  private def guardSystem(
      ed: EntityDef[?],
      allowSystemEntities: Boolean
  ): Either[WriterError, Unit] =
    if ed.system && !allowSystemEntities then Left(WriterError.SystemEntityNotWritable(ed.name))
    else Right(())

  /** Structural checks (non-empty set, target exists) run on EVERY path, system included — a
    * migration granting to a missing user would otherwise persist an event that projects to
    * nothing, silently. Only the authorization layers (registry membership, grantor rule) are
    * bypassed for system paths: migrations may grant orphaned/reserved scopes by design, and they
    * have no grantor to judge. In-batch creates are visible here (validation folds `applyEvent`),
    * so create-user + grant in one migration batch passes.
    */
  private def scopeMutationErrors(
      db: TypedDb[Any],
      userId: RefTo[User],
      scopes: Set[PermissionScope],
      allowSystemEntities: Boolean,
      gate: WriteRowGate,
      registry: ScopeRegistry[Any]
  ): List[WriterError] =
    if scopes.isEmpty then List(WriterError.EmptyScopeMutation(userId.toRef))
    else
      db.rawDb.get(EntityName("user")).flatMap(_.get(userId.toRef)) match
        case None => List(WriterError.MissingRef(EntityName("user"), userId.toRef))
        case Some(row) =>
          // Deliberate skip, not a missing check: system paths bypass registry membership and
          // the grantor rule so migrations can revoke orphans / grant reserved scopes (see
          // scaladoc). Tightening this to a full registry check breaks that pattern.
          if allowSystemEntities then Nil
          else
            val unknown =
              scopes.toList.filterNot(registry.contains).map(WriterError.UnknownScope.apply)
            if unknown.nonEmpty then unknown
            // `row` is the TARGET user's current state (the rule's subject — "who may have
            // scopes changed"); the GRANTOR (the command actor) was captured inside the gate
            // when `WriteRules.gate(actor, ...)` bound this invocation's principal.
            else gate.checkUserScopes(row, db)

  /** System entities are not writable from app paths via `FieldUpdated` — including `User`. Scope
    * mutations no longer ride a `"scopes"`-shaped carve-out here: they are native
    * `UserScopesGranted/Revoked` events, validated by `scopeMutationErrors` (registry membership
    * plus the declared `userScopesGrantedBy` rule) and constructible only through the framework's
    * `ScopeGrant` capability. One privileged path, greppable.
    */
  private def guardSystemFieldUpdate(
      ed: EntityDef[?],
      allowSystemEntities: Boolean
  ): Either[WriterError, Unit] =
    if !ed.system || allowSystemEntities then Right(())
    else Left(WriterError.SystemEntityNotWritable(ed.name))

  /** Row-level authorization for a `FieldUpdated`, judged against the PRE-STATE row:
    *
    *   1. the `@ownedBy` owner field is immutable through update paths unless the principal may
    *      reassign (system paths, `overridesWritePolicy` commands); 2. the entity's declared write
    *      rule must allow `Update` for this actor on this row. System entities never reach here
    *      from app paths (`guardSystemFieldUpdate` rejected already); system paths pass.
    */
  private def updateAuthorizationErrors(
      ed: EntityDef[?],
      data: Map[String, Json],
      preRow: EntityInstance,
      db: TypedDb[Any],
      allowSystemEntities: Boolean,
      gate: WriteRowGate
  ): List[WriterError] =
    if ed.system then
      // Defense-in-depth: unreachable today (guardSystemFieldUpdate already rejected app-path
      // system updates), but if a future carve-out relaxes that guard, this must NOT silently
      // pass — reject again rather than trust the earlier layer.
      if allowSystemEntities then Nil
      else List(WriterError.SystemEntityNotWritable(ed.name))
    else
      val ownerErrors = ed.ownership match
        case Some(field) if data.contains(field) && !gate.allowsOwnerReassignment =>
          List(WriterError.OwnerFieldImmutable(ed.name, field))
        case _ => Nil
      if ownerErrors.nonEmpty then ownerErrors
      else gate.check(WriteVerb.Update, ed, preRow, db)

  /** Row-level authorization for an `EntityCreated`, judged against the CANDIDATE row (the row as
    * the projection will materialize it: framework fields injected, defaults applied). Runs after
    * structural + candidate validation so the rule always sees a decodable row. This is where a
    * handler-injected foreign owner dies: the candidate's `@ownedBy` field must satisfy the
    * entity's write rule (`ownedBy` ⇒ owner == actor ⇒ `NOT_OWNER` otherwise).
    */
  private def gateCreateErrors(
      defs: Map[EntityName, EntityDef[?]],
      db: TypedDb[Any],
      ev: Event,
      ed: EntityDef[?],
      gate: WriteRowGate
  ): List[WriterError] =
    if ed.system then Nil
    else
      val projected = Projection.applyEvent(db.rawDb, ev, defs)
      val candidate = ev match
        case Event.EntityCreated(_, entity, ref, _, _) =>
          projected.get(entity).flatMap(_.get(ref))
        case _ => None
      candidate match
        case None => Nil
        case Some(row) => gate.check(WriteVerb.Create, ed, row, db)

  /** Workflow enforcement on create: when the entity declares a state machine and the payload
    * carries the workflow field, the value must be the declared initial state. An absent field is
    * fine — either the enum default applies (boot validates default == initial) or the
    * required-field check already fired. System paths (migrations, seeds) may create rows
    * mid-lifecycle, so the check is skipped under `allowSystemEntities`.
    */
  private def workflowCreateErrors(
      ed: EntityDef[?],
      data: Map[String, Json],
      allowSystemEntities: Boolean
  ): List[WriterError] =
    ed.workflow match
      case Some(wf) if !allowSystemEntities =>
        data.get(wf.field).flatMap(_.asString) match
          case Some(v) if v != wf.initial =>
            List(WriterError.InvalidInitialState(ed.name, wf.field, wf.initial, v))
          case _ => Nil
      case _ => Nil

  /** Workflow enforcement on update — for EVERY writer client, including migrations and system
    * handlers (a state machine that bends for some write paths is not a state machine):
    *   - a row sitting in a terminal state is frozen: any `FieldUpdated` is rejected;
    *   - a patch that moves the workflow field must follow a declared edge;
    *   - a `transition` label must be EARNED: the patch must perform exactly the named edge. Labels
    *     drive `OnTransition` dispatch and the audit trail, so an unverified label would let any
    *     hand-rolled update spoof reactions ("approve" jobs firing off a title rename);
    *   - when parallel transitions declare the same move, the label is what identifies the edge, so
    *     an unlabelled patch performing it is rejected instead of picked arbitrarily;
    *   - a row with NO current workflow state (predates the state machine / written outside it) may
    *     not have its workflow field written except by the system path (migration backfill). The
    *     boot backstop already fails loudly on such rows; this is defense in depth for the same
    *     gap.
    */
  private def workflowUpdateErrors(
      ed: EntityDef[?],
      state: RawDb,
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json],
      transitionLabel: Option[String],
      allowSystemEntities: Boolean
  ): List[WriterError] =
    ed.workflow match
      case None =>
        transitionLabel match
          case Some(label) =>
            List(
              WriterError.InvalidTransitionLabel(entity, label, "entity declares no workflow")
            )
          case None => Nil
      case Some(wf) =>
        val current = state
          .get(entity)
          .flatMap(_.get(ref))
          .flatMap(_.get(wf.field))
          .flatMap(_.asString)
        val patchTo = data.get(wf.field).flatMap(_.asString)
        current match
          case Some(from) if wf.terminal.contains(from) =>
            List(WriterError.TerminalStateFrozen(entity, wf.field, from))
          case Some(from) =>
            (transitionLabel, patchTo) match
              case (Some(label), None) =>
                List(
                  WriterError.InvalidTransitionLabel(
                    entity,
                    label,
                    s"the patch does not touch the workflow field '${wf.field}'"
                  )
                )
              case (Some(label), Some(to)) =>
                val edges = wf.edgesFor(from, to)
                if edges.isEmpty then
                  List(WriterError.IllegalTransition(entity, wf.field, from, to))
                else if edges.exists(_.name == label) then Nil
                else
                  List(
                    WriterError.InvalidTransitionLabel(
                      entity,
                      label,
                      s"'$from' -> '$to' is ${edges.map(_.name).mkString("'", "' / '", "'")}"
                    )
                  )
              case (None, Some(to))
                  if to != from && ed.recordPolicy.kind == RecordKind.LifecycleRecord =>
                List(
                  WriterError.InvalidTransitionLabel(
                    entity,
                    "<missing>",
                    s"lifecycle records must use the declared '$from' -> '$to' transition"
                  )
                )
              case (None, Some(to)) if to != from =>
                val edges = wf.edgesFor(from, to)
                // Parallel edges share the move but not their meaning: an unlabelled patch would
                // leave the audit trail, `OnTransition` dispatch and the transition facts unable
                // to tell `customer-cancel` from `admin-cancel`, so the label stops being optional.
                if edges.isEmpty then
                  List(WriterError.IllegalTransition(entity, wf.field, from, to))
                else if edges.sizeIs > 1 then
                  List(
                    WriterError.InvalidTransitionLabel(
                      entity,
                      "<missing>",
                      s"'$from' -> '$to' is declared by parallel transitions " +
                        s"${edges.map(_.name).mkString("'", "' / '", "'")} — name the one performed"
                    )
                  )
                else Nil
              case _ => Nil
          case None =>
            transitionLabel match
              case Some(label) =>
                List(
                  WriterError.InvalidTransitionLabel(
                    entity,
                    label,
                    "the row has no current workflow state"
                  )
                )
              case None =>
                if patchTo.isDefined && !allowSystemEntities then
                  List(WriterError.MissingWorkflowState(entity, wf.field))
                else Nil

  private def recordUpdateErrors(
      ed: EntityDef[?],
      data: Map[String, Json],
      allowSystemEntities: Boolean
  ): List[WriterError] =
    if allowSystemEntities then Nil
    else
      ed.recordPolicy.kind match
        case RecordKind.CurrentState => Nil
        case RecordKind.ImmutableRecord =>
          List(WriterError.ImmutableRecordUpdated(ed.name))
        case RecordKind.LifecycleRecord =>
          ed.recordPolicy.lifecycleField.orElse(ed.workflow.map(_.field)) match
            case None => List(WriterError.LifecycleRecordMissingWorkflow(ed.name))
            case Some(field) =>
              val illegal = data.keySet - field
              if illegal.isEmpty then Nil
              else List(WriterError.LifecycleTermsUpdated(ed.name, illegal.toList.sorted))

  private def recordDeleteErrors(
      ed: EntityDef[?],
      row: Map[String, Json],
      allowSystemEntities: Boolean
  ): List[WriterError] =
    if allowSystemEntities || ed.ephemeral then Nil
    else
      ed.recordPolicy.kind match
        case RecordKind.CurrentState => Nil
        case RecordKind.ImmutableRecord => List(WriterError.DurableRecordDeleted(ed.name))
        case RecordKind.LifecycleRecord =>
          val field = ed.recordPolicy.lifecycleField.orElse(ed.workflow.map(_.field))
          val workflowDeletable =
            ed.workflow.iterator.flatMap(_.deletableFrom.iterator.flatten).toSet
          val deletable = ed.recordPolicy.deletableFrom ++ workflowDeletable
          val current = field.flatMap(row.get).flatMap(_.asString)
          if current.exists(deletable) then Nil
          else List(WriterError.DurableRecordDeleted(ed.name))

  private def captureCreateErrors(
      ed: EntityDef[?],
      state: RawDb,
      data: Map[String, Json]
  ): List[WriterError] =
    ed.recordPolicy.references.flatMap { reference =>
      if reference.mode != RecordReferenceMode.Capture then Nil
      else
        ed.fields.get(reference.field) match
          case Some(FieldDef.Ref(_, targetEntity, _)) =>
            data.get(reference.field).flatMap(_.asString) match
              case None => Nil
              case Some(targetRef) =>
                state.get(targetEntity).flatMap(_.get(Ref(targetRef))) match
                  case None => Nil // ordinary ref integrity reports the missing target
                  case Some(source) =>
                    reference.capturedFields.flatMap { captured =>
                      val actual = data.get(captured.target)
                      val isFaithful = RecordCapture.capturedValue(ed, captured, source) match
                        case Right(expected) => actual == expected
                        case Left(_) => false
                      if isFaithful then Nil
                      else
                        List(
                          WriterError.CapturedFieldMismatch(
                            ed.name,
                            captured.target,
                            targetEntity,
                            captured.source
                          )
                        )
                    }
          case _ => Nil
    }

  private def transitionFactErrors(
      defs: Map[EntityName, EntityDef[?]],
      initialState: RawDb,
      events: List[Event]
  ): List[WriterError] =
    events
      .foldLeft((initialState, List.empty[WriterError])) { case ((state, errors), event) =>
        val nextErrors = event match
          case Event.FieldUpdated(_, entity, ref, data, _, Some(label)) =>
            defs.get(entity).toList.flatMap { definition =>
              definition.recordPolicy.transitionFacts.filter(_.transition == label).flatMap {
                requirement =>
                  val matches = events.collect {
                    case created @ Event.EntityCreated(_, factEntity, _, factData, _)
                        if factEntity == requirement.entity &&
                          factData
                            .get(requirement.subjectField)
                            .flatMap(_.asString)
                            .contains(ref.value) =>
                      created
                  }
                  if matches.size != 1 then
                    List(
                      WriterError.TransitionFactCardinality(
                        entity,
                        label,
                        requirement.entity,
                        matches.size
                      )
                    )
                  else
                    val factKind = defs.get(requirement.entity).map(_.recordPolicy.kind)
                    val kindErrors =
                      if factKind.contains(RecordKind.ImmutableRecord) then Nil
                      else List(WriterError.TransitionFactNotImmutable(requirement.entity))
                    val lifecycleField =
                      definition.recordPolicy.lifecycleField.orElse(
                        definition.workflow.map(_.field)
                      )
                    val from = lifecycleField
                      .flatMap(value => state.get(entity).flatMap(_.get(ref)).flatMap(_.get(value)))
                    val to = lifecycleField.flatMap(data.get)
                    val edgeErrors = List(
                      requirement.fromField.flatMap(field =>
                        Option.unless(from.exists(matches.head.data.get(field).contains))(
                          WriterError.TransitionFactEdgeMismatch(requirement.entity, field, "from")
                        )
                      ),
                      requirement.toField.flatMap(field =>
                        Option.unless(to.exists(matches.head.data.get(field).contains))(
                          WriterError.TransitionFactEdgeMismatch(requirement.entity, field, "to")
                        )
                      )
                    ).flatten
                    kindErrors ++ edgeErrors
              }
            }
          case _ => Nil
        (Projection.applyEvent(state, event, defs), errors ++ nextErrors)
      }
      ._2

  /** Workflow enforcement on delete: when the state machine declares `deletableFrom`, rows may only
    * be deleted while sitting in one of those states. Without the declaration, any state is
    * deletable.
    */
  private def workflowDeleteErrors(
      ed: EntityDef[?],
      state: RawDb,
      entity: EntityName,
      ref: Ref
  ): List[WriterError] =
    ed.workflow.toList.flatMap { wf =>
      wf.deletableFrom match
        case None => Nil
        case Some(allowed) =>
          state
            .get(entity)
            .flatMap(_.get(ref))
            .flatMap(_.get(wf.field))
            .flatMap(_.asString) match
            case Some(s) if !allowed.contains(s) =>
              List(WriterError.DeleteForbiddenInState(entity, wf.field, s))
            case _ => Nil
    }

  private def ensureExists(state: RawDb, entity: EntityName, ref: Ref): Either[WriterError, Unit] =
    if state.get(entity).flatMap(_.get(ref)).isDefined then Right(())
    else Left(WriterError.MissingRef(entity, ref))

  // Creating at an occupied ref would silently replace the existing row (projection upserts) —
  // reject it so id collisions surface as an error instead of data loss.
  private def ensureNotExists(
      state: RawDb,
      entity: EntityName,
      ref: Ref
  ): Either[WriterError, Unit] =
    if state.get(entity).flatMap(_.get(ref)).isEmpty then Right(())
    else Left(WriterError.RefAlreadyExists(entity, ref))

  private def validateAllFieldsErrors(
      ed: EntityDef[?],
      data: Map[String, Json],
      ref: Ref,
      requireAllRequired: Boolean,
      state: RawDb
  ): List[WriterError] =
    // Framework-managed fields (id/createdAt/updatedAt) are populated by the runtime, never
    // present in the event payload — exclude them from both the unknown-field check (they could
    // appear in raw EntityCreated data; we tolerate but ignore) and the required-field check
    // (required from the case class's POV, but never user-supplied). The projection re-pins all
    // three, so a tolerated payload value is genuinely ignored — but a payload id that DISAGREES
    // with the event ref is almost certainly a caller bug (e.g. encoding the wrong instance), so
    // it fails loudly instead of being silently discarded.
    val frameworkKeys: Set[String] = ed.frameworkFields match
      case Some(ff) => Set(ff.id, ff.createdAt, ff.updatedAt)
      case None => Set.empty

    val idMismatchErrs: List[WriterError] = ed.frameworkFields match
      case Some(ff) =>
        data.get(ff.id) match
          case Some(v) if v != Json.fromString(ref.value) =>
            List(WriterError.FrameworkIdMismatch(ed.name, ff.id, ref, v.noSpaces))
          case _ => Nil
      case None => Nil

    val unknownErrs: List[WriterError] =
      data.keysIterator
        .filter(k => !ed.fields.contains(k) && !frameworkKeys.contains(k))
        .map { k =>
          WriterError.UnknownField(ed.name, k)
        }
        .toList

    val requiredErrs: List[WriterError] =
      if !requireAllRequired then Nil
      else
        ed.fields.collect {
          case (fname, fd)
              if fd.required && !data.contains(fname) && fd.defaultValue.isEmpty &&
                !frameworkKeys.contains(fname) =>
            WriterError.RequiredFieldMissing(ed.name, fname)
        }.toList

    val typeErrs: List[WriterError] =
      data.iterator.flatMap { case (fname, v) =>
        ed.fields.get(fname).flatMap(fd => checkType(fname, fd, v, state))
      }.toList

    val constraintErrs: List[WriterError] =
      data.iterator.flatMap { case (fname, v) =>
        if v.isNull then Iterator.empty
        else
          ed.fields.get(fname).iterator.flatMap { fd =>
            FieldValueRules
              .validate(fname, fd, ed.fieldConstraints.getOrElse(fname, Nil), v)
              .map(WriterError.ValidationFailed.apply)
          }
      }.toList

    idMismatchErrs ++ unknownErrs ++ requiredErrs ++ typeErrs ++ constraintErrs

  private def validateCandidateErrors[A](
      defs: Map[EntityName, EntityDef[?]],
      db: TypedDb[Any],
      event: Event,
      ed: EntityDef[A]
  ): List[WriterError] =
    val projected = Projection.applyEvent(db.rawDb, event, defs)
    val candidate = event match
      case Event.EntityCreated(_, entity, ref, _, _) =>
        projected.get(entity).flatMap(_.get(ref)).map(entity -> _)
      case Event.FieldUpdated(_, entity, ref, _, _, _) =>
        projected.get(entity).flatMap(_.get(ref)).map(entity -> _)
      case _ => None
    candidate match
      case None => Nil
      case Some((entity, data)) =>
        decodeInstance(data)(using ed.decoder) match
          case Left(failure) => List(WriterError.UndecodableCandidate(entity, failure))
          case Right(value) =>
            val identityErrors = value match
              case membership: AppMembership =>
                AccessIdentity.reassignmentErrors(
                  db.view[AppMembership].find(membership.id).flatMap(_.userId),
                  membership.userId
                )
              case application: AccessApplication =>
                AccessIdentity.reassignmentErrors(
                  db.view[AccessApplication].find(application.id).flatMap(_.userId),
                  application.userId
                )
              case _ => Nil
            (ed.validator.validate(value) ++ identityErrors).map(WriterError.ValidationFailed.apply)

  private def checkType(
      fname: String,
      fd: FieldDef,
      v: Json,
      state: RawDb
  ): Option[WriterError] =
    // Explicit `null` on an optional field is the "clear this value" signal — emitted by
    // `entity.update` when a `.copy(field = None)` transition flips an `Option[T]` from
    // `Some(v)` to `None`, by cascade `Nullify`, and by any future "unset" path. The projection
    // writes the null into the instance map and the circe decoder reads it back as `None`.
    // Required fields still reject null (must carry a valid typed value). For required fields
    // the legitimate way to express absence is to omit the key entirely on FieldUpdated, which
    // already works (validation just doesn't run).
    if v.isNull && !fd.required then None
    else checkNonNullType(fname, fd, v, state)

  // complexity-allow: keep one case per FieldDef variant.
  private def checkNonNullType(
      fname: String,
      fd: FieldDef,
      v: Json,
      state: RawDb
  ): Option[WriterError] =
    def mismatch(reason: Option[TypeMismatchReason]): Option[WriterError] =
      reason.map(WriterError.TypeMismatch(fname, _))
    fd match
      case FieldDef.Str(_, _) => mismatch(Option.unless(v.isString)(TypeMismatchReason.Text))
      case FieldDef.Num(_, _, _) => mismatch(Option.unless(v.isNumber)(TypeMismatchReason.Number))
      case FieldDef.Bool(_, _) =>
        mismatch(Option.unless(v.isBoolean)(TypeMismatchReason.TrueOrFalse))
      case FieldDef.DateOnly(_, _) =>
        mismatch(
          Option.unless(v.asString.exists(FieldSanity.isCalendarDate))(
            TypeMismatchReason.CalendarDate
          )
        )
      case FieldDef.DateTime(_, _) => mismatch(epochMillisMismatch(v))
      case FieldDef.Money(_, _, _) => mismatch(centsMismatch(v))
      case FieldDef.Duration(_, _) =>
        mismatch(Option.when(v.asNumber.flatMap(_.toLong).isEmpty)(TypeMismatchReason.Milliseconds))
      case FieldDef.DateTimeInterval(_, _) | FieldDef.DateInterval(_, _, _) |
          FieldDef.MonthInterval(_, _, _) | FieldDef.TimeOfDayInterval(_, _) =>
        IntervalField
          .error(fname, fd, v)
          .map(WriterError.ValidationFailed.apply)
          .orElse(mismatch(intervalEndpoints(v).view.flatMap(endpointMismatch(fd, _)).headOption))
      case FieldDef.Enum(_, _, vs, _) =>
        Option.unless(v.asString.exists(vs.contains))(WriterError.InvalidEnumValue(fname, vs))
      case FieldDef.Ref(_, refEntity, _) => checkRef(fname, refEntity, v, state)
      case FieldDef.File(_) =>
        mismatch(Option.unless(v.as[StoredFileRef].isRight)(TypeMismatchReason.StoredFileKey))
      // Json escape hatch: any non-null JSON value passes. Decoder failures surface at read time,
      // not write time — same trade we accept for log-replay safety on schema drift.
      case FieldDef.Json(_) => None

  private def intervalEndpoints(v: Json): List[Json] =
    List("start", "end").flatMap(endpoint => v.hcursor.downField(endpoint).focus)

  private def endpointMismatch(fd: FieldDef, endpoint: Json): Option[TypeMismatchReason] =
    fd match
      case FieldDef.DateTimeInterval(_, _) => epochMillisMismatch(endpoint)
      case FieldDef.DateInterval(_, _, _) =>
        Option.unless(endpoint.asString.exists(FieldSanity.isCalendarDate))(
          TypeMismatchReason.CalendarDate
        )
      case FieldDef.MonthInterval(_, _, _) | FieldDef.TimeOfDayInterval(_, _) | FieldDef.Str(_, _) |
          FieldDef.Num(_, _, _) | FieldDef.Bool(_, _) | FieldDef.DateOnly(_, _) |
          FieldDef.DateTime(_, _) | FieldDef.Money(_, _, _) | FieldDef.Duration(_, _) |
          FieldDef.Enum(_, _, _, _) | FieldDef.Ref(_, _, _) | FieldDef.File(_) | FieldDef.Json(_) =>
        None

  private def epochMillisMismatch(v: Json): Option[TypeMismatchReason] =
    v.asNumber.flatMap(_.toLong) match
      case None => Some(TypeMismatchReason.EpochMillis)
      case Some(ms) =>
        FieldSanity.checkDateTimeMs(ms).map {
          case FieldSanity.DateTimeIssue.LooksLikeSeconds =>
            TypeMismatchReason.EpochMillisLooksLikeSeconds(ms)
          case FieldSanity.DateTimeIssue.OutOfRange => TypeMismatchReason.EpochMillisOutOfRange(ms)
        }

  private def centsMismatch(v: Json): Option[TypeMismatchReason] =
    v.asNumber.flatMap(_.toLong) match
      case None => Some(TypeMismatchReason.Cents)
      case Some(cents) =>
        Option.unless(FieldSanity.moneyCentsInRange(cents))(
          TypeMismatchReason.CentsOutOfRange(cents)
        )

  private def checkRef(
      fname: String,
      refEntity: EntityName,
      v: Json,
      state: RawDb
  ): Option[WriterError] =
    v.asString match
      case None => Some(WriterError.TypeMismatch(fname, TypeMismatchReason.Text))
      case Some(refStr) =>
        Option.unless(state.get(refEntity).flatMap(_.get(Ref(refStr))).isDefined)(
          WriterError.RefNotFound(fname, refStr, refEntity)
        )

/** Value-level sanity checks shared by the writer (server side) and `SchemaForm` (client side), so
  * a value rejected at write time is also rejected by client-side form validation and vice versa.
  *
  * Deliberately dependency-free: this file cross-compiles to Scala.js and a 10-line Gregorian check
  * beats pulling java.time into the writer.
  */
private[marcel] object FieldSanity:

  /** True iff `s` has the `YYYY-MM-DD` shape AND is a real Gregorian calendar date (month 1-12, day
    * within the month, Feb 29 only on leap years). The previous regex-only check let `2026-99-99`
    * into the log.
    */
  def isCalendarDate(s: String): Boolean =
    if !s.matches("\\d{4}-\\d{2}-\\d{2}") then false
    else
      val year = s.substring(0, 4).toInt
      val month = s.substring(5, 7).toInt
      val day = s.substring(8, 10).toInt
      val leap = (year % 4 == 0 && year % 100 != 0) || year % 400 == 0
      val daysInMonth = month match
        case 2 => if leap then 29 else 28
        case 4 | 6 | 9 | 11 => 30
        case _ => 31
      month >= 1 && month <= 12 && day >= 1 && day <= daysInMonth

  // DateTime sanity bounds (epoch millis). Deliberately generous — the goal is to catch unit
  // confusion loudly at write time, not to constrain app domains:
  //   - [1900-01-01, 2200-01-01] covers any plausible app instant;
  //   - values in [0, 1e11) decode to Jan 1970 – Mar 1973 and are overwhelmingly epoch SECONDS
  //     written where millis were expected (the classic `currentTimeMillis / 1000` or
  //     external-API-returns-seconds bug), so they are rejected too. Genuine instants in that
  //     3-year window lose out — an accepted trade for catching the far more common bug.
  //     Pre-1970 instants are negative millis and unaffected.
  val DateTimeMinMs: Long = -2208988800000L // 1900-01-01T00:00:00Z
  val DateTimeMaxMs: Long = 7258118400000L // 2200-01-01T00:00:00Z
  val SecondsSuspicionMaxMs: Long = 100000000000L // ~1973-03-03; epoch seconds land below this

  enum DateTimeIssue:
    case OutOfRange, LooksLikeSeconds

  def checkDateTimeMs(ms: Long): Option[DateTimeIssue] =
    if ms < DateTimeMinMs || ms > DateTimeMaxMs then Some(DateTimeIssue.OutOfRange)
    else if ms >= 0L && ms < SecondsSuspicionMaxMs then Some(DateTimeIssue.LooksLikeSeconds)
    else None

  // Money sanity bound (cents). Magnitude above 1e15 cents (1e13 in major units — roughly 100x
  // world GDP in USD) is never a real amount; it is float-multiplication corruption or a
  // micro-unit mixup. Written as an explicit two-sided comparison because `math.abs(Long.MinValue)`
  // is still negative and would slip through an abs-based check.
  val MoneyMaxAbsCents: Long = 1000000000000000L

  def moneyCentsInRange(cents: Long): Boolean =
    cents >= -MoneyMaxAbsCents && cents <= MoneyMaxAbsCents
