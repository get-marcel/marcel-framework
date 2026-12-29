package marcel.effects

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.read.*
import scala.annotation.unused
import scala.util.control.NonFatal

abstract class EffectHandler[-S, -Ports, E <: EffectRequested[Err], Err] private[marcel] (using
    val meta: EffectRequestedMeta[E]
):

  def systemWriteScope: AsyncWriteScope = AsyncWriteScope.none

  def retryPolicy: RetryPolicy = RetryPolicy.default

  /** Serializes matching keys; defaults to the first context ref. */
  def groupKey(req: E): String =
    meta.extractContext(req).headOption.map(_.value).getOrElse("")

  // The completion may re-run on newer state; the provider call never does.
  // One attempt allows one unsafe registered-port operation.
  // Start unsafe port calls here; Futures lose the attempt scope.
  private[marcel] def callProvider(req: E, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[Err], TypedDb[S] => List[EventDraft]]

  /** Compensate domain state after a terminal effect failure. */
  private[marcel] def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[Err])(using
      db: TypedDb[S]
  ): List[EventDraft]

  private[marcel] def onNeedsManualReconciliation(
      req: E,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[S]
  ): List[EventDraft]

  private[marcel] def preparationDraftsFromJson(
      @unused effect: TrackedEffect,
      @unused preparedAt: Instant,
      @unused ctx: EffectCtx,
      @unused db: TypedDb[Any]
  ): Either[HandlerFailure.Unrunnable, List[EventDraft]] = Right(Nil)

  private[marcel] def callProviderTracked(
      effect: TrackedEffect,
      ctx: EffectCtx,
      ports: Ports
  )(using NonIdempotentWriteEffect): Either[HandlerFailure, LocalCompletion] =
    decodedRequest(effect.payload).flatMap(req =>
      callProvider(req, ctx, ports).left
        .map(failure => HandlerFailure.Port(failure.mapKnown(encoded)))
        .map(complete => LocalCompletion(db => complete(db.as[S])))
    )

  /** Its lookup takes the context of the original provider attempt. */
  private[marcel] def reconciliationMode(@unused effect: TrackedEffect): ReconciliationMode[Ports] =
    ReconciliationMode.Manual

  private[marcel] def confirmedSuccessTracked(
      @unused effect: TrackedEffect,
      @unused ctx: EffectCtx
  ): Either[HandlerFailure.Unrunnable, Option[LocalCompletion]] = Right(None)

  private[marcel] final def onTerminalFailureFromJson(
      payload: Json,
      ctx: EffectCtx,
      failure: TerminalFailure[Json],
      db: TypedDb[Any]
  ): Either[HandlerFailure.Unrunnable, List[EventDraft]] =
    decodedRequest(payload).map { req =>
      given TypedDb[S] = db.as[S]
      onTerminalFailure(req, ctx, decoded(failure))
    }

  /** `effect`'s stored request; unrunnable when this handler does not accept its persisted data
    * mode or no longer decodes it.
    */
  private[marcel] final def storedRequest(
      effect: TrackedEffect
  ): Either[HandlerFailure.Unrunnable, E] =
    if meta.acceptsPersistedDataMode(effect.dataMode) then decodedRequest(effect.payload)
    else
      Left(
        HandlerFailure.Unrunnable(
          s"persisted data mode ${effect.dataMode} of ${meta.effectType} differs from handler " +
            s"metadata ${meta.persistedDataMode}"
        )
      )

  private[marcel] final def decodedRequest(payload: Json): Either[HandlerFailure.Unrunnable, E] =
    meta.decoder
      .decodeJson(payload)
      .left
      .map(err =>
        HandlerFailure.Unrunnable(
          s"payload decode failed for ${meta.effectType}: ${err.getMessage}"
        )
      )

  private[marcel] final def encoded(error: Err): EncodedKnownError =
    EncodedKnownError(meta.knownErrorEncoder(error), error.toString)

  private def decoded(failure: TerminalFailure[Json]): TerminalFailure[Err] = failure match
    case TerminalFailure.Known(json) =>
      meta.knownErrorDecoder
        .decodeJson(json)
        .fold(
          err =>
            TerminalFailure.Unrunnable(
              s"known error decode failed for ${meta.effectType}: ${err.getMessage}"
            )(failure.attempts),
          TerminalFailure.Known(_)(failure.attempts)
        )
    case TerminalFailure.RetriesExhausted(detail) =>
      TerminalFailure.RetriesExhausted(detail)(failure.attempts)
    case TerminalFailure.Unrunnable(detail) => TerminalFailure.Unrunnable(detail)(failure.attempts)
    case TerminalFailure.ConfirmedByOperator(explanation) =>
      TerminalFailure.ConfirmedByOperator(explanation)(failure.attempts)

  private[marcel] final def onNeedsManualReconciliationFromJson(
      payload: Json,
      ctx: EffectCtx,
      required: ReconciliationRequired,
      db: TypedDb[Any]
  ): Either[HandlerFailure.Unrunnable, List[EventDraft]] =
    decodedRequest(payload).map { req =>
      given TypedDb[S] = db.as[S]
      onNeedsManualReconciliation(req, ctx, required)
    }

abstract class CapturedEffectHandler[-S, -Ports, E <: EffectRequested[Err], Err, Result](using
    requestedMeta: EffectRequestedMeta[E],
    resultShape: ResultShape[Result]
) extends EffectHandler[S, Ports, E, Err](using requestedMeta):

  require(
    meta.dataMode == EffectDataMode.CapturedAtRequest,
    s"${meta.effectType} handler requires EffectRequested.captured"
  )

  def currentGuard(
      @unused req: E
  )(using @unused db: TypedDb[S]): CurrentGuard = CurrentGuard.Proceed

  def execute(req: E, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[Err], Result]

  def onSucceeded(req: E, ctx: EffectCtx, result: Result)(using db: TypedDb[S]): List[EventDraft]

  def onSkipped(req: E, ctx: EffectCtx, reason: String)(using db: TypedDb[S]): List[EventDraft]

  def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[Err])(using
      db: TypedDb[S]
  ): List[EventDraft]

  def onNeedsManualReconciliation(req: E, ctx: EffectCtx, required: ReconciliationRequired)(using
      db: TypedDb[S]
  ): List[EventDraft]

  def reconciliation: Reconciliation[S, Ports, E, Err, Result] = Reconciliation.Manual

  final override private[marcel] def reconciliationMode(
      effect: TrackedEffect
  ): ReconciliationMode[Ports] =
    Reconciliation.resolved(reconciliation, storedRequest(effect), encoded)((req, result, ctx) =>
      LocalCompletion(db => onSucceeded(req, ctx, result)(using db.as[S]))
    )

  final override private[marcel] def confirmedSuccessTracked(
      effect: TrackedEffect,
      ctx: EffectCtx
  ): Either[HandlerFailure.Unrunnable, Option[LocalCompletion]] =
    decodedRequest(effect.payload).map(req =>
      resultShape.withoutData.map(result =>
        LocalCompletion(db => onSucceeded(req, ctx, result)(using db.as[S]))
      )
    )

  final override private[marcel] def preparationDraftsFromJson(
      effect: TrackedEffect,
      preparedAt: Instant,
      ctx: EffectCtx,
      db: TypedDb[Any]
  ): Either[HandlerFailure.Unrunnable, List[EventDraft]] =
    decodedRequest(effect.payload)
      .map { req =>
        given TypedDb[S] = db.as[S]
        currentGuard(req) match
          case CurrentGuard.Proceed => Nil
          case CurrentGuard.Skip(reason) =>
            val appDrafts =
              try AppCodeFailure.contained(onSkipped(req, ctx, reason))
              catch
                case NonFatal(error) =>
                  System.err.println(
                    s"[marcel] async hook failed effect=${meta.effectType} hook=onSkipped error=${error.getClass.getName}: ${error.getMessage}"
                  )
                  Nil
            EventDraft.EffectSkipped(effect.id, reason, preparedAt) :: appDrafts
      }

  final override private[marcel] def callProvider(
      req: E,
      ctx: EffectCtx,
      ports: Ports
  )(using cap: NonIdempotentWriteEffect): Either[PortFailure[Err], TypedDb[S] => List[EventDraft]] =
    execute(req, ctx, ports).map(result => db => onSucceeded(req, ctx, result)(using db))

abstract class MaterializedEffectHandler[
    -S,
    -Ports,
    E <: EffectRequested[Err],
    Err,
    Prepared,
    Result
](using
    requestedMeta: EffectRequestedMeta[E],
    resultShape: ResultShape[Result]
) extends EffectHandler[S, Ports, E, Err](using requestedMeta):

  require(
    meta.dataMode == EffectDataMode.MaterializeOnceAtExecution,
    s"${meta.effectType} handler requires EffectRequested.materialized"
  )

  def prepare(req: E)(using db: TypedDb[S]): Preparation[Prepared, Err]

  def execute(prepared: Prepared, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[Err], Result]

  def onSucceeded(req: E, ctx: EffectCtx, prepared: Prepared, result: Result)(using
      db: TypedDb[S]
  ): List[EventDraft]

  def onSkipped(req: E, ctx: EffectCtx, reason: String)(using db: TypedDb[S]): List[EventDraft]

  def onTerminalFailure(req: E, ctx: EffectCtx, failure: TerminalFailure[Err])(using
      db: TypedDb[S]
  ): List[EventDraft]

  def onNeedsManualReconciliation(req: E, ctx: EffectCtx, required: ReconciliationRequired)(using
      db: TypedDb[S]
  ): List[EventDraft]

  def reconciliation: Reconciliation[S, Ports, PreparedCall[E, Prepared], Err, Result] =
    Reconciliation.Manual

  final override private[marcel] def reconciliationMode(
      effect: TrackedEffect
  ): ReconciliationMode[Ports] =
    Reconciliation.resolved(reconciliation, storedCall(effect), encoded)((call, result, ctx) =>
      LocalCompletion(db => onSucceeded(call.request, ctx, call.prepared, result)(using db.as[S]))
    )

  private def storedCall(
      effect: TrackedEffect
  ): Either[HandlerFailure.Unrunnable, PreparedCall[E, Prepared]] =
    storedRequest(effect).flatMap(_ => preparedCall(effect))

  final override private[marcel] def confirmedSuccessTracked(
      effect: TrackedEffect,
      ctx: EffectCtx
  ): Either[HandlerFailure.Unrunnable, Option[LocalCompletion]] =
    preparedCall(effect).map(call =>
      resultShape.withoutData.map(result =>
        LocalCompletion(db => onSucceeded(call.request, ctx, call.prepared, result)(using db.as[S]))
      )
    )

  final override private[marcel] def preparationDraftsFromJson(
      effect: TrackedEffect,
      preparedAt: Instant,
      ctx: EffectCtx,
      db: TypedDb[Any]
  ): Either[HandlerFailure.Unrunnable, List[EventDraft]] =
    if effect.preparedPayload.nonEmpty then Right(Nil)
    else
      decodedRequest(effect.payload)
        .map { req =>
          given TypedDb[S] = db.as[S]
          prepare(req) match
            case Preparation.Ready(value) =>
              val codec = meta.preparedCodec.getOrElse(
                throw new IllegalStateException(s"${meta.effectType} has no prepared codec")
              )
              val json = codec.encode(value)
              List(
                EventDraft.EffectMaterialized(
                  effect.id,
                  json,
                  codec.version,
                  codec.schemaFingerprint,
                  AsyncPayloadFingerprint(json),
                  preparedAt
                )
              )
            case Preparation.Skip(reason) =>
              val appDrafts =
                try AppCodeFailure.contained(onSkipped(req, ctx, reason))
                catch
                  case NonFatal(error) =>
                    System.err.println(
                      s"[marcel] async hook failed effect=${meta.effectType} hook=onSkipped error=${error.getClass.getName}: ${error.getMessage}"
                    )
                    Nil
              EventDraft.EffectSkipped(effect.id, reason, preparedAt) :: appDrafts
            case Preparation.Fail(knownError) =>
              val appDrafts =
                try
                  AppCodeFailure.contained(
                    onTerminalFailure(
                      req,
                      ctx,
                      TerminalFailure.Known(knownError)(effect.attempts.size)
                    )
                  )
                catch
                  case NonFatal(error) =>
                    System.err.println(
                      s"[marcel] async hook failed effect=${meta.effectType} hook=onTerminalFailure error=${error.getClass.getName}: ${error.getMessage}"
                    )
                    Nil
              val known = encoded(knownError)
              EventDraft.EffectDispatchFailed(
                effect.id,
                known.description,
                preparedAt,
                Some(known.json)
              ) :: appDrafts
        }

  final override private[marcel] def callProvider(
      req: E,
      ctx: EffectCtx,
      ports: Ports
  )(using cap: NonIdempotentWriteEffect): Either[PortFailure[Err], TypedDb[S] => List[EventDraft]] =
    throw new IllegalStateException(
      s"${meta.effectType} materialized handler was invoked without its tracked prepared payload"
    )

  final override private[marcel] def callProviderTracked(
      effect: TrackedEffect,
      ctx: EffectCtx,
      ports: Ports
  )(using NonIdempotentWriteEffect): Either[HandlerFailure, LocalCompletion] =
    for
      call <- preparedCall(effect)
      result <- execute(call.prepared, ctx, ports).left
        .map(failure => HandlerFailure.Port(failure.mapKnown(encoded)))
    yield LocalCompletion(db =>
      onSucceeded(call.request, ctx, call.prepared, result)(using db.as[S])
    )

  private def preparedCall(
      effect: TrackedEffect
  ): Either[HandlerFailure.Unrunnable, PreparedCall[E, Prepared]] =
    def unrunnable(detail: String): HandlerFailure.Unrunnable =
      HandlerFailure.Unrunnable(s"${meta.effectType} $detail")
    for
      req <- decodedRequest(effect.payload)
      json <- effect.preparedPayload.toRight(unrunnable("has no persisted prepared payload"))
      _ <- Either.cond(
        effect.preparedPayloadFingerprint.contains(AsyncPayloadFingerprint(json)),
        (),
        unrunnable("prepared payload fingerprint mismatch")
      )
      codec <- meta.preparedCodec.toRight(unrunnable("has no prepared codec"))
      storedVersion <- effect.preparedVersion.toRight(unrunnable("has no prepared version"))
      storedFingerprint <- effect.preparedSchemaFingerprint.toRight(
        unrunnable("has no prepared schema fingerprint")
      )
      prepared <- codec
        .decodeVersioned(storedVersion, storedFingerprint, json)
        .left
        .map(err => unrunnable(s"prepared payload decode failed: $err"))
    yield PreparedCall(req, prepared.asInstanceOf[Prepared])

// Recomputed against fresh state each append round.
private[marcel] final class LocalCompletion(val drafts: TypedDb[Any] => List[EventDraft])
