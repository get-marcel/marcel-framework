package marcel.effects

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.MarcelPrimitive
import marcel.jobs.*
import marcel.read.*

import java.time.Instant

import cats.syntax.all.*
import io.circe.{Codec, Encoder, Json}

/** Framework-owned per-effect projection record: one row per emitted effect, reflecting its
  * recorded outcome and every operator resolution.
  *
  * Apps never declare this entity in their own `Schema` — the framework injects it into
  * `RuntimeOptions.entities` at boot. App-defined `CommandHandler`s cannot emit events touching it;
  * only the internal effect-worker path can. Apps read it through `db.trackedEffects[E]` (typed
  * query layer, see [[TrackedEffectQuery]]).
  *
  * `effectType` is the simple class name of the originating `EffectRequested` subtype (e.g.
  * `"OnboardingEmailRequested"`). It's the discriminator the worker uses to dispatch to the right
  * `EffectHandler[E]` and the query layer uses to filter rows by type.
  *
  * `payload` is the opaque JSON encoding of the originating case class. The query layer decodes it
  * back to `E` lazily using the `EffectRequestedMeta[E]` codec, so apps see typed values without
  * the framework knowing every concrete effect type at compile time.
  *
  * In `ProviderIdempotent` mode the row's `id` is persisted as the provider key and remains stable
  * across retries/refires. In `AtMostOnce` mode no provider key is exposed.
  *
  * `context` is the list of entity refs this effect is "about", auto-extracted from `RefTo[?]`
  * fields on the originating case class by `EffectRequested.captured/materialized`. Heterogeneous
  * (refs can target different entity types), so it's stored as `List[Ref]` not `List[RefTo[X]]`.
  * The query layer uses it for `.forEntity(user)`-style lookups without payload introspection.
  *
  * `localCompletionFailure` marks app-authored completion or compensation drafts the writer
  * rejected after the provider outcome settled; the provider status stays authoritative and the
  * mark schedules no provider call. Attempts up to `reconciledThroughAttempt`, the last attempt
  * when an operator last refired the effect, no longer count as unknown.
  */
@systemEntity
case class TrackedEffect(
    id: RefTo[TrackedEffect],
    createdAt: Instant,
    updatedAt: Instant,
    effectType: String,
    deliveryMode: EffectDeliveryMode,
    providerIdempotencyKey: Option[String],
    payload: Json,
    context: List[Ref],
    status: EffectStatus,
    execution: ExecutionLink,
    attempts: List[EffectAttempt],
    localCompletionFailure: Option[EffectLocalCompletionFailure],
    reconciledThroughAttempt: Option[Int],
    principalKind: JobPrincipalKind,
    principalActorId: Option[String],
    principalSystemScope: AsyncWriteScope,
    dataMode: PersistedAsyncDataMode = PersistedAsyncDataMode.CapturedAtRequest,
    preparedPayload: Option[Json] = None,
    preparedVersion: Option[Int] = None,
    preparedSchemaFingerprint: Option[String] = None,
    preparedPayloadFingerprint: Option[String] = None,
    materializedAt: Option[Instant] = None
) extends Entity[TrackedEffect] derives MarcelCodec, MarcelEntity:
  /** None while no carrier is linked, or when the linked job row no longer exists. */
  def carrierJob(using db: TypedDb[Any]): Option[TrackedJob] =
    execution.linkedCarrier.resolve

  /** Only the holder may call the provider. */
  private[marcel] def isProviderAttemptHeldBy(attempt: CarrierAttempt): Boolean =
    status.isAttempting && execution == ExecutionLink.Attempting(attempt)

  /** The provider attempt `maker` opened; a carrier attempt opens at most one. */
  private[marcel] def attemptMadeBy(maker: CarrierAttempt): Option[EffectAttempt] =
    attempts.findLast(_.carrierAttempt == maker)

  /** The latest attempt since the last operator refire whose provider outcome is unknown: the one
    * automatic reconciliation looks up.
    */
  private[marcel] def unknownAttempt: Option[EffectAttempt] =
    attempts.findLast(attempt =>
      reconciledThroughAttempt.forall(attempt.attemptNumber > _) && attempt.outcome.exists {
        case _: AttemptOutcome.OutcomeUnknown => true
        case _: AttemptOutcome.Succeeded | _: AttemptOutcome.FailedAttempt => false
      }
    )

  private[marcel] def consultableUnknownAttempt: Option[EffectAttempt] = status match
    case EffectStatus.NeedsManualReconciliation(parkReason, _, _)
        if parkReason.cause.canReconcileAutomatically =>
      unknownAttempt
    case _ => None

  private[marcel] def recordErrors: List[String] =
    val keyError = deliveryMode match
      case EffectDeliveryMode.ProviderIdempotent =>
        Option.unless(providerIdempotencyKey.contains(id.value))(
          s"ProviderIdempotent requires providerIdempotencyKey='${id.value}'"
        )
      case EffectDeliveryMode.AtMostOnce =>
        Option.when(providerIdempotencyKey.isDefined)(
          "AtMostOnce must not carry a provider idempotency key"
        )
    keyError.toList ++ attempts.zipWithIndex.collect {
      case (attempt, index) if attempt.attemptNumber != index + 1 =>
        s"effect attempts must be contiguous; position ${index + 1} carries " +
          s"${attempt.attemptNumber}"
    }

  private[marcel] def executionErrors: List[String] =
    val openCarrierAttempts = attempts.filter(_.outcome.isEmpty).map(_.carrierAttempt)
    val reconcilingErrors = List(
      Option.when(status.isAutoReconciling != execution.isInstanceOf[ExecutionLink.Reconciling])(
        s"$status must be linked to its reconciliation job, not $execution"
      )
    ).flatten
    val linkErrors = execution match
      case ExecutionLink.Attempting(_) | _: ExecutionLink.Recovering =>
        val maker = execution.openAttemptMaker.toList
        val recoveryErrors = execution match
          case ExecutionLink.Recovering(lost, carrier) =>
            List(
              Option.unless(deliveryMode == EffectDeliveryMode.AtMostOnce)(
                s"only an at-most-once attempt is recovered, not a $deliveryMode one"
              ),
              Option.when(lost.carrier == carrier)(
                s"carrier ${carrier.value} cannot recover its own attempt $lost"
              )
            ).flatten
          case _ => Nil
        List(
          Option.unless(status.isAttempting)(s"$status must not keep carrier link $execution"),
          Option.unless(openCarrierAttempts == maker)(
            s"$execution must hold the one open provider attempt, not $openCarrierAttempts"
          )
        ).flatten ++ recoveryErrors
      case ExecutionLink.Queued(_) | ExecutionLink.Idle | _: ExecutionLink.Reconciling =>
        List(
          Option.when(status.isAttempting)(
            s"Attempting requires the carrier attempt holding its open attempt, not $execution"
          ),
          Option.unless(openCarrierAttempts.isEmpty)(
            s"$execution must not leave provider attempts open by $openCarrierAttempts"
          ),
          Option.when(status.isTerminal && execution != ExecutionLink.Idle)(
            s"$status must not keep carrier link $execution"
          ),
          Option.when(status.isAutoReconciling && unknownAttempt.isEmpty)(
            "automatic reconciliation needs an attempt whose provider outcome is unknown"
          )
        ).flatten
    reconcilingErrors ++ linkErrors

  /** Convenience: provider-idempotent rows expose the TrackedEffect id as the destination key. The
    * same value survives every retry/refire; at-most-once rows return `None` and mask the generic
    * carrier-job key.
    */
  def idempotencyKey: Option[String] = providerIdempotencyKey

  def canFailTerminallyWhenOutcomeUnknown: Boolean =
    deliveryMode == EffectDeliveryMode.ProviderIdempotent &&
      TrackedEffect.isReservedEffectType(effectType)

  private[marcel] def hasUnknownOutcome: Boolean = unknownAttempt.isDefined

  /** The event that ends this park also ends its repair mark. */
  private[marcel] def hasParkRepairMark: Boolean =
    status.isParkedForReconciliation && localCompletionFailure.isDefined

  def principal: JobPrincipal = principalKind match
    case JobPrincipalKind.Actor =>
      JobPrincipal.Actor(principalActorId.map(RefTo[User].apply))
    case JobPrincipalKind.System => JobPrincipal.System(principalSystemScope)

object TrackedEffect extends MarcelEntityCompanion[TrackedEffect]:

  private val reservedEffectTypePrefix: String = "Marcel"

  def isReservedEffectType(effectType: String): Boolean =
    effectType.startsWith(reservedEffectTypePrefix) &&
      effectType.drop(reservedEffectTypePrefix.length).headOption.exists(_.isUpper)

/** The delivery contract is declared once per effect wire type and persisted with every request. It
  * is deliberately separate from retry policy: retry policy controls known-safe retries while this
  * mode controls what the worker may do when the previous outcome is unknown.
  */
enum EffectDeliveryMode derives MarcelCodec:
  /** At-least-once dispatch with a framework-minted stable provider key. Re-firing an unfinished
    * attempt is permitted by the declared provider deduplication contract.
    */
  case ProviderIdempotent

  /** Never re-fire an attempt whose outcome Marcel cannot prove. A crash-open or ambiguous attempt
    * reconciles automatically when the handler declares it and the cause names one call, and
    * otherwise parks in `NeedsManualReconciliation`; definitely-not-sent failures may still retry.
    */
  case AtMostOnce

object EffectDeliveryMode:
  private[marcel] given MarcelPrimitive[EffectDeliveryMode] = MarcelPrimitive.taggedEnum

/** Lifecycle state of a [[TrackedEffect]]. Automatic dispatch stops at `Sent`, `Failed`, `Skipped`,
  * or `NeedsManualReconciliation`; `AutoReconciling` ends as `Sent`, `Failed` or
  * `NeedsManualReconciliation`.
  */
enum EffectStatus:

  /** Just appended to the log. Worker hasn't picked it up yet. */
  case Queued

  /** Worker has claimed it and is calling the external destination right now. Crash recovery on
    * boot: provider-idempotent rows still in `Attempting` are re-fired with the same key;
    * at-most-once rows reconcile automatically or park in `NeedsManualReconciliation`, without
    * another provider call.
    */
  case Attempting

  /** Previous attempt failed with a retryable error AND attempts remaining. `retryAt` is the
    * earliest instant the worker will re-dispatch at.
    */
  case Retrying(retryAt: Instant)

  /** The effect's reconciliation job is looking up an unknown provider outcome without resending
    * the operation; `.awaited` answers stay pending. `since` is when the lookup phase started.
    */
  case AutoReconciling(trigger: AutoReconciliationTrigger, since: Instant)

  /** Terminal success. `at` is when the successful attempt completed. */
  case Sent(at: Instant)

  /** Terminal failure: the handler ended it with a known error, retries ran out, an effect that
    * fails on an unknown outcome had one, the effect could not run, or an operator confirmed it
    * failed. `reason` is the last error message (full history lives in `attempts`). `at` is when
    * the terminal decision was made. `knownError` is the known error that ended it, encoded with
    * the effect's error codec; `db.trackedEffects[E]` decodes it.
    */
  case Failed(reason: String, at: Instant, knownError: Option[Json] = None)

  /** Terminal successful suppression before the provider boundary was opened. */
  case Skipped(reason: String, at: Instant)

  /** Terminal for automatic dispatch. The provider may have committed; an administrator records an
    * explicit reconciliation resolution, unless a late definite provider success for a recovered
    * at-most-once attempt settles the row as `Sent` first. `reason` is the operator diagnostic. An
    * operator's success on a handler with automatic reconciliation, for a park whose cause names
    * one call a lookup can find, returns the effect to `AutoReconciling` for one lookup.
    */
  case NeedsManualReconciliation(parkReason: ManualParkReason, reason: String, at: Instant)

  private[marcel] def isTerminal: Boolean = this match
    case Queued | Attempting | _: Retrying | _: AutoReconciling => false
    case _: Sent | _: Failed | _: Skipped | _: NeedsManualReconciliation => true

  private[marcel] def isAwaitingDispatch: Boolean = this match
    case Queued | _: Retrying => true
    case Attempting | _: AutoReconciling | _: Sent | _: Failed | _: Skipped |
        _: NeedsManualReconciliation =>
      false

  private[marcel] def isAttempting: Boolean = this match
    case Attempting => true
    case Queued | _: Retrying | _: AutoReconciling | _: Sent | _: Failed | _: Skipped |
        _: NeedsManualReconciliation =>
      false

  private[marcel] def isAutoReconciling: Boolean = this match
    case _: AutoReconciling => true
    case Queued | Attempting | _: Retrying | _: Sent | _: Failed | _: Skipped |
        _: NeedsManualReconciliation =>
      false

  private[marcel] def isSent: Boolean = this match
    case _: Sent => true
    case Queued | Attempting | _: Retrying | _: AutoReconciling | _: Failed | _: Skipped |
        _: NeedsManualReconciliation =>
      false

  private[marcel] def isFailed: Boolean = this match
    case _: Failed => true
    case Queued | Attempting | _: Retrying | _: AutoReconciling | _: Sent | _: Skipped |
        _: NeedsManualReconciliation =>
      false

  /** Sent, failed or skipped: no later write changes the status; a repair mark can follow. */
  private[marcel] def isSettled: Boolean = this match
    case _: Sent | _: Failed | _: Skipped => true
    case Queued | Attempting | _: Retrying | _: AutoReconciling | _: NeedsManualReconciliation =>
      false

  private[marcel] def isParkedForReconciliation: Boolean = this match
    case _: NeedsManualReconciliation => true
    case Queued | Attempting | _: Retrying | _: AutoReconciling | _: Sent | _: Failed |
        _: Skipped =>
      false

  /** Whether the status still admits a late success; [[Carrier.settledAttempt]] decides whose. */
  private[marcel] def isAwaitingLateSuccess: Boolean =
    isParkedForReconciliation || isAutoReconciling

  private[marcel] def canRejectLocalCompletion: Boolean = this match
    case _: Sent | _: Failed | _: NeedsManualReconciliation => true
    case Queued | Attempting | _: Retrying | _: AutoReconciling | _: Skipped => false

  private[marcel] def failureKnownError: Option[Json] = this match
    case Failed(_, _, knownError) => knownError
    case Queued | Attempting | _: Retrying | _: AutoReconciling | _: Sent | _: Skipped |
        _: NeedsManualReconciliation =>
      None

object EffectStatus:
  given MarcelCodec[EffectStatus] =
    OptionalFields.omittedWhenAbsent(MarcelCodec.derived[EffectStatus], "Failed" -> "knownError")

enum EffectReconciliationResolution derives MarcelCodec:
  case ConfirmedSucceeded
  case ConfirmedFailed
  case Refire

/** One provider attempt of a tracked effect. `outcome` is None until Marcel has a durable decision.
  * Attempt numbers start at 1 and increase without gaps, and an attempt is durable before its
  * provider call, so a crash mid-call leaves it visible with no outcome.
  */
case class EffectAttempt(
    attemptNumber: Int,
    carrierAttempt: CarrierAttempt,
    startedAt: Instant,
    outcome: Option[AttemptOutcome]
) derives MarcelCodec

enum AttemptOutcome:
  case Succeeded(at: Instant)

  /** `knownError` is the known error that ended the attempt, encoded with the effect's error codec;
    * absent for every other failure.
    */
  case FailedAttempt(
      error: String,
      stack: Option[String],
      at: Instant,
      knownError: Option[Json] = None
  )

  /** `recoveredBy` is the carrier attempt that declared this attempt's outcome unknown after its
    * maker ended or was superseded; None when the maker decided the outcome itself. `gaveUpBy` is
    * the reconciliation job attempt that stopped looking the outcome up and handed it to a person.
    */
  case OutcomeUnknown(
      reason: String,
      at: Instant,
      recoveredBy: Option[CarrierAttempt] = None,
      gaveUpBy: Option[CarrierAttempt] = None
  )

object AttemptOutcome:
  given MarcelCodec[AttemptOutcome] =
    OptionalFields.omittedWhenAbsent(
      MarcelCodec.derived[AttemptOutcome],
      "FailedAttempt" -> "knownError",
      "OutcomeUnknown" -> "gaveUpBy"
    )

// Omit absent fields so rows from older logs re-encode unchanged.
private object OptionalFields:
  def omittedWhenAbsent[A](
      derived: MarcelCodec[A],
      variantFields: (String, String)*
  ): MarcelCodec[A] =
    val encoder = Encoder.AsObject.instance[A] { value =>
      variantFields.foldLeft(derived.encodeObject(value)) { case (encoded, (variant, field)) =>
        encoded(variant).flatMap(_.asObject) match
          case Some(fields) if fields(field).exists(_.isNull) =>
            encoded.add(variant, Json.fromJsonObject(fields.remove(field)))
          case _ => encoded
      }
    }
    MarcelCodec.Impl(Codec.AsObject.from(derived, encoder))

/** The provider outcome settled, but app-authored local completion or terminal-compensation drafts
  * were rejected by the writer/read fence. This is deliberately separate from [[EffectStatus]]: the
  * provider outcome remains authoritative, while operators and app diagnostics can repair local
  * state without re-firing the provider.
  */
case class EffectLocalCompletionFailure(reason: String, at: Instant) derives MarcelCodec

/** Encode/decode `TrackedEffect` to and from the `Map[String, Json]` shape the framework uses for
  * entity instances inside `RawDb`. Used by `Projection.applyEvent` to fold effect-lifecycle events
  * into the projected state without having to manipulate nested JSON manually.
  */
object TrackedEffectCodec:
  private val codec = summon[MarcelEntity[TrackedEffect]].entityDef

  def encodeAsMap(te: TrackedEffect): Map[String, Json] =
    marcel.core.encodeAsMap(te)(using codec.encoder)

  def decodeFromMap(data: Map[String, Json]): Either[io.circe.DecodingFailure, TrackedEffect] =
    codec.decoder.decodeJson(Json.fromFields(data))

  /** `update` with each attempt it writes in the format before 116.0.0 completed: its carrier
    * attempt is the one `current` records for that attempt number, and a legacy `recovery` on an
    * unknown outcome becomes `recoveredBy`. Left names an attempt that cannot be completed.
    */
  def withRecordedCarrierAttempts(
      current: Map[String, Json],
      update: Map[String, Json]
  ): Either[String, Map[String, Json]] =
    update.get(AttemptsField).flatMap(_.asArray).fold(update.asRight[String]) { written =>
      val recorded = current
        .get(AttemptsField)
        .flatMap(_.asArray)
        .getOrElse(Vector.empty)
        .flatMap(attempt =>
          attempt.hcursor
            .get[Int]("attemptNumber")
            .toOption
            .zip(attempt.hcursor.downField(CarrierAttemptField).focus)
        )
        .toMap
      def completed(attempt: Json): Either[String, Json] = attempt.asObject match
        case Some(fields) if !fields.contains(CarrierAttemptField) =>
          fields("attemptNumber")
            .flatMap(_.asNumber)
            .flatMap(_.toInt)
            .flatMap(recorded.get)
            .map(carrierAttempt =>
              Json.fromJsonObject(
                fields("outcome")
                  .fold(fields)(outcome => fields.add("outcome", withRecoveredBy(outcome)))
                  .add(CarrierAttemptField, carrierAttempt)
              )
            )
            .toRight(s"no recorded carrier attempt for legacy effect attempt ${attempt.noSpaces}")
        case _ => Right(attempt)
      written.toList
        .traverse(completed)
        .map(attempts => update.updated(AttemptsField, Json.fromValues(attempts)))
    }

  private def withRecoveredBy(outcome: Json): Json =
    outcome.hcursor.downField("OutcomeUnknown").focus.flatMap(_.asObject) match
      case Some(unknown) if !unknown.contains("recoveredBy") =>
        val recoveredBy = unknown("recovery").flatMap(_.asObject).flatMap { recovery =>
          for
            carrier <- recovery("executionJobId")
            attemptNumber <- recovery("recoveryAttemptNumber")
          yield Json.obj("carrier" -> carrier, "attemptNumber" -> attemptNumber)
        }
        Json.obj(
          "OutcomeUnknown" -> Json.fromJsonObject(
            unknown.remove("recovery").add("recoveredBy", recoveredBy.getOrElse(Json.Null))
          )
        )
      case _ => outcome

  private val AttemptsField = "attempts"
  private val CarrierAttemptField = "carrierAttempt"
