package marcel.effects

import marcel.async.{
  EffectDataMode,
  PersistedAsyncDataMode,
  PreparedCodec,
  PreparedPayloadMigration
}
import marcel.core.{EventDraft, Ref}

import io.circe.{Decoder, Encoder}

/** Marker trait on every case class that represents an async effect intent. The app declares `case
  * class OnboardingEmailRequested(user: RefTo[User], lang: String) extends
  * EffectRequested[EmailError]` (naming convention: past tense, `<X>Requested`) and adds the
  * auto-derived `EffectRequestedMeta[OnboardingEmailRequested]` to its app config; the framework
  * projects each emission into a [[TrackedEffect]] row and the worker dispatches to the registered
  * `EffectHandler[OnboardingEmailRequested]`.
  *
  * `Err` is the closed set of known errors the effect's handler can end with (its port's
  * `PortFailure.Known`), or `Nothing` when it has none. The framework persists a known error and
  * `db.trackedEffects[E]` hands it back decoded.
  *
  * All capability comes from [[EffectRequestedMeta]], produced by
  * `EffectRequested.captured[E](deliveryMode)` or
  * `EffectRequested.materialized[E, P](deliveryMode)` (companion-side `inline` macro). Don't extend
  * this directly without also providing the meta — the framework needs both.
  */
trait EffectRequested[Err]

/** Metadata for one `EffectRequested` case class, produced by one of the explicit `EffectRequested`
  * metadata constructors.
  *
  *   - `effectType`: simple class name of `E`. Used as the discriminator in
  *     `TrackedEffect.effectType` and as the registration key for `EffectHandler[E]`. **Renaming
  *     the case class is a breaking wire change** — existing log events referencing the old name
  *     won't match a renamed handler. Treat it like a command name.
  *   - `extractContext`: walks `E`'s `RefTo[?]` (and `Option[RefTo[?]]`, `List[RefTo[?]]`) fields
  *     and projects them to `List[Ref]`. Populates `TrackedEffect.context` so
  *     `db.trackedEffects[E].forEntity(user)` works without payload introspection.
  *   - `encoder` / `decoder`: case class codec, summoned at derivation time from scope. The
  *     framework stores `payload` as opaque `Json` in the log; this codec is what the worker uses
  *     to decode it back to `E` before calling the handler.
  */
final class EffectRequestedMeta[E <: EffectRequested[?]] private[marcel] (
    val effectType: String,
    val deliveryMode: EffectDeliveryMode,
    val dataMode: EffectDataMode,
    private[marcel] val preparedCodec: Option[PreparedCodec],
    val extractContext: E => List[Ref],
    val encoder: Encoder[E],
    val decoder: Decoder[E],
    private[marcel] val knownErrorEncoder: Encoder[EffectRequested.ErrorOf[E]],
    private[marcel] val knownErrorDecoder: Decoder[EffectRequested.ErrorOf[E]]
):
  private[marcel] val persistedDataMode: PersistedAsyncDataMode = dataMode match
    case EffectDataMode.CapturedAtRequest => PersistedAsyncDataMode.CapturedAtRequest
    case EffectDataMode.MaterializeOnceAtExecution =>
      val prepared = preparedCodec.getOrElse(
        throw new IllegalArgumentException(
          s"materialized effect '$effectType' is missing its prepared codec"
        )
      )
      PersistedAsyncDataMode.MaterializeOnceAtExecution(
        prepared.version,
        prepared.schemaFingerprint
      )

  private[marcel] def acceptsPersistedDataMode(mode: PersistedAsyncDataMode): Boolean =
    (dataMode, mode) match
      case (EffectDataMode.CapturedAtRequest, PersistedAsyncDataMode.CapturedAtRequest) => true
      case (
            EffectDataMode.MaterializeOnceAtExecution,
            PersistedAsyncDataMode.MaterializeOnceAtExecution(version, fingerprint)
          ) =>
        preparedCodec.exists(_.canRead(version, fingerprint))
      case _ => false

object EffectRequestedMeta:

  // Macros call this, not PreparedCodec: a direct call is a cycle.
  private[marcel] def preparedCodec[P](
      version: Int,
      schemaFingerprint: String,
      migrations: List[PreparedPayloadMigration]
  )(using Encoder[P], Decoder[P]): PreparedCodec =
    PreparedCodec[P](version, schemaFingerprint, migrations)

  // Only the macro calls this, after it checks the known error type.
  private[marcel] def fromMacro[E <: EffectRequested[?]](
      effectType: String,
      deliveryMode: EffectDeliveryMode,
      dataMode: EffectDataMode,
      preparedCodec: Option[PreparedCodec],
      extractContext: E => List[Ref],
      encoder: Encoder[E],
      decoder: Decoder[E],
      knownErrorEncoder: Encoder[EffectRequested.ErrorOf[E]],
      knownErrorDecoder: Decoder[EffectRequested.ErrorOf[E]]
  ): EffectRequestedMeta[E] =
    new EffectRequestedMeta[E](
      effectType,
      deliveryMode,
      dataMode,
      preparedCodec,
      extractContext,
      encoder,
      decoder,
      knownErrorEncoder,
      knownErrorDecoder
    )

object EffectRequested:

  type ErrorOf[E] = E match
    case EffectRequested[err] => err

  inline def captured[E <: EffectRequested[?]](
      deliveryMode: EffectDeliveryMode
  ): EffectRequestedMeta[E] =
    ${ EffectRequestedMacro.deriveCapturedImpl[E]('deliveryMode) }

  inline def materialized[E <: EffectRequested[?], Prepared](
      deliveryMode: EffectDeliveryMode,
      preparedVersion: Int = 1,
      migrations: List[PreparedPayloadMigration] = Nil
  ): EffectRequestedMeta[E] =
    ${
      EffectRequestedMacro.deriveMaterializedImpl[E, Prepared](
        'deliveryMode,
        'preparedVersion,
        'migrations
      )
    }

  /** Build the `EventDraft.EffectRequested` for an effect intent. Apps rarely call this directly —
    * the conversion below gives `OnboardingEmailRequested(...)` zero-ceremony placement inside a
    * handler's `List(...)` return. Exposed because it's also the spot to override if a future
    * effect type needs custom context-extraction (e.g. derive from a transient field that's not a
    * `RefTo[?]`).
    */
  def toDraft[E <: EffectRequested[?]](e: E)(using meta: EffectRequestedMeta[E]): EventDraft =
    EventDraft.EffectRequested(
      effectType = meta.effectType,
      payload = meta.encoder(e),
      context = meta.extractContext(e),
      deliveryMode = meta.deliveryMode,
      dataMode = meta.persistedDataMode
    )

  /** Implicit lift so an `EffectRequested` case class slots into `List[EventDraft]` directly:
    *
    * {{{
    * Right(List(
    *   user.draft,
    *   OnboardingEmailRequested(user.ref, "pt-BR")  // ← no .toDraft, no .enqueue
    * ))
    * }}}
    *
    * Resolves for any `E <: EffectRequested[?]` with a `given EffectRequestedMeta[E]` in scope. The
    * app gets this given automatically from `given m: EffectRequestedMeta[E] =
    * EffectRequested.captured[E](EffectDeliveryMode.ProviderIdempotent)` (or `AtMostOnce`) next to
    * the case class.
    */
  given conv[E <: EffectRequested[?]](using
      meta: EffectRequestedMeta[E]
  ): Conversion[E, EventDraft] =
    e => toDraft(e)

  /** Mark an effect emission as response-blocking: `POST /__marcel/commands/<name>` holds the HTTP
    * response until THIS effect reaches automatic terminal status (Sent / Skipped / Failed /
    * NeedsManualReconciliation) or `timeout` elapses. Per-emission, so one command can mix
    * disciplines — and timeouts:
    *
    * {{{
    * Right(List(
    *   order.update(_.copy(status = Charging)).draft,
    *   ChargeOrderRequested(order.id, cents).awaited(15.seconds),  // user waits for this
    *   OrderWebhookRequested(order.id)        // fire-and-forget, independent of the charge
    * ))
    * }}}
    *
    * Timeout is a soft landing, not an error: the response still returns 200 with the command's
    * patch, reporting `status: "pending"` for this effect; projected state keeps flowing over the
    * commits websocket, so the UI converges anyway. The effect itself runs post-commit through the
    * tracked-effect worker either way: provider-idempotent types retry across crashes with one
    * stable key; at-most-once types park unknown outcomes for reconciliation. Only the HTTP
    * response timing changes. Leave fire-and-forget effects (a welcome email, a webhook delivery)
    * unmarked: awaiting them only slows the response down.
    */
  extension [E <: EffectRequested[?]](e: E)(using meta: EffectRequestedMeta[E])
    def awaited(timeout: scala.concurrent.duration.FiniteDuration): EventDraft =
      require(
        timeout.toMillis > 0,
        s".awaited timeout must be positive, got $timeout — the response hold needs a real " +
          "budget (e.g. 15.seconds); for fire-and-forget just emit the intent unmarked"
      )
      toDraft(e) match
        case d: EventDraft.EffectRequested => d.copy(awaitedForMs = Some(timeout.toMillis))
        case other => other
