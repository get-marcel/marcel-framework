package marcel.effects

import marcel.core.*
import marcel.read.*

import java.time.Instant

/** Typed query surface over `TrackedEffect` rows for a specific effect type `E`. Returned by
  * `db.trackedEffects[E]` (or `RawDb.trackedEffects[E]`); chains into `.forEntity(ref)`, `.latest`,
  * `.failed`, etc. Apps consume this when wiring UI ("show a ✓ next to a user once their welcome
  * email landed") or when an admin tab surfaces deadletter rows.
  *
  * The framework holds `TrackedEffect.payload` as opaque `Json`; this query layer decodes it back
  * to `E` lazily using the [[EffectRequestedMeta]]'s decoder, so apps never see the raw JSON.
  */
final class TrackedEffectQuery[E <: EffectRequested[?]] private[effects] (
    rows: Map[Ref, EntityInstance],
    refs: Set[Ref],
    meta: EffectRequestedMeta[E]
):
  private lazy val found: List[TrackedEffect] = matching(narrowest)

  private def narrowest: List[TrackedEffectKey.Criterion] =
    refs.headOption.fold(
      EffectDeliveryMode.values.toList
        .map[TrackedEffectKey.Criterion](TrackedEffectKey.OfType(meta.effectType, _))
    )(ref => List(TrackedEffectKey.About(meta.effectType, ref)))

  private def matching(keys: List[TrackedEffectKey]): List[TrackedEffect] =
    TrackedEffectKey
      .effectsIn(rows, keys*)
      .flatMap {
        case (_, Right(effect)) => Some(effect)
        case (_, Left(err)) =>
          QueryDiagnostics.report(
            s"db.trackedEffects[${meta.effectType}]: TrackedEffect row decode failed: ${err.getMessage}"
          )
          None
      }
      .filter(effect => refs.subsetOf(effect.context.toSet))
      .sortBy(effect => (effect.createdAt, effect.id.value))

  /** Narrow to rows whose `context` contains the given ref. Heterogeneous targets are fine —
    * `RefTo[Account]` and `RefTo[Invoice]` both narrow against their respective context refs.
    */
  def forEntity(ref: Ref): TrackedEffectQuery[E] = new TrackedEffectQuery(rows, refs + ref, meta)

  /** Same as `forEntity(Ref)` but lifts a typed `RefTo[X]`. Handy at call sites where the ref's
    * target type carries useful context (`q.forEntity(user.id)` reads better than
    * `q.forEntity(user.id.toRef)`).
    *
    * `@targetName` disambiguates the JVM signature — `Ref` and `RefTo[X]` both erase to String.
    */
  @scala.annotation.targetName("forEntityRefTo")
  def forEntity[X](ref: RefTo[X]): TrackedEffectQuery[E] = forEntity(ref.toRef)

  /** All matching rows, oldest first (createdAt ascending). Includes terminal and in-flight. */
  def all: List[TrackedEffectRecord[E]] = found.flatMap(decode)

  /** Most recent matching row by `updatedAt`. `None` when there's no matching row at all. The
    * common shape for "show a ✓ next to this entity" UI — read `.latest.exists(_.status ==
    * EffectStatus.Sent(_))` and you're done.
    */
  def latest: Option[TrackedEffectRecord[E]] =
    if found.isEmpty then None
    else
      val newest = found.maxBy(_.updatedAt)
      decode(newest)

  /** Rows currently in a terminal failed state — what an admin deadletter UI shows. */
  def failed: List[TrackedEffectRecord[E]] =
    found.filter(_.status.isFailed).flatMap(decode)

  /** Rows still in flight, including effects whose unknown outcome is being looked up. */
  def pending: List[TrackedEffectRecord[E]] =
    matching(narrowest.map(TrackedEffectKey.PendingAnd(_))).flatMap(decode)

  /** Rows that completed successfully. */
  def succeeded: List[TrackedEffectRecord[E]] =
    found.filter(_.status.isSent).flatMap(decode)

  /** Rows whose provider outcome is unknown and require an explicit operator resolution. */
  def needsManualReconciliation: List[TrackedEffectRecord[E]] =
    found.filter(_.status.isParkedForReconciliation).flatMap(decode)

  /** Rows whose app-authored local completion or terminal compensation was rejected after the
    * provider outcome settled. This filter identifies local repair work without suggesting a
    * provider re-fire; the row retains its authoritative `Sent`, `Failed`, or
    * `NeedsManualReconciliation` status.
    */
  def localCompletionFailures: List[TrackedEffectRecord[E]] =
    found.filter(_.localCompletionFailure.isDefined).flatMap(decode)

  private def decode(te: TrackedEffect): Option[TrackedEffectRecord[E]] =
    meta.decoder.decodeJson(te.payload) match
      case Right(value) =>
        Some(
          TrackedEffectRecord(
            id = te.id,
            value = value,
            status = te.status,
            knownError = knownError(te),
            attempts = te.attempts,
            localCompletionFailure = te.localCompletionFailure,
            context = te.context,
            createdAt = te.createdAt,
            updatedAt = te.updatedAt
          )
        )
      case Left(err) =>
        // Skipping on decode failure mirrors `db.all`'s lenient policy — a single corrupted row
        // shouldn't break "show all my emails" for the rest of the user's effects. Log noise
        // (already covered by the storage layer) catches it for triage.
        QueryDiagnostics.report(
          s"TrackedEffectQuery[${meta.effectType}]: decode failed for ${te.id.value}: ${err.getMessage}"
        )
        None

  private def knownError(te: TrackedEffect): Option[EffectRequested.ErrorOf[E]] =
    te.status.failureKnownError.flatMap { json =>
      meta.knownErrorDecoder.decodeJson(json) match
        case Right(error) => Some(error)
        case Left(err) =>
          QueryDiagnostics.report(
            s"TrackedEffectQuery[${meta.effectType}]: known error decode failed for ${te.id.value}: ${err.getMessage}"
          )
          None
    }

/** Typed materialized row from a [[TrackedEffectQuery]]. `knownError` is the known error that ended
  * a `Failed` row. It is absent when the effect did not end on a known error, or when the stored
  * error no longer decodes with the effect's current error type.
  */
final case class TrackedEffectRecord[E <: EffectRequested[?]](
    id: RefTo[TrackedEffect],
    value: E,
    status: EffectStatus,
    knownError: Option[EffectRequested.ErrorOf[E]],
    attempts: List[EffectAttempt],
    localCompletionFailure: Option[EffectLocalCompletionFailure],
    context: List[Ref],
    createdAt: Instant,
    updatedAt: Instant
)

extension (db: RawDb)
  /** Open a typed query over the `TrackedEffect` rows whose `effectType` matches `E`'s class name.
    * The `EffectRequestedMeta[E]` (derived by an explicit `EffectRequested` mode constructor)
    * carries both the effectType discriminator and the decoder for `payload`.
    *
    * Example:
    * {{{
    *   // In app code, after declaring the effect:
    *   //   case class OnboardingEmailRequested(user: RefTo[User])
    *   //       extends EffectRequested[EmailError]
    *   //   given EffectRequestedMeta[OnboardingEmailRequested] =
    *   //     EffectRequested.captured(EffectDeliveryMode.ProviderIdempotent)
    *
    *   db.trackedEffects[OnboardingEmailRequested]
    *     .forEntity(user.id)
    *     .latest
    *     .map(_.status)
    * }}}
    */
  def trackedEffects[E <: EffectRequested[?]](using
      meta: EffectRequestedMeta[E]
  ): TrackedEffectQuery[E] =
    // Looks the entity up now, so that a tracked read counts when it starts.
    new TrackedEffectQuery[E](TrackedEffectKey.rowsOf(db), Set.empty, meta)

extension [S](db: TypedDb[S])
  /** Convenience for the typed Db: `db.trackedEffects[E]` resolves the same way as
    * `db.rawDb.trackedEffects[E]`. Saves a `.rawDb` hop in app code.
    */
  def trackedEffects[E <: EffectRequested[?]](using
      meta: EffectRequestedMeta[E]
  ): TrackedEffectQuery[E] =
    db.rawDb.trackedEffects[E]
