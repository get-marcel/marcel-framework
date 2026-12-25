package marcel.sync

import marcel.core.*
import marcel.entity.*

import io.circe.Json

/** Helpers for resolving tempids inside a batch of `EventDraft`s. Both the JVM runtime (which mints
  * UUIDv7 refs) and the optimistic preview (which mints `local:` refs) follow the same shape: scan
  * the batch for tempid uses, mint one Ref per unique tempid, then rewrite every occurrence.
  *
  * Tempids appear in three places per draft:
  *   - `EntityCreated.refOverride` as `Some(RefTarget.Pending(temp))` — the typed slot for "this
  *     draft creates an entity whose id is the tempid". This is also the only site `collect` looks
  *     at: child references always link to a parent whose `refOverride` carries the sentinel, so
  *     finding sentinels in `refOverride`s is enough to discover every distinct tempid in the
  *     batch.
  *   - `EntityCreated.data` and `FieldUpdated.data` as JSON object values `{"$marcelTempRef":
  *     "<sentinelId>"}` — the encoded form of `RefTarget.Pending` flowing through an input shape's
  *     `Encoder` into the event payload (when the child's input declares the ref field as
  *     `RefTarget[E]` / `Option[RefTarget[E]]`).
  *   - `EntityCreated.data` and `FieldUpdated.data` as plain JSON strings matching a collected
  *     sentinel — the encoded form when the child's input shape declares the ref as plain
  *     `RefTo[E]` and the caller passed `Created.entity.id` of a same-batch sibling. The macro
  *     synthesizes `Created.entity.id` as the auto-injected tempid sentinel wrapped in `RefTo[A]`,
  *     so handlers can write `NewChild(parentId = parent.id)` without reaching for
  *     `RefTo.temp[Parent]()` and `RefTarget`. `rewriteJson` resolves the plain-string form by
  *     looking up the value against the collected sentinels (`mints.keySet`); collisions are
  *     impossible in practice because the lookup is scoped to THIS batch's own sentinels and each
  *     sentinel is a random UUID (minted in-process via `scala.util.Random` — a JS-safe PRNG, not
  *     `SecureRandom`), vanishingly unlikely to equal any persisted ref or user-supplied string.
  *
  * The three sites all carry the same `sentinelId` (UUID assigned at `RefTo.temp[E]()` or by the
  * `createEntity` macro's auto-injection), so a parent's `refOverride = Some(Pending(t))` and any
  * child reference (whether typed as `RefTarget[E]` or as `RefTo[E]` via `Created.entity.id`) end
  * up linked: all sites resolve to the same `Ref` after substitution.
  */
private[marcel] object TempidSubstitution:

  /** Walk the batch, collect every unique `sentinelId` in document order. The caller mints one Ref
    * per id (UUIDv7 server-side, `local:<reqId>:tempN` client-side) and feeds the resulting map
    * back into `rewrite`. `distinct` preserves first-occurrence order.
    */
  def collect(drafts: List[EventDraft]): List[String] =
    drafts.flatMap {
      case EventDraft.EntityCreated(_, data, refOverride) =>
        val fromOverride = refOverride.collect { case RefTarget.Pending(t) => t.sentinelId }
        fromOverride.toList ++ data.values.toList.flatMap(scanJson)
      case EventDraft.FieldUpdated(_, _, data, _) =>
        data.values.toList.flatMap(scanJson)
      case _: EventDraft.EntityDeleted => Nil
      case _: EventDraft.FileUploadRequested => Nil
      case _: EventDraft.ScopesGranted => Nil
      case _: EventDraft.ScopesRevoked => Nil
      case EventDraft.EffectRequested(_, payload, _, _, _, _) =>
        // Same scan as EntityCreated.data — pick up any structured tempid sentinels embedded in
        // the payload. Plain-string sentinel forms (e.g. `RefTo` carrying a sentinel id) are
        // resolved at `rewrite` time via the mints map built from structural sites elsewhere in
        // the batch — typically the parent EntityCreated's `refOverride`.
        scanJson(payload)
      case EventDraft.AppEventProduced(_, payload, _) =>
        scanJson(payload)
      case EventDraft.JobRequested(_, payload, _, _, _, _, _) =>
        scanJson(payload)
      case EventDraft.DelayedEmission(drafts, _, _, _) =>
        collect(drafts)
      case EventDraft.DelayedEmissionAfter(drafts, _, _, _) =>
        collect(drafts)
      // Cron drafts are deliberately NOT collected: they are a template re-emitted on every
      // execution, so sentinels minted BY the template (a create the cron performs each run) must
      // stay unminted here and be reminted fresh at every fire (the fire path runs substitution
      // on each emission). Minting them once at scheduling time would bake the first run's ids
      // into all subsequent runs. Sentinels that reference the SCHEDULING batch are discovered at
      // their structural site outside the template and resolved into the template by the lenient
      // `rewrite` below.
      case EventDraft.CronScheduled(_, _, _, _, _, _) =>
        Nil
      case EventDraft.CronScheduledAfter(_, _, _, _, _, _) =>
        Nil
      case _: EventDraft.EffectAttempted => Nil
      case _: EventDraft.EffectMaterialized => Nil
      case _: EventDraft.EffectSkipped => Nil
      case _: EventDraft.EffectAttemptSucceeded => Nil
      case _: EventDraft.EffectLocalCompletionRejected => Nil
      case _: EventDraft.EffectAttemptFailed => Nil
      case _: EventDraft.EffectDispatchFailed => Nil
      case _: EventDraft.EffectNeedsManualReconciliation => Nil
      case _: EventDraft.EffectReconciliationResolved => Nil
      case _: EventDraft.EffectAutoReconciliationStarted => Nil
      case _: EventDraft.EffectReconciled => Nil
      case _: EventDraft.JobAttempted => Nil
      case _: EventDraft.JobMaterialized => Nil
      case _: EventDraft.JobSkipped => Nil
      case _: EventDraft.JobSucceeded => Nil
      case _: EventDraft.JobFailed => Nil
      case _: EventDraft.JobCancelled => Nil
    }.distinct

  /** Rewrite every tempid occurrence (both typed `refOverride` and JSON sentinels) using the mint
    * map. After this returns, no `Pending` or `$marcelTempRef` survives in the batch — the result
    * is safe to project, validate, persist, or apply optimistically.
    *
    * `lenient` is switched on when descending into cron templates (and stays on for anything nested
    * inside them): a sentinel found in the mint map is resolved as usual — that's a reference to a
    * row created by the SCHEDULING batch, which has exactly one permanent ref — but a sentinel NOT
    * in the map is left in place instead of being treated as a bug. Those are the template's own
    * tempids, intentionally skipped by `collect` so the fire path remints them fresh on every
    * execution.
    */
  def rewrite(
      drafts: List[EventDraft],
      mints: Map[String, Ref],
      lenient: Boolean = false
  ): List[EventDraft] =
    if mints.isEmpty then drafts
    else
      drafts.map {
        case EventDraft.EntityCreated(entity, data, refOverride) =>
          val newRefOverride = refOverride match
            case Some(RefTarget.Pending(temp)) =>
              mints.get(temp.sentinelId) match
                case Some(ref) => Some(RefTarget.Resolved(RefTo[Any](ref.value)))
                case None if lenient => refOverride
                case None =>
                  sys.error(
                    s"BUG: tempid sentinel '${temp.sentinelId}' not in mint map. " +
                      "TempidSubstitution.collect must be called before rewrite."
                  )
            case other => other
          val newData = data.map { case (k, v) => k -> rewriteJson(v, mints, lenient) }
          EventDraft.EntityCreated(entity, newData, newRefOverride)
        case EventDraft.FieldUpdated(entity, ref, data, transition) =>
          val newData = data.map { case (k, v) => k -> rewriteJson(v, mints, lenient) }
          EventDraft.FieldUpdated(entity, ref, newData, transition)
        case d: EventDraft.EntityDeleted => d
        case d: EventDraft.FileUploadRequested => d
        // The user ref may be a sibling EntityCreated's preview tempid (create-admin + grant in
        // one migration batch) — resolve it like context refs, or the grant targets a ref that
        // never exists.
        case EventDraft.ScopesGranted(user, scopes, proof) =>
          EventDraft.ScopesGranted(
            RefTo[User](mints.getOrElse(user.value, user.toRef).value),
            scopes,
            proof
          )
        case EventDraft.ScopesRevoked(user, scopes, proof) =>
          EventDraft.ScopesRevoked(
            RefTo[User](mints.getOrElse(user.value, user.toRef).value),
            scopes,
            proof
          )
        case EventDraft.EffectRequested(
              effectType,
              payload,
              context,
              deliveryMode,
              dataMode,
              awaitedForMs
            ) =>
          // Rewrite both fields because each may carry a temp-id sentinel.
          val newPayload = rewriteJson(payload, mints, lenient)
          val newContext = context.map(r => mints.getOrElse(r.value, r))
          EventDraft.EffectRequested(
            effectType,
            newPayload,
            newContext,
            deliveryMode,
            dataMode,
            awaitedForMs
          )
        case EventDraft.AppEventProduced(eventType, payload, context) =>
          val newPayload = rewriteJson(payload, mints, lenient)
          val newContext = context.map(r => mints.getOrElse(r.value, r))
          EventDraft.AppEventProduced(eventType, newPayload, newContext)
        case EventDraft.JobRequested(
              jobType,
              payload,
              context,
              runAt,
              groupKey,
              priority,
              dataMode
            ) =>
          val newPayload = rewriteJson(payload, mints, lenient)
          val newContext = context.map(r => mints.getOrElse(r.value, r))
          EventDraft.JobRequested(
            jobType,
            newPayload,
            newContext,
            runAt,
            groupKey,
            priority,
            dataMode
          )
        case EventDraft.DelayedEmission(drafts, runAt, groupKey, priority) =>
          EventDraft.DelayedEmission(rewrite(drafts, mints, lenient), runAt, groupKey, priority)
        case EventDraft.DelayedEmissionAfter(drafts, delayMs, groupKey, priority) =>
          EventDraft.DelayedEmissionAfter(
            rewrite(drafts, mints, lenient),
            delayMs,
            groupKey,
            priority
          )
        // Cron templates: resolve sentinels minted by the surrounding batch (a row created in the
        // scheduling command and referenced by the template) but leave the template's own
        // sentinels in place — `collect` skipped them so each execution remints them fresh.
        // "Own" sentinels are subtracted from the mint map, not just left to leniency: at FIRE
        // time the worker appends the template's drafts as top-level events (collected, minted
        // for that execution) alongside the next `CronScheduled` carrying the same template, so
        // the template's own sentinel IS in the batch's mint map — resolving it would freeze this
        // fire's ids into all subsequent runs.
        case EventDraft.CronScheduled(ds, firstRunAt, intervalMs, remainingRuns, gk, prio) =>
          EventDraft.CronScheduled(
            rewrite(ds, mints -- definedSentinels(ds), lenient = true),
            firstRunAt,
            intervalMs,
            remainingRuns,
            gk,
            prio
          )
        case EventDraft.CronScheduledAfter(ds, firstDelayMs, intervalMs, remainingRuns, gk, prio) =>
          EventDraft.CronScheduledAfter(
            rewrite(ds, mints -- definedSentinels(ds), lenient = true),
            firstDelayMs,
            intervalMs,
            remainingRuns,
            gk,
            prio
          )
        case d: EventDraft.EffectAttempted => d
        case d: EventDraft.EffectMaterialized => d
        case d: EventDraft.EffectSkipped => d
        case d: EventDraft.EffectAttemptSucceeded => d
        case d: EventDraft.EffectLocalCompletionRejected => d
        case d: EventDraft.EffectAttemptFailed => d
        case d: EventDraft.EffectDispatchFailed => d
        case d: EventDraft.EffectNeedsManualReconciliation => d
        case d: EventDraft.EffectReconciliationResolved => d
        case d: EventDraft.EffectAutoReconciliationStarted => d
        case d: EventDraft.EffectReconciled => d
        case d: EventDraft.JobAttempted => d
        case d: EventDraft.JobMaterialized => d
        case d: EventDraft.JobSkipped => d
        case d: EventDraft.JobSucceeded => d
        case d: EventDraft.JobFailed => d
        case d: EventDraft.JobCancelled => d
      }

  /** Sentinels whose DEFINING site (the `refOverride` of the create that mints them) lives inside
    * `batch`. Reference sites (data/payload occurrences) don't count: a template referencing an
    * outside row must still resolve, while a template defining its own row must keep the sentinel
    * for per-fire reminting. Every distinct tempid has a `refOverride` defining site (see the
    * file-level docstring), so this is a complete ownership test.
    */
  private def definedSentinels(batch: List[EventDraft]): Set[String] =
    batch.flatMap {
      case EventDraft.EntityCreated(_, _, Some(RefTarget.Pending(t))) => List(t.sentinelId)
      case EventDraft.DelayedEmission(ds, _, _, _) => definedSentinels(ds).toList
      case EventDraft.DelayedEmissionAfter(ds, _, _, _) => definedSentinels(ds).toList
      case EventDraft.CronScheduled(ds, _, _, _, _, _) => definedSentinels(ds).toList
      case EventDraft.CronScheduledAfter(ds, _, _, _, _, _) => definedSentinels(ds).toList
      case _ => Nil
    }.toSet

  /** The only shape `collect` can scan for: the plain-string form is unrecognizable until the mint
    * map exists.
    */
  private val structuredTempidMarker: JsonMarkerSubstitution.Marker =
    JsonMarkerSubstitution.Marker.ObjectKey(RefTarget.SentinelKey)

  private def scanJson(json: Json): List[String] =
    JsonMarkerSubstitution.collect(json, List(structuredTempidMarker))

  private def rewriteJson(json: Json, mints: Map[String, Ref], lenient: Boolean): Json =
    // A plain string matches only a known sentinel, so every unresolved id below came from the
    // structured marker; the file-level docstring covers why sentinels cannot collide with refs.
    val (rewritten, unresolvedSentinels) = JsonMarkerSubstitution.rewrite(
      json,
      List(structuredTempidMarker, JsonMarkerSubstitution.Marker.StringAmong(mints.keySet)),
      sentinelId => mints.get(sentinelId).map(ref => Json.fromString(ref.value))
    )
    unresolvedSentinels match
      case firstUnresolved :: _ if !lenient =>
        sys.error(
          s"BUG: tempid sentinel '$firstUnresolved' not in mint map. " +
            "TempidSubstitution.collect must be called before rewrite."
        )
      // Lenient (cron templates): an unresolved sentinel stays in place for per-fire reminting.
      case _ => rewritten
