package marcel.effects

import java.time.Instant

import marcel.core.{Effect, RefTo}
import marcel.runtime.WallClock

import java.util.concurrent.ConcurrentHashMap

/** Process-global registry backing presence liveness — the ONLY server-side state for the native
  * `connections` capability. Purely in-memory: presence never enters the event log, the writer, S3,
  * or an entity.
  *
  * Two maps:
  *   - `secretToSubject`: the client-minted secret → the app's opaque subject key. Populated by the
  *     identity handler via [[PresenceRegistrarPort]]; read by the WS layer to resolve an announce.
  *   - `counts`: subject → number of live connections currently bound to it. `connected` is
  *     `count > 0`. `bind`/`unbind` return the 0↔1 transition so the WS layer pushes a delta only
  *     on an actual online/offline flip (multi-tab and reconnect races collapse here).
  *
  * Entry lifetime: a secret is claimable while its subject is live (count > 0, "pinned"); once the
  * subject goes offline (count hits 0) a grace window keeps it claimable so a quick reconnect
  * re-binds without a `presence-rejected`/re-register round-trip; past the grace the sweep drops
  * it. A registered-but-never-announced secret is graced from registration.
  *
  * Apps run one-per-process, so a single global is correct; tests reset via [[clear]].
  */
/** A presence transition for one subject, published on the per-app presence topic when the refcount
  * crosses 0↔1. The WS layer fans it out to every connection that can SEE `subjectId` (scoped by
  * the read policy), turning it into an outbound presence frame. `subjectId` is the app subject's
  * `RefTo` value (a UUID), so a connection's visibility check is a lookup of that id in its visible
  * rows.
  */
final case class PresenceDelta(subjectId: String, connected: Boolean)

object PresenceRegistry:

  /** How long a secret stays claimable after its subject goes offline (or after registration
    * without an announce). Generous so a device-sleep reconnect within the window re-binds
    * silently; past it, the (collision-free) re-register path kicks in.
    */
  val GraceMillis: Long = 5 * 60 * 1000

  /** Hard cap on registered secrets — bounds a flood of unannounced secrets from a public identity
    * command (a bot registering without ever announcing). Eviction always SPARES live subjects
    * (count > 0); it only drops offline entries. Generous — a real app has far fewer live sessions.
    */
  val MaxEntries: Int = 100_000

  private final case class SecretEntry(subject: String, graceUntil: Instant)

  private val secretToSubject = new ConcurrentHashMap[String, SecretEntry]()
  // subject → live-connection count. A key is present iff count > 0 (compute removes it at 0), so
  // `containsKey`/iteration directly reflect "who's online".
  private val counts = new ConcurrentHashMap[String, Integer]()
  // Wake generation, bumped by [[resetCountsOnWake]]. Every binding carries the generation it was
  // created under, and an unbind from an older generation is a stale ZOMBIE and must be a complete
  // no-op. Why: a microVM RAM restore revives not just the counts but the live WS connection
  // OBJECTS — each still holding its bound subject. Their finalizers fire seconds after the wake
  // (dead-socket I/O error or the Pong-silence watchdog) and, without this check, would decrement
  // the count of a client that already RE-connected after the reset — a spurious 1→0 offline that
  // strands the subject wrongly offline until its next reconnect.
  private val wakeGeneration = new java.util.concurrent.atomic.AtomicLong(0)

  /** The current wake generation (see [[resetCountsOnWake]]). Exposed for tests and for callers
    * that need to compare a stored [[BindResult.generation]] against "now".
    */
  def generation: Long = wakeGeneration.get

  /** Outcome of a [[bind]]: the 0→1 online transition flag, plus the wake generation the binding
    * was created under. The caller MUST keep `generation` alongside its bound subject and pass it
    * back to [[unbind]], so an unbind that fires after a wake-reset (a restored zombie connection's
    * finalizer) is recognized as stale and ignored.
    */
  final case class BindResult(was0to1: Boolean, generation: Long)

  /** Record `secret -> subject`. Idempotent. Graced from now so an unannounced secret is reclaimed.
    * Bounded: over the cap it first sweeps expired entries, then evicts offline (count == 0) ones —
    * never a live subject's secret.
    */
  def register(secret: String, subject: String, now: Instant): Unit =
    val entry = SecretEntry(subject, now.plusMillis(GraceMillis))
    // Re-registering an EXISTING secret is an update — it never grows the map, so always allow it.
    if secretToSubject.containsKey(secret) then secretToSubject.put(secret, entry): Unit
    else
      if secretToSubject.size >= MaxEntries then
        sweep(now)
        if secretToSubject.size >= MaxEntries then evictOfflineEntries()
      // Insert ONLY if room was actually recovered. When every entry is a live subject (nothing
      // reclaimable) the cap holds by REJECTING the new secret rather than growing past it — its
      // later announce fails (claim → None → presence-rejected) and the client re-registers once
      // capacity frees. Without this, a flood of fresh secrets for one already-connected subject
      // (all count > 0, so spared by both sweep and evict) grows this process-global map unbounded.
      if secretToSubject.size < MaxEntries then secretToSubject.put(secret, entry): Unit

  /** Cap backstop: drop entries whose subject is offline (count == 0), regardless of grace. Only
    * runs when the cap is hit after a sweep — i.e. under a genuine flood — so it trades a few
    * graced offline secrets (which just cause a collision-free re-register) for a bounded map.
    */
  private def evictOfflineEntries(): Unit =
    secretToSubject.forEach { (secret, e) =>
      if liveCount(e.subject) == 0 then secretToSubject.remove(secret, e): Unit
    }

  /** Resolve an announced secret to its subject if still valid (pinned while the subject is live,
    * or within the grace window otherwise); drops it and returns None if expired/unknown.
    */
  def claim(secret: String, now: Instant): Option[String] =
    secretToSubject.get(secret) match
      case null => None
      case e =>
        if liveCount(e.subject) > 0 || !now.isAfter(e.graceUntil) then Some(e.subject)
        else
          secretToSubject.remove(secret, e)
          None

  /** Atomically increment the subject's live-connection count. `was0to1` is true iff this was the
    * 0→1 transition (i.e. the subject just came online). The whole read-modify-write is one atomic
    * `compute`, so it's race-safe against a concurrent `unbind` on the same subject. The returned
    * generation is read just before the increment; a wake-reset racing this exact window could
    * mis-stamp the binding, but on the live path it cannot happen — the reset fires during spawn,
    * strictly BEFORE the supervisor routes any traffic, so no bind is ever concurrent with it.
    */
  def bind(subject: String): BindResult =
    val gen = wakeGeneration.get
    var was0to1 = false
    counts.compute(
      subject,
      (_, v) =>
        val cur = if v == null then 0 else v.intValue
        if cur == 0 then was0to1 = true
        Integer.valueOf(cur + 1)
    )
    BindResult(was0to1, gen)

  /** Atomically decrement the subject's live-connection count. Returns true iff this was the 1→0
    * transition (the subject just went offline). Removes the key at zero and arms the grace clock.
    *
    * `generation` is the value [[bind]] returned when this binding was created. When it predates
    * the current wake generation the binding was already invalidated by [[resetCountsOnWake]] and
    * this call is a COMPLETE no-op — no count mutation, no offline transition, and no grace re-arm
    * either: the zombie's socket died at snapshot time, so grace decisions belong to the post-wake
    * era (a stale re-arm would only EXTEND a secret's claimability — harmless — but zero-effect
    * keeps the invariant crisp: a stale unbind changes nothing).
    */
  def unbind(subject: String, now: Instant, generation: Long): Boolean =
    if generation < wakeGeneration.get then false
    else
      // Pre-arm grace BEFORE the decrement so a `claim` that races the 1→0 transition sees a FRESH
      // grace window (not a stale one from when the subject was pinned) and doesn't spuriously reap
      // the secret → spurious presence-rejected. Harmless while the count stays > 0 (grace is
      // ignored while the subject is live).
      refreshGrace(subject, now)
      var was1to0 = false
      counts.compute(
        subject,
        (_, v) =>
          val cur = if v == null then 0 else v.intValue
          if cur == 1 then was1to0 = true
          val next = math.max(0, cur - 1)
          if next == 0 then null else Integer.valueOf(next) // null removes the key
      )
      was1to0

  def isOnline(subject: String): Boolean = counts.containsKey(subject)

  def online: Set[String] =
    var out = Set.empty[String]
    counts.forEach((s, _) => out += s)
    out

  private def liveCount(subject: String): Int =
    counts.get(subject) match
      case null => 0
      case v => v.intValue

  /** Re-arm the grace window on every secret pointing at this subject (called when it goes
    * offline).
    */
  private def refreshGrace(subject: String, now: Instant): Unit =
    secretToSubject.replaceAll { (_, e) =>
      if e.subject == subject then e.copy(graceUntil = now.plusMillis(GraceMillis)) else e
    }

  /** Drop secrets whose subject is offline and past its grace. Safe to call opportunistically or on
    * a timer.
    */
  def sweep(now: Instant): Unit =
    secretToSubject.forEach { (secret, e) =>
      if liveCount(e.subject) == 0 && now.isAfter(e.graceUntil) then
        secretToSubject.remove(secret, e): Unit
    }

  /** Wake-reset after a microVM RAM restore: the revived counts describe now-dead sockets. Zero
    * them so live re-announces rebuild; keep the secret→subject map (clients re-announce the same
    * secrets). Bindings made before the call become stale, so a late [[unbind]] is a no-op. Call it
    * before the app serves traffic again; a cold boot's empty counts make it a no-op.
    */
  def resetCountsOnWake(): Unit =
    // Bump before clearing so no unbind between the two carries a live generation.
    wakeGeneration.incrementAndGet(): Unit
    counts.clear()

  private[marcel] def clear(): Unit =
    secretToSubject.clear()
    counts.clear()

/** Per-invocation staging for `register_!`. A command handler runs OUTSIDE the writer lock and may
  * re-run (conflict/stale) or be rejected/dedup-lost, so `register_!` must NOT mutate the global
  * [[PresenceRegistry]] inline — a losing/rejected round would leave orphaned mappings, and a
  * losing duplicate could overwrite the winner's ref with its own never-persisted temp-id sentinel.
  * Instead each round's registrations are buffered on the handler thread (handlers run
  * synchronously on one virtual thread — same soundness argument as [[EffectCall]]) and the runtime
  * applies ONLY the winning committed round's buffer, resolving temp-id subjects through the mint
  * map.
  */
object PresenceStaging:
  private val current = new ThreadLocal[scala.collection.mutable.ArrayBuffer[(String, String)]]

  /** Run `body` with a fresh staging buffer bound on this thread; returns its result plus the
    * `(secret, subject)` pairs `record` collected during it. Restores the prior binding (scopes
    * nest — an effect worker could itself invoke a command) via try/finally.
    */
  def scope[A](body: => A): (A, List[(String, String)]) =
    val buf = scala.collection.mutable.ArrayBuffer.empty[(String, String)]
    val prev = current.get
    current.set(buf)
    try
      val result = body
      (result, buf.toList)
    finally current.set(prev)

  /** Buffer a registration on the current thread's staging scope. With no scope bound (a
    * `register_!` outside the command path) it falls back to an immediate global write, preserving
    * old behavior.
    */
  def record(secret: String, subject: String): Unit =
    current.get match
      case null => PresenceRegistry.register(secret, subject, WallClock.unsafeNow())
      case buf => buf.addOne((secret, subject)): Unit

/** Backend read surface for the native `connections` capability. A pure read of the in-memory
  * registry, usable anywhere (read/query/event/command handlers) — reading it is an effect like any
  * other IO, and replay never re-runs handlers, so it does NOT threaten replay determinism.
  *
  * The real caveat is that connection state is **transient and racy**: it is empty on a fresh
  * process (until clients reconnect) and a subject may be mid-reconnect at any instant. So treat it
  * as best-effort — good for who's-online display and soft maintenance (e.g. a cron sweeping
  * abandoned rooms), not as authoritative input for an irreversible business decision.
  */
object Connections:
  def isOnline[E](subject: RefTo[E]): Boolean = PresenceRegistry.isOnline(subject.value)
  def online: Set[String] = PresenceRegistry.online

/** Live impl of the presence registrar port. Stateless (its state is the global
  * [[PresenceRegistry]]), so it follows the `SystemClock`/`SecureRandomPort` singleton pattern.
  */
class PresenceRegistrarPort extends PresenceRegistrar derives Effect:
  def register_![E](secret: PresenceSecret, subject: RefTo[E])(using ReadEffect): Unit =
    // Staged, not applied inline — the runtime commits the buffer only if THIS round wins (see
    // [[PresenceStaging]]). `subject.value` may be a temp-id sentinel; the runtime resolves it.
    PresenceStaging.record(secret.value, subject.value)

object PresenceRegistrarPort extends PresenceRegistrarPort
