package marcel.effects

import scala.annotation.implicitNotFound

/** Effect capabilities: the contextual permission every `_!` port method requires.
  *
  * Each `_!` method declares exactly one (`derives Effect` rule 8), chosen by two questions: does
  * it read or write, and may the call happen twice?
  *
  * {{{
  * trait Stripe:
  *   def getCustomer_!(id: String)(using ReadEffect): Either[PortFailure[StripeError], Customer]
  *   def tagCustomer_!(id: String, tag: String)(using
  *       IdempotentWriteEffect
  *   ): Either[PortFailure[StripeError], Unit]
  *   def charge_!(cents: Int)(using
  *       NonIdempotentWriteEffect
  *   ): Either[PortFailure[StripeError], Charge]
  * }}}
  *
  *   - [[ReadEffect]]: a call whose only purpose is its answer and that stays harmless when the
  *     evaluation that made it is discarded (a GET, a query sent by POST, an LLM call). Commands,
  *     server queries, webhooks and data migrations hold only this one, because they can be
  *     evaluated and never commit.
  *   - [[IdempotentWriteEffect]]: a write that may repeat with the same result. Event handlers,
  *     jobs, crons, temporal rules and delayed emissions hold it; they run after a committed fact
  *     and may run again.
  *   - [[NonIdempotentWriteEffect]]: a write that must not happen twice (money, messages, creating
  *     provider records). A costly read stays a [[ReadEffect]]. Only a tracked effect holds it and
  *     guards the call (below); its delivery mode decides crash recovery.
  *   - [[ConvergentWriteEffect]]: a write carrying a monotonic `sourceVersion`. Only
  *     `LatestJobHandler.execute` holds it.
  *
  * Pure code holds nothing, so a `_!` call there does not compile.
  *
  * Each write capability carries `idempotencyKey`, the same on every retry of the running job or
  * tracked effect. Forward it unchanged to a destination that deduplicates by key; a retry may
  * rebuild the arguments. `ReadEffect` carries none. A capability is valid only for the call it was
  * granted for and is never retained: one kept in a field sends this run's key from a later run.
  *
  * {{{
  * def charge_!(cents: Int)(using
  *     write: NonIdempotentWriteEffect
  * ): Either[PortFailure[StripeError], Charge] =
  *   client.charge(cents, idempotencyKey = write.idempotencyKey)
  * }}}
  *
  * Within one tracked-effect attempt the registry boundary permits at most one registered call that
  * requires [[NonIdempotentWriteEffect]]. That call's outcome decides how the effect settles, and
  * an unknown outcome under `AtMostOnce` parks for reconciliation instead of calling again. The
  * method must return `Either[PortFailure[Err], A]` and perform one logical operation. Calls
  * through a global Live singleton or a captured SDK client bypass the boundary and are
  * unsupported.
  *
  * `TestOnlyEffectCapabilities` exists only for app tests; `marcel app verify` rejects it under
  * `shared/`, `jvm/` or `js/`. Capabilities steer at compile time; they are not a security boundary
  * against reflection.
  */
@implicitNotFound(
  "effect ports cannot be called here: pure code holds no effect capability. Call `_!` methods " +
    "from a command, server query, webhook, migration, event handler, job or tracked effect " +
    "body; check that the enclosing class extends the matching framework base."
)
final class ReadEffect private[marcel] ()

// Keep the three write classes memberless, or unused caps fail -Wunused.
@implicitNotFound(
  "this call writes, and only an event handler, job or tracked effect may make a write that may " +
    "repeat. A command emits an event whose handler makes the write (app-events skill); a webhook " +
    "or data migration can too once its asyncWriteScope permits the event. A server query only " +
    "reads, so the write belongs to a command's consequence. A LatestJobHandler makes only " +
    "ConvergentWriteEffect writes, and pure code calls no port."
)
sealed abstract class IdempotentWriteEffect private[marcel] ()

@implicitNotFound(
  "this call is unsafe to re-fire, and only a tracked effect may make it: not a command, server " +
    "query, webhook, data migration, event handler or job. Emit the " +
    "effect's Requested case class and fire it from an EffectHandler — see the tracked-effect " +
    "skill. Declare ProviderIdempotent only for a destination that deduplicates Marcel's stable " +
    "key; otherwise declare AtMostOnce so unknown outcomes park for reconciliation. If the user needs the result in this " +
    "command's response, mark the emission with .awaited(timeout)."
)
sealed abstract class NonIdempotentWriteEffect private[marcel] ()

/** Derivation checks the visible `sourceVersion: Long` shape. The port implementation remains
  * responsible for comparing that value at the destination instead of accepting it blindly.
  */
@implicitNotFound(
  "this operation requires monotonic convergence and can only run from a LatestJobHandler. " +
    "Pass a `sourceVersion: Long` and make the destination reject or ignore older versions."
)
sealed abstract class ConvergentWriteEffect private[marcel] ()

object ReadEffect:
  private[marcel] val grant: ReadEffect = new ReadEffect

  given fromIdempotentWrite(using IdempotentWriteEffect): ReadEffect = grant

  given fromConvergentWrite(using ConvergentWriteEffect): ReadEffect = grant

object IdempotentWriteEffect:
  private final class Keyed(val key: Option[String]) extends IdempotentWriteEffect, KeyedWrite

  private[marcel] def apply(key: Option[String]): IdempotentWriteEffect = Keyed(key)

  given fromNonIdempotentWrite(using write: NonIdempotentWriteEffect): IdempotentWriteEffect =
    Keyed(write.idempotencyKey)

  extension (write: IdempotentWriteEffect)
    /** The running event handler's or job's retry-stable key, the same on every attempt and on an
      * admin retry; in a tracked effect, its provider key. `None` under `AtMostOnce` and from
      * `TestOnlyEffectCapabilities`.
      */
    def idempotencyKey: Option[String] = KeyedWrite.keyOf(write)

object NonIdempotentWriteEffect:
  private final class Keyed(val key: Option[String]) extends NonIdempotentWriteEffect, KeyedWrite

  private[marcel] def apply(key: Option[String]): NonIdempotentWriteEffect = Keyed(key)

  extension (write: NonIdempotentWriteEffect)
    /** The tracked effect's id under `ProviderIdempotent`; `None` under `AtMostOnce` and from
      * `TestOnlyEffectCapabilities`.
      */
    def idempotencyKey: Option[String] = KeyedWrite.keyOf(write)

object ConvergentWriteEffect:
  private final class Keyed(val key: Option[String]) extends ConvergentWriteEffect, KeyedWrite

  private[marcel] def apply(key: Option[String]): ConvergentWriteEffect = Keyed(key)

  extension (write: ConvergentWriteEffect)
    /** The running `LatestJobHandler` job's retry-stable key, the same on every attempt and on an
      * admin retry; `None` from `TestOnlyEffectCapabilities`.
      */
    def idempotencyKey: Option[String] = KeyedWrite.keyOf(write)

private trait KeyedWrite:
  def key: Option[String]

private object KeyedWrite:
  def keyOf(
      write: IdempotentWriteEffect | NonIdempotentWriteEffect | ConvergentWriteEffect
  ): Option[String] = write match
    case keyed: KeyedWrite => keyed.key

/** Test-only grants. Import in specs under `test/` that call port methods directly (fakes
  * included). `marcel app verify` rejects this symbol in production app roots; it is not a security
  * primitive.
  *
  * {{{
  * import marcel.effects.TestOnlyEffectCapabilities.given
  * }}}
  */
object TestOnlyEffectCapabilities:
  given readEffect: ReadEffect = ReadEffect.grant
  given idempotentWrite: IdempotentWriteEffect = IdempotentWriteEffect(None)
  given nonIdempotentWrite: NonIdempotentWriteEffect = NonIdempotentWriteEffect(None)
  given convergentWrite: ConvergentWriteEffect = ConvergentWriteEffect(None)
