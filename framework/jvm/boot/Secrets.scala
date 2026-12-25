package marcel.boot

import marcel.core.*

import java.util.concurrent.atomic.AtomicReference

/** Process-wide secrets registry. The runtime initializes it once at boot from the secrets bound to
  * the app (sourced by App Supervision from `MARCEL_SECRETS`). After boot the registry is
  * effectively read-only — handlers and any other JVM code call `Secrets.get("MY_KEY")`.
  *
  * Secrets are never persisted to the event log. Each Marcel app runs in its own JVM process, so a
  * singleton here is per-app.
  *
  * Apps declare their secrets in an `AppSecrets` singleton extending `AppSecretsBase` and read
  * values via `AppSecrets.<name>.value: Either[OperationError, String]` — required-by-default.
  * `Secrets.get(name)` is the lower-level escape hatch when a raw `Option` is genuinely needed.
  */
object Secrets:
  private val ref: AtomicReference[Map[String, String]] = new AtomicReference(Map.empty)
  private val verificationFallback: AtomicReference[Boolean] = new AtomicReference(false)

  /** Populate the registry. Called by the runtime at boot; tests can call it directly. */
  def init(secrets: Map[String, String]): Unit =
    ref.set(secrets)
    verificationFallback.set(false)

  /** Isolated migration-build mode. The runner intentionally receives no control-plane secret
    * values, but seed migrations must still be executable (password hashing is the canonical
    * example). Missing names resolve to deterministic non-secret placeholders here; the published
    * app's boot initializes real bindings and remains authoritative.
    */
  private[marcel] def initForMigrationVerification(
      supplied: Map[String, String] = Map.empty
  ): Unit =
    ref.set(supplied)
    verificationFallback.set(true)

  /** Lets an embedder booting a throwaway runtime in this process put the host's bindings back
    * afterwards; while that runtime is live this process-global registry holds ITS secrets.
    */
  private[marcel] def stateSnapshot: Secrets.State =
    State(ref.get(), verificationFallback.get())

  private[marcel] def restore(state: Secrets.State): Unit =
    ref.set(state.values)
    verificationFallback.set(state.isMigrationVerification)

  private[marcel] final case class State(
      values: Map[String, String],
      isMigrationVerification: Boolean
  )

  def get(name: String): Option[String] =
    ref
      .get()
      .get(name)
      .orElse(
        Option.when(verificationFallback.get())(s"marcel-migration-verifier-placeholder:$name")
      )

  def keys: Set[String] = ref.get().keySet

/** Declarative metadata for a secret an app needs, plus a required-by-default accessor.
  *
  * `value` resolves against `Secrets` lazily and yields a `Left` defect with code `MISSING_SECRET`
  * when the secret is not bound. Apps that need an `Option` call `Secrets.get(name)` directly.
  *
  * `masked` controls how the admin Secrets tab renders the value. Default `true`: a true secret
  * (API key, token) is entered through a password field. Set `false` for non-sensitive **required
  * config** that happens to ride the same binding pipeline — e.g. an outbound email `From:`
  * address, which is public (it's in every message header) and you want to read back plainly. The
  * flag is UI-only; storage, env injection, and `/__marcel/schema present` are identical either
  * way.
  */
case class Secret(name: String, description: String, masked: Boolean = true):
  def value: Either[OperationError, String] =
    Secrets
      .get(name)
      .toRight(
        OperationError.defect(DefectCode.MissingSecret, s"$name is not bound to this app")
      )
