package marcel.server

import io.circe.Json

import java.nio.charset.StandardCharsets

/** Keyed, deterministic, non-reversible redaction of [[SensitiveValue]]-typed values.
  *
  * A redacted value becomes `"<redacted:XXXXXXXXXXXX>"`, a short prefix of an HMAC-SHA256 of the
  * value's canonical JSON encoding under a per-app key:
  *
  *   - **deterministic** per (key, value) — a retry with the same real args recomputes the same
  *     placeholder, so `replayCachedCommand`'s `ev.args == argsMap` comparison still matches and no
  *     false `CLIENT_REQ_ID_CONFLICT` trips;
  *   - **discriminating** — a different secret yields a different suffix, so a conflicting retry IS
  *     caught;
  *   - **non-reversible without the key** — HMAC under the app's durable auth secret (the JWT
  *     signing key, `MARCEL_AUTH_SECRET_PATH`), which never enters the log. The key is durable
  *     per-app, so a cached `CommandInvoked` from before a process restart still compares equal to
  *     a retry's recomputed map.
  *
  * Two call surfaces:
  *   - keyed (`redact(key, value)`) — the caller supplies the key;
  *   - process-global (`redact(value)`) — uses the key `Runtime.create` initializes from
  *     `opts.authConfig.secret`. Before initialization it falls back to a process-random key, so
  *     the trace stays redacted either way.
  */
object SensitiveRedaction:

  // 48 bits: enough to tell secrets apart, too short to invert with the key.
  private val PrefixHexChars = 12

  @volatile private var globalKey: Array[Byte] =
    val b = new Array[Byte](32)
    new java.security.SecureRandom().nextBytes(b)
    b

  /** Install the per-app durable key (the JWT auth secret). Called by `Runtime.create`. */
  private[marcel] def init(key: Array[Byte]): Unit =
    if key != null && key.nonEmpty then globalKey = key

  /** Always non-empty: the initial value is process-random and [[init]] refuses empty keys. */
  private[marcel] def currentKey: Array[Byte] = globalKey

  private[marcel] def restore(key: Array[Byte]): Unit = init(key)

  /** Keyed placeholder string for `value` (its canonical JSON text is the HMAC input). */
  def placeholder(key: Array[Byte], value: Json): String =
    val macKey = if key == null || key.isEmpty then Array[Byte](0) else key
    val digest = HmacSha256.digest(macKey, value.noSpaces.getBytes(StandardCharsets.UTF_8))
    val hex = digest.take(PrefixHexChars / 2).map(b => f"$b%02x").mkString
    s"<redacted:$hex>"

  /** Keyed JSON placeholder — the runtime's command-args redaction. */
  def redact(key: Array[Byte], value: Json): Json = Json.fromString(placeholder(key, value))

  /** Global-key JSON placeholder — emitted by the effect-rewire macro for a sensitive `_!` param.
    */
  def redact(value: Json): Json = redact(globalKey, value)
