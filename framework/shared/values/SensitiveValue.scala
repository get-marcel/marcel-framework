package marcel.values

/** Marker evidence that values of `T` are secrets that must never be persisted in the durable log
  * or the effect trace.
  *
  * Detection is by type, not by a per-command annotation: giving a type `SensitiveValue` evidence
  * is enough. It is a typeclass rather than a supertrait so it works for opaque types such as
  * `PresenceSecret` and serves both command-argument and effect-parameter redaction.
  */
trait SensitiveValue[T]

object SensitiveValue:
  /** An optional secret is still sensitive. A missing value has nothing to redact. */
  given [T](using SensitiveValue[T]): SensitiveValue[Option[T]] with {}
