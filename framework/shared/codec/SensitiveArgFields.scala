package marcel.codec

import marcel.macros.SensitiveArgFieldsMacro

/** Compile-derived arg-field metadata used by the runtime's sensitive-args redaction:
  *
  *   - `names` — the field NAMES of a command-args type `A` whose static field type carries
  *     [[SensitiveValue]] evidence. The runtime redacts those keys from the persisted `argsMap`
  *     (`CommandInvoked.args` / `CommandRejected.args` and the retry-dedup comparison).
  *   - `declared` — ALL of `A`'s declared case-class field names, the fail-closed guard: redaction
  *     matches keys by NAME, so a custom circe codec that RENAMES keys on the wire (e.g. `apiToken`
  *     encoded as `api_token`) would silently defeat it. When `names` is non-empty and the encoded
  *     map contains any key outside `declared`, the runtime rejects the command loudly instead of
  *     persisting a possibly-unredacted secret. Commands with no sensitive field skip the check
  *     entirely (zero cost, any codec allowed).
  *   - `signature` — what `CommandSpec.argsSignature` returns; `None` when `A` holds an abstract
  *     type.
  *
  * Derive it where `A` is concrete: derived at an abstract `A`, it finds no field.
  */
final class SensitiveArgFields[A](
    val names: Set[String],
    val declared: Set[String],
    private[marcel] val signature: Option[ArgsSignature]
)

object SensitiveArgFields:
  /** Compile-time derivation: scan `A`'s case-class fields, keep the names whose field type has a
    * `SensitiveValue` given in scope, and record the full declared field-name set. Non-case-class /
    * abstract `A` yields empty sets (no sensitive fields → no guard). Fails to compile when `A`
    * carries a `StoredFileRef`: a command takes `FileContent` and uploads it. Fails to compile in a
    * `CommandSpec` whose `A` carries a `Patch` and that does not declare `onConflict`.
    */
  inline given derived[A]: SensitiveArgFields[A] = ${ SensitiveArgFieldsMacro.derive[A] }
