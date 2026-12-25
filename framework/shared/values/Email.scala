package marcel.values

import marcel.core.*
import marcel.forms.*

import io.circe.{Decoder, Encoder, KeyDecoder, KeyEncoder}

/** Typed email address. Constructed only via `Email.parse` (runtime input, returns `Either`) or
  * `Email.unsafe` (same validation, parse-or-throw — for tests + seed migrations where the literal
  * is known good). The point of the opaque type is that no other code path can produce an `Email`
  * value — a function asking for `Email` is guaranteed by the type system to never see a malformed
  * string.
  *
  * Normalization: `parse` trims whitespace and lowercases. `alice@x.com`, `ALICE@x.com`, and `
  * alice@x.com ` collapse to the same `Email`. This matches how login / uniqueness should behave in
  * practice (gmail-style case-insensitive local-parts) and removes a class of "looks the same but
  * compares unequal" bugs.
  *
  * The codec writes/reads `email` as a JSON string. Decoder re-validates: a malformed string in a
  * persisted event log fails replay loudly rather than silently producing a bad `Email`. In the
  * very-early-dev phase of Marcel that's the right trade — we'd rather crash on bad data than
  * smuggle it through.
  *
  * Validation is pragmatic, not RFC 5322 (that regex is famously cursed). One `@`, no whitespace, a
  * domain with a dot, total length ≤ 254. Unicode / IP-literal addresses are rejected — add when an
  * app actually needs them.
  */
opaque type Email = String

object Email:

  /** Practical email regex — covers the addresses real apps see without trying to be RFC 5322
    * complete. Local-part allows letters/digits/`.`/`_`/`%`/`+`/`-`. Domain is a dot-separated
    * label sequence ending in a 2+ char TLD.
    */
  private val Pattern = "^[A-Za-z0-9._%+\\-]+@[A-Za-z0-9.\\-]+\\.[A-Za-z]{2,}$".r

  private val MaxLength = 254

  /** Validate + normalize. Empty/whitespace, too-long, and shape-violating inputs all map to
    * `DomainPrimitiveFailure.InvalidEmail` — the caller can attach a human message.
    */
  def parse(raw: String): Either[DomainPrimitiveFailure, Email] =
    if raw == null then Left(DomainPrimitiveFailure.InvalidEmail)
    else
      val normalized = raw.trim.toLowerCase
      if normalized.isEmpty then Left(DomainPrimitiveFailure.InvalidEmail)
      else if normalized.length > MaxLength then Left(DomainPrimitiveFailure.InvalidEmail)
      else if !Pattern.matches(normalized) then Left(DomainPrimitiveFailure.InvalidEmail)
      else Right(normalized)

  /** Parse-or-throw. Runs exactly the same validation + normalization as `parse` and throws
    * `IllegalArgumentException` on bad input — there is no constructor that bypasses validation.
    * For literals known good at write time (tests, seed migrations, effect config); user input goes
    * through `parse` so the caller can surface a 422 instead of crashing the handler.
    */
  def unsafe(s: String): Email =
    // Code-only message, matching the other domain primitives: the raw input is an email
    // address (PII) and exception messages end up in logs.
    parse(s).fold(failure => throw new IllegalArgumentException(failure.code), identity)

  extension (e: Email) def value: String = e

  given Encoder[Email] = Encoder[String].contramap(_.value)

  given Decoder[Email] = Decoder[String].emap(s => parse(s).left.map(_ => s"invalid email: $s"))

  given MarcelPrimitive[Email] with
    def fieldDef(required: Boolean): FieldDef =
      FieldDef.Str(required = required, default = None)
    def constraints: List[FieldConstraint] =
      List(FieldConstraint.Email)

  given KeyEncoder[Email] = KeyEncoder[String].contramap(_.value)
  given KeyDecoder[Email] = KeyDecoder.instance(s => parse(s).toOption)
  given Ordering[Email] = Ordering[String]
