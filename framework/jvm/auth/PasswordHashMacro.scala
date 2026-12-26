package marcel.auth

import scala.quoted.*

/** Macro implementation backing `Password.hash`. Lives in its own file because Scala 3 macros must
  * be defined in a separate compilation unit from the inline def that splices them (same pattern as
  * `HandlersConventionMacro`/`HandlersConvention`).
  *
  * A compile-time string constant argument is a hard error — see `Password.hash` for the rationale.
  * Anything else (a `val`, a request field, a resolved secret, …) is not a constant as far as
  * `Expr.value` is concerned, so it expands to the real runtime hash unchanged. This is a tripwire
  * against the naive literal, not dataflow analysis: `val p = "literal"; Password.hash(p)` still
  * compiles, by design.
  */
object PasswordHashMacro:
  def hashImpl(plainExpr: Expr[String])(using q: Quotes): Expr[String] =
    import q.reflect.*
    plainExpr.value match
      case Some(_) =>
        report.errorAndAbort(
          "never hardcode a password: a literal in Password.hash is almost always a mistake. " +
            "Use the first-admin bootstrap call, which grants the contract's builderRoles, or " +
            "read the value from a secret via AppSecrets."
        )
      case None =>
        '{ Password.hashUnsafe($plainExpr) }
