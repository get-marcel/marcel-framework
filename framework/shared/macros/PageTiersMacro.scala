package marcel.macros

import marcel.policy.{AuthedPage, PageTiers, PublicPage}

import scala.quoted.*

/** Macro behind `PageTiers.derived[Page]`. Validates at compile time that every case of the sealed
  * `Page` type extends exactly one of [[PublicPage]] / [[AuthedPage]], then returns the runtime
  * carrier (which only needs an `isInstanceOf[AuthedPage]` check — the markers are real traits on
  * the case classes).
  */
object PageTiersMacro:

  def derivedImpl[Page: Type](using q: Quotes): Expr[PageTiers[Page]] =
    import q.reflect.*

    val pageTpe = TypeRepr.of[Page].dealias
    val sym = pageTpe.typeSymbol
    val isSealed = sym.flags.is(Flags.Enum) || (sym.isClassDef && sym.flags.is(Flags.Sealed))
    if !isSealed then
      report.errorAndAbort(
        s"PageTiers.derived[${pageTpe.show}] requires a sealed Page type (enum or sealed trait)."
      )

    val children = sym.children
    if children.isEmpty then
      report.errorAndAbort(
        s"PageTiers.derived[${pageTpe.show}]: the Page type has no cases."
      )

    val publicTpe = TypeRepr.of[PublicPage]
    val authedTpe = TypeRepr.of[AuthedPage]

    // Enum case classes are type symbols; parameterless enum cases are term symbols (vals of an
    // anonymous class). Both carry the marker traits on their type.
    def caseType(child: Symbol): TypeRepr =
      if child.isClassDef then child.typeRef else child.termRef

    val problems = children.flatMap { child =>
      val tpe = caseType(child)
      val pub = tpe <:< publicTpe
      val authed = tpe <:< authedTpe
      if pub && authed then
        Some(s"`${child.name}` extends both PublicPage and AuthedPage — pick exactly one.")
      else if !pub && !authed then
        Some(
          s"`${child.name}` declares no auth tier. Add `extends ${sym.name}, PublicPage` " +
            s"(renders for everyone) or `extends ${sym.name}, AuthedPage` (renders only after " +
            "server-verified login)."
        )
      else None
    }

    if problems.nonEmpty then
      report.errorAndAbort(
        (s"PageTiers.derived[${pageTpe.show}]: every Page case must declare exactly one auth tier." ::
          problems).mkString("\n- ")
      )

    '{ PageTiers.unsafe[Page]() }
