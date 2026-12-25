package marcel.simulator

import marcel.read.QuerySpec

import scala.quoted.{Expr, Quotes, Type}

/** Reads a query's wire name and result type off the `QuerySpec` companion of its args type — the
  * read-side twin of [[CommandNameMacro]].
  *
  * The two refusals below reach only an explicit `QuerySpecOf.derived[A]`: at a `.query(...)` call
  * site the macro runs inside implicit search, where `errorAndAbort` reads as "no such given", so
  * the compiler prints [[QuerySpecOf]]'s `@implicitNotFound` instead. Neither is `compileErrors`-
  * tested — that crashes bloop's incremental compiler, the convention `ScenarioDslRejectionSpec`
  * records — so both were verified by a throwaway build.
  */
private[simulator] object QuerySpecMacro:

  def deriveQuerySpec[A: Type](using quotes: Quotes): Expr[QuerySpecOf[A]] =
    import quotes.reflect.*

    val argsSymbol = TypeRepr.of[A].typeSymbol
    val specSymbol = argsSymbol.companionModule

    if specSymbol.isNoSymbol then
      report.errorAndAbort(
        s"${argsSymbol.name} has no companion object, so the simulator cannot find the " +
          s"QuerySpec that gives it a wire name. A query is a `case class ${argsSymbol.name}` " +
          s"plus an `object ${argsSymbol.name} extends QuerySpec[...]` next to it."
      )

    val specReference = Ref(specSymbol)

    def refuse(): Nothing =
      report.errorAndAbort(
        s"object ${specSymbol.name} is not the QuerySpec for ${argsSymbol.name}, so the " +
          s"simulator cannot post it by name. Declare `object ${argsSymbol.name} extends " +
          s"QuerySpec[Schema, AuthContext, ${argsSymbol.name}, Proof, Result]` (usually through " +
          "the app's `AuthedQuery` / `PublicQuery` alias)."
      )

    // The base type pins every parameter at once, including the result `R`.
    specReference.tpe.baseType(TypeRepr.of[QuerySpec[?, ?, ?, ?, ?]].typeSymbol) match
      case AppliedType(_, List(_, _, argsType, _, resultType)) if argsType =:= TypeRepr.of[A] =>
        resultType.asType match
          case '[result] =>
            val spec = specReference.asExprOf[QuerySpec[Nothing, Nothing, A, Any, result]]
            '{ QuerySpecOf.of[A, result]($spec.name) }
      case _ => refuse()
