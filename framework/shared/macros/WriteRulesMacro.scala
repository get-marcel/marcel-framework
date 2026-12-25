package marcel.macros

import marcel.core.{EntityDef, FrameworkErrors, OperationError, RefTo}
import marcel.entity.User
import marcel.policy.{AccessRule, WriteRule, WriteRuleEntry, WriteRules}

import marcel.i18n.{FrameworkCopy, Message}
import scala.deriving.Mirror
import scala.quoted.*

object WriteRulesMacro:

  /** Exhaustiveness check over the schema named tuple — direct clone of
    * `ReadRulesMacro.exhaustiveImpl` for the write side: every schema entity must appear exactly
    * once in the supplied entries.
    */
  def exhaustiveImpl[S: Type, AuthContext: Type](
      entriesExpr: Expr[Seq[WriteRuleEntry[S, AuthContext, ?]]]
  )(using q: Quotes): Expr[WriteRules[S, AuthContext]] =
    import q.reflect.*

    val mirrorTpe = TypeRepr.of[Mirror.ProductOf[S]]
    val mirrorTerm = Implicits.search(mirrorTpe) match
      case s: ImplicitSearchSuccess => s.tree
      case _: ImplicitSearchFailure =>
        report.errorAndAbort(
          s"WriteRules.exhaustive[${TypeRepr.of[S].show}] requires the schema to be a named tuple."
        )

    val schemaTypes = readTypeTuple(TypeSelect(mirrorTerm, "MirroredElemTypes").tpe)
    val schemaSyms = schemaTypes.map(_.typeSymbol).toSet

    val suppliedTypes = entryTerms(entriesExpr.asTerm).map(entryEntityType)

    val suppliedSyms = suppliedTypes.map(_.typeSymbol)
    val suppliedSet = suppliedSyms.toSet
    val missing = schemaTypes.filterNot(t => suppliedSet.contains(t.typeSymbol))
    val extra = suppliedTypes.filterNot(t => schemaSyms.contains(t.typeSymbol))
    val duplicates = suppliedSyms
      .groupBy(identity)
      .collect { case (sym, hits) if hits.size > 1 => sym.name }
      .toList
      .sorted

    if missing.nonEmpty || extra.nonEmpty || duplicates.nonEmpty then
      val missingMsg =
        if missing.isEmpty then ""
        else s" missing: ${missing.map(_.typeSymbol.name).mkString(", ")}."
      val extraMsg =
        if extra.isEmpty then ""
        else s" not in schema: ${extra.map(_.typeSymbol.name).mkString(", ")}."
      val dupMsg =
        if duplicates.isEmpty then ""
        else s" duplicate: ${duplicates.mkString(", ")}."
      report.errorAndAbort(
        s"WriteRules.exhaustive must name every app entity exactly once.$missingMsg$extraMsg$dupMsg"
      )

    '{ WriteRules.unsafe[S, AuthContext](${ entriesExpr }*) }

  /** Build the `WriteRule.ownedBy[A]` entry: read the entity's `@ownedBy` annotation (compile error
    * when absent — the rule has no anchor without it) and synthesize the typed owner selector `(a:
    * A) => a.<ownerField>`, so the rule needs no runtime reflection.
    */
  def ownedByImpl[A: Type](
      ed: Expr[EntityDef[A]]
  )(using q: Quotes): Expr[WriteRuleEntry[Any, Any, A]] =
    import q.reflect.*

    val sym = TypeRepr.of[A].typeSymbol
    val field = MarcelEntityMacro.ownedByFieldOf(sym).getOrElse {
      report.errorAndAbort(
        s"WriteRule.ownedBy[${sym.name}] requires the entity to declare its owner field: " +
          s"add @ownedBy(\"<field>\") on ${sym.name} (the field must be a required " +
          s"RefTo[User]). For entities without per-user ownership use WriteRule.authenticated, " +
          s"WriteRule.requireScope, or WriteRule.of(<custom access rule>) instead."
      )
    }

    def selectOwner(a: Expr[A]): Expr[RefTo[User]] =
      Select.unique(a.asTerm, field).asExprOf[RefTo[User]]

    '{
      val entityDef: EntityDef[A] = $ed
      val rule: AccessRule[Any, Any, A, User] = AccessRule
        .authenticated[Any, A]
        .and(
          AccessRule.when[Any, Any, A](
            (row, ctx) => ctx.actor.exists(a => a.id == ${ selectOwner('row) }),
            OperationError.Permission(
              FrameworkErrors.NotOwner,
              Message(FrameworkCopy.notEntityOwner, "entity" -> entityDef.name.value)
            )
          )
        )
      WriteRuleEntry(entityDef, WriteRule(rule, rule, rule))
    }

  private def entryEntityType(using q: Quotes)(term: q.reflect.Term): q.reflect.TypeRepr =
    import q.reflect.*
    term.tpe.widen.dealias match
      case AppliedType(_, List(_, _, entityTpe)) => entityTpe.dealias
      case other =>
        report.errorAndAbort(
          s"WriteRules.exhaustive entries must have type WriteRuleEntry[S, AuthContext, A], " +
            s"got: ${other.show}"
        )

  private def entryTerms(using q: Quotes)(term: q.reflect.Term): List[q.reflect.Term] =
    import q.reflect.*
    term match
      case Inlined(_, _, body) => entryTerms(body)
      case Typed(body, _) => entryTerms(body)
      case Block(Nil, body) => entryTerms(body)
      case Repeated(args, _) => args
      case Apply(_, args) => args
      case other =>
        report.errorAndAbort(
          s"WriteRules.exhaustive expected literal varargs, got: ${other.show}"
        )

  private def readTypeTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(_, List(head, tail)) =>
        head :: readTypeTuple(tail)
      case other =>
        if other =:= TypeRepr.of[EmptyTuple] then Nil
        else report.errorAndAbort(s"expected tuple of schema element types, got: ${other.show}")
