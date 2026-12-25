package marcel.macros

import marcel.policy.{ReadRuleEntry, ReadRules}

import scala.deriving.Mirror
import scala.quoted.*

object ReadRulesMacro:

  def exhaustiveImpl[S: Type, Scope: Type](
      entriesExpr: Expr[Seq[ReadRuleEntry[S, Scope, ?]]]
  )(using q: Quotes): Expr[ReadRules[S, Scope]] =
    import q.reflect.*

    val mirrorTpe = TypeRepr.of[Mirror.ProductOf[S]]
    val mirrorTerm = Implicits.search(mirrorTpe) match
      case s: ImplicitSearchSuccess => s.tree
      case _: ImplicitSearchFailure =>
        report.errorAndAbort(
          s"ReadRules.exhaustive[${TypeRepr.of[S].show}] requires the schema to be a named tuple."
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
        s"ReadRules.exhaustive must name every app entity exactly once.$missingMsg$extraMsg$dupMsg"
      )

    '{ ReadRules.unsafePartial[S, Scope](${ entriesExpr }*) }

  private def entryEntityType(using q: Quotes)(term: q.reflect.Term): q.reflect.TypeRepr =
    import q.reflect.*
    term.tpe.widen.dealias match
      case AppliedType(_, List(_, _, entityTpe)) => entityTpe.dealias
      case other =>
        report.errorAndAbort(
          s"ReadRules.exhaustive entries must have type ReadRuleEntry[S, Scope, A], got: ${other.show}"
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
          s"ReadRules.exhaustive expected literal varargs, got: ${other.show}"
        )

  private def readTypeTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(_, List(head, tail)) =>
        head :: readTypeTuple(tail)
      case other =>
        if other =:= TypeRepr.of[EmptyTuple] then Nil
        else report.errorAndAbort(s"expected tuple of schema element types, got: ${other.show}")
