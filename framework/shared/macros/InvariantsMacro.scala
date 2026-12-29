package marcel.macros

import marcel.rules.{InvariantEntry, InvariantSet, Invariants}

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.HexFormat
import scala.deriving.Mirror
import scala.quoted.*

/** Exhaustiveness check for `Invariants.exhaustive[Schema](...)` — same named-tuple-mirror walk as
  * `ReadRulesMacro.exhaustiveImpl`, with one relaxation: an entity may appear in MULTIPLE entries
  * (two limits on the same entity are natural), but every schema entity must appear at least once.
  * `Invariant.none[E]`-with-other-entries exclusivity is a runtime `require` in `InvariantSet` (the
  * entry types are indistinguishable at compile time).
  */
object InvariantsMacro:

  def exhaustiveImpl[S: Type](
      entriesExpr: Expr[Seq[InvariantEntry[?]]]
  )(using q: Quotes): Expr[InvariantSet] =
    import q.reflect.*

    val mirrorTpe = TypeRepr.of[Mirror.ProductOf[S]]
    val mirrorTerm = Implicits.search(mirrorTpe) match
      case s: ImplicitSearchSuccess => s.tree
      case _: ImplicitSearchFailure =>
        report.errorAndAbort(
          s"Invariants.exhaustive[${TypeRepr.of[S].show}] requires the schema to be a named tuple."
        )

    val schemaTypes = readTypeTuple(TypeSelect(mirrorTerm, "MirroredElemTypes").tpe)
    val schemaSyms = schemaTypes.map(_.typeSymbol).toSet

    val suppliedTypes = entryTerms(entriesExpr.asTerm).map(entryEntityType)
    val suppliedSet = suppliedTypes.map(_.typeSymbol).toSet

    val missing = schemaTypes.filterNot(t => suppliedSet.contains(t.typeSymbol))
    val extra = suppliedTypes.filterNot(t => schemaSyms.contains(t.typeSymbol))

    if missing.nonEmpty || extra.nonEmpty then
      val missingMsg =
        if missing.isEmpty then ""
        else
          s" missing: ${missing.map(_.typeSymbol.name).mkString(", ")} " +
            "(declare invariants or Invariant.none[E])."
      val extraMsg =
        if extra.isEmpty then ""
        else s" not in schema: ${extra.map(_.typeSymbol.name).mkString(", ")}."
      report.errorAndAbort(
        s"Invariants.exhaustive must cover every app entity.$missingMsg$extraMsg"
      )

    val owners =
      Iterator.iterate(Symbol.spliceOwner)(_.owner).takeWhile(!_.isPackageDef).toList
    def hasArguments(method: Symbol) = method.paramSymss.exists(_.nonEmpty)
    // An argument of a parent's constructor cannot refer to its object.
    def isInConstructor = owners.exists(_.isClassConstructor)
    def isInCallOrInstance = owners.exists(owner =>
      (owner.isDefDef && hasArguments(owner)) ||
        (owner.isClassDef && !owner.flags.is(Flags.Module))
    )
    owners
      .find(_.isClassDef)
      .filterNot(_ => isInConstructor || isInCallOrInstance || readsLocal(entriesExpr.asTerm)) match
      case Some(definer) =>
        val name = s"${owners.reverse.map(_.name).mkString(".")} ${digestOf(entriesExpr.show)}"
        val instance = This(definer).asExprOf[Any]
        '{
          Invariants.checkedIn($instance.asInstanceOf[AnyRef].getClass, ${ Expr(name) })(
            ${ entriesExpr }*
          )
        }
      case None => '{ Invariants.checked(${ entriesExpr }*) }

  /** Whether `entries` use a value, a method or an object of a block around them. */
  private def readsLocal(using q: Quotes)(entries: q.reflect.Term): Boolean =
    import q.reflect.*
    def isLocal(symbol: Symbol) =
      symbol.isTerm && !symbol.owner.isClassDef && !symbol.owner.isPackageDef
    object locals extends TreeAccumulator[(Set[Symbol], Set[Symbol])]:
      def foldTree(found: (Set[Symbol], Set[Symbol]), tree: Tree)(
          owner: Symbol
      ): (Set[Symbol], Set[Symbol]) =
        val (defined, used) = found
        val next = tree match
          case definition: Definition => (defined + definition.symbol, used)
          case bound: Bind => (defined + bound.symbol, used)
          case name: Ident if isLocal(name.symbol) => (defined, used + name.symbol)
          case _ => found
        foldOverTree(next, tree)(owner)
    val (defined, used) = locals.foldTree((Set.empty, Set.empty), entries)(Symbol.spliceOwner)
    !used.subsetOf(defined)

  private def digestOf(text: String): String =
    HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(text.getBytes(UTF_8)))

  private def entryEntityType(using q: Quotes)(term: q.reflect.Term): q.reflect.TypeRepr =
    import q.reflect.*
    term.tpe.widen.dealias match
      case AppliedType(_, List(entityTpe)) => entityTpe.dealias
      case other =>
        report.errorAndAbort(
          s"Invariants.exhaustive entries must have type InvariantEntry[A], got: ${other.show}"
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
          s"Invariants.exhaustive expected literal varargs, got: ${other.show}"
        )

  private def readTypeTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(_, List(head, tail)) =>
        head :: readTypeTuple(tail)
      case other =>
        if other =:= TypeRepr.of[EmptyTuple] then Nil
        else report.errorAndAbort(s"expected tuple of schema element types, got: ${other.show}")
