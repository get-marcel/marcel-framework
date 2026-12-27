package marcel.macros

import marcel.codec.PercentEncoding
import marcel.policy.AuthedPage
import marcel.routes.{
  HoleSpec,
  PageCase,
  Pattern1,
  Pattern2,
  Pattern3,
  ReservedNamespace,
  Route,
  Route0,
  Route1,
  Route2,
  Route3,
  RouteEntry,
  RouteFor,
  RouteTableEntry,
  Routes,
  UrlArg
}

import scala.quoted.*

object RoutesMacro:

  def applyImpl[Page: Type](
      entriesExpr: Expr[Seq[RouteEntry[Page]]]
  )(using q: Quotes): Expr[Routes[Page, ?]] =
    import q.reflect.*

    val pageType = TypeRepr.of[Page].dealias
    val pageSymbol = pageType.typeSymbol
    val isSealed =
      pageSymbol.flags
        .is(Flags.Enum) || (pageSymbol.isClassDef && pageSymbol.flags.is(Flags.Sealed))
    if !isSealed then
      report.errorAndAbort(
        s"Routes[${pageType.show}] requires a sealed Page type (enum or sealed trait)."
      )

    val pageCases = pageSymbol.children.map(RouteTypes.normalizeCase)
    if pageCases.isEmpty then
      report.errorAndAbort(s"Routes[${pageType.show}]: the Page type has no cases.")

    val entries = entriesExpr match
      case Varargs(entryExprs) => entryExprs.toList
      case other =>
        report.errorAndAbort(
          s"Routes[...] expected literal varargs of Route entries, got: ${other.show}"
        )

    val entryTypes = entries.map(_.asTerm.tpe.widen.dealias)
    val tableEntry =
      TypeApply(Select.unique('{ Routes }.asTerm, "tableEntry"), List(TypeTree.of[Page]))

    val (routedCases, tableEntries) = entries
      .zip(entryTypes)
      .map { (entry, entryType) =>
        val (routedCase, caseType) = RouteTypes
          .caseTypeOf(entryType)
          .flatMap(caseType =>
            RouteTypes.caseSymbol(caseType).filter(_ != pageSymbol).map(_ -> caseType)
          )
          .getOrElse(
            report.errorAndAbort(
              s"Routes[${pageType.show}]: this entry does not name its Page case. Write " +
                "Route.static[Page.X](path)(Page.X(...)) for a static case with fields, " +
                "Route.static[Page.X.type](path)(Page.X) for a case without fields, or " +
                "Route[Page.X](pattern)(build)(extract) for a route with URL params.",
              entry.asTerm.pos
            )
          )
        val requiresLogin = Literal(BooleanConstant(caseType <:< TypeRepr.of[AuthedPage]))
        // Preserve the builder's app-source position for CLI inspection.
        routedCase -> Apply(tableEntry, List(entry.asTerm, requiresLogin))
          .asExprOf[RouteTableEntry[Page]]
      }
      .unzip

    val routedSet = routedCases.toSet
    val missing = pageCases.filterNot(routedSet.contains)
    val extra = routedCases.filterNot(pageCases.toSet.contains)
    val duplicates = routedCases
      .groupBy(identity)
      .collect { case (routedCase, hits) if hits.sizeIs > 1 => routedCase.name }
      .toList
      .sorted

    if missing.nonEmpty || extra.nonEmpty || duplicates.nonEmpty then
      val missingMessage =
        if missing.isEmpty then ""
        else s" missing a route: ${missing.map(_.name).mkString(", ")}."
      val extraMessage =
        if extra.isEmpty then ""
        else s" not a ${pageSymbol.name} case: ${extra.map(_.name).mkString(", ")}."
      val duplicateMessage =
        if duplicates.isEmpty then ""
        else s" routed twice: ${duplicates.mkString(", ")}."
      report.errorAndAbort(
        s"Routes[${pageType.show}]: every Page case needs exactly one route." +
          s"$missingMessage$extraMessage$duplicateMessage"
      )

    reportDotSegments(pageType.show, entries.map(_.asTerm))
    reportShadowedRoutes(pageType.show, entries.map(_.asTerm))
    reportReservedNamespaces(pageType.show, entries.map(_.asTerm))

    val entriesTuple = entryTypes.foldRight(TypeRepr.of[EmptyTuple])((entryType, rest) =>
      TypeRepr.of[*:].appliedTo(List(entryType, rest))
    )
    entriesTuple.asType match
      case '[
          type entries <: Tuple; entries] =>
        '{ Routes.typed[Page, entries](${ Varargs(tableEntries) }*) }
      case _ => report.errorAndAbort("Routes[...]: could not type the route entries.")

  def urlForImpl[Page: Type, Entries <: Tuple: Type, C: Type](
      routes: Expr[Routes[Page, Entries]]
  )(using Quotes): Expr[Any] =
    val (index, entryType) = entryFor[Entries, C]("urlFor")
    val entry = '{ $routes.entryAt(${ Expr(index) }) }
    entryType.asType match
      case '[Route0[c]] => '{ $entry.asInstanceOf[Route0[c]].link }
      case '[Route1[c, i, o, f]] => '{ $entry.asInstanceOf[Route1[c, i, o, f]].link }
      case '[Route2[c, i1, o1, i2, o2, f]] =>
        '{ $entry.asInstanceOf[Route2[c, i1, o1, i2, o2, f]].link }
      case '[Route3[c, i1, o1, i2, o2, i3, o3, f]] =>
        '{ $entry.asInstanceOf[Route3[c, i1, o1, i2, o2, i3, o3, f]].link }
      case _ => quotes.reflect.report.errorAndAbort(s"urlFor: unsupported route ${entryType.show}")

  def pageCaseImpl[Page: Type, Entries <: Tuple: Type, C: Type](
      routes: Expr[Routes[Page, Entries]]
  )(using Quotes): Expr[PageCase] =
    val (index, _) = entryFor[Entries, C]("pageCase")
    '{ PageCase($routes.entryAt(${ Expr(index) })) }

  private def entryFor[Entries <: Tuple: Type, C: Type](member: String)(using
      q: Quotes
  ): (Int, q.reflect.TypeRepr) =
    import q.reflect.*
    val entryTypes = RouteTypes.tupleElements(TypeRepr.of[Entries])
    if entryTypes.isEmpty then
      report.errorAndAbort(
        s"$member: this route table's type does not list its entries. Call it on the table's own " +
          "val (`AppRoutes.table`), not on `App.routes`."
      )
    val target = TypeRepr.of[C]
    val index =
      entryTypes.indexWhere(entryType => RouteTypes.caseTypeOf(entryType).exists(_ =:= target))
    if index < 0 then
      report.errorAndAbort(s"$member[${target.show}]: no route targets this Page case.")
    (index, entryTypes(index))

  private def reportDotSegments(using
      q: Quotes
  )(pageName: String, entries: List[q.reflect.Term]): Unit =
    import q.reflect.*
    entries.foreach(entry =>
      RoutePatterns
        .of(entry)
        .filter(_.exists(RoutePatterns.isDotSegment))
        .foreach(segments =>
          report.error(
            s"Routes[$pageName]: browsers drop `.` and `..` path segments, so no URL reaches " +
              s"this route (${RoutePatterns.show(segments)}). Rename those segments.",
            entry.pos
          )
        )
    )

  private def reportShadowedRoutes(using
      q: Quotes
  )(pageName: String, entries: List[q.reflect.Term]): Unit =
    import q.reflect.*
    val patterns = entries.flatMap(entry => RoutePatterns.of(entry).map(entry -> _))
    patterns.zipWithIndex.foreach { case ((entry, later), laterIndex) =>
      patterns
        .take(laterIndex)
        .map((_, earlier) => earlier)
        .find(RoutePatterns.isShadowed(_, later))
        .foreach(earlier =>
          report.error(
            s"Routes[$pageName]: URLs of this route (${RoutePatterns.show(later)}) can open " +
              s"the earlier route ${RoutePatterns.show(earlier)} instead. List the route with " +
              "the literal segment first, or tell the two paths apart by a literal.",
            entry.pos
          )
        )
    }

  private def reportReservedNamespaces(using
      q: Quotes
  )(pageName: String, entries: List[q.reflect.Term]): Unit =
    import q.reflect.*
    entries.foreach(entry =>
      RoutePatterns.of(entry) match
        case None =>
          report.error(
            s"Routes[$pageName]: write this route inside Routes(...), with its path as a " +
              "`transparent inline def` of shared/AppPaths.scala or as string literals and " +
              "arg[...] holes in place, so the compiler can check it against the paths the app " +
              "server owns.",
            entry.pos
          )
        case Some(segments) =>
          RoutePatterns
            .reservedNamespaceOf(segments)
            .foreach(namespace =>
              report.error(
                s"Routes[$pageName]: URLs of this route (${RoutePatterns.show(segments)}) can " +
                  s"start with /${namespace.segment}, which the app server owns. A route cannot " +
                  s"start with ${ReservedNamespace.values.map("/" + _.segment).mkString(", ")}.",
                entry.pos
              )
            )
    )

private[marcel] enum PatternSegment:
  case Literal(value: String)
  // `accepts` and `finiteValues` take a segment as a URL spells it.
  case Hole(valueType: String, accepts: String => Boolean, finiteValues: Option[Set[String]])

private[marcel] object RoutePatterns:
  def of(using q: Quotes)(entry: q.reflect.Term): Option[List[PatternSegment]] =
    pathArgument(entry).flatMap(segmentsOf)

  def isDotSegment(segment: PatternSegment): Boolean = segment match
    case PatternSegment.Literal(value) => value == "." || value == ".."
    case PatternSegment.Hole(_, _, _) => false

  def isSameAddress(first: List[PatternSegment], second: List[PatternSegment]): Boolean =
    first.lengthCompare(second) == 0 && first.zip(second).forall {
      case (PatternSegment.Literal(first), PatternSegment.Literal(second)) => first == second
      case (PatternSegment.Hole(first, _, _), PatternSegment.Hole(second, _, _)) => first == second
      case _ => false
    }

  def canMatchSameUrl(first: List[PatternSegment], second: List[PatternSegment]): Boolean =
    first.lengthCompare(second) == 0 && first.zip(second).forall {
      case (PatternSegment.Literal(first), PatternSegment.Literal(second)) => first == second
      case (PatternSegment.Literal(literal), PatternSegment.Hole(_, accepts, _)) =>
        accepts(PercentEncoding.encode(literal))
      case (PatternSegment.Hole(_, accepts, _), PatternSegment.Literal(literal)) =>
        accepts(PercentEncoding.encode(literal))
      case (PatternSegment.Hole(_, _, Some(values)), PatternSegment.Hole(_, accepts, _)) =>
        values.exists(accepts)
      case (PatternSegment.Hole(_, accepts, _), PatternSegment.Hole(_, _, Some(values))) =>
        values.exists(accepts)
      case (PatternSegment.Hole(_, _, None), PatternSegment.Hole(_, _, None)) => true
    }

  def isShadowed(earlier: List[PatternSegment], later: List[PatternSegment]): Boolean =
    val positions = earlier.zip(later)
    val isEarlierMoreSpecific =
      positions.exists {
        case (PatternSegment.Literal(_), PatternSegment.Hole(_, _, _)) => true
        case _ => false
      } && positions.forall {
        case (PatternSegment.Hole(_, _, _), PatternSegment.Literal(_)) => false
        case _ => true
      }
    canMatchSameUrl(earlier, later) && !isEarlierMoreSpecific

  def reservedNamespaceOf(segments: List[PatternSegment]): Option[ReservedNamespace] =
    segments.headOption.flatMap {
      case PatternSegment.Literal(value) => ReservedNamespace.named(value)
      case PatternSegment.Hole(_, _, Some(values)) =>
        val namedNamespaces = values.flatMap(Routes.reservedNamespaceOf)
        ReservedNamespace.values.find(namedNamespaces.contains)
      case PatternSegment.Hole(_, _, None) => None
    }

  def show(segments: List[PatternSegment]): String =
    segments
      .map {
        case PatternSegment.Literal(value) => value
        case PatternSegment.Hole(_, _, _) => ":param"
      }
      .mkString("/", "/", "")

  private def pathArgument(using q: Quotes)(term: q.reflect.Term): Option[q.reflect.Term] =
    import q.reflect.*
    val builders =
      TypeRepr.of[RouteFor[?]].typeSymbol.methodMember("apply") ++
        TypeRepr.of[Route.type].typeSymbol.methodMember("static")
    def isBuilder(function: Term): Boolean = function match
      case TypeApply(select: Select, _) => builders.contains(select.symbol)
      case select: Select => builders.contains(select.symbol)
      case _ => false
    term match
      case Inlined(_, _, body) => pathArgument(body)
      case Typed(inner, _) => pathArgument(inner)
      case Block(_, result) => pathArgument(result)
      case Apply(function, List(NamedArg(_, path))) if isBuilder(function) => Some(path)
      case Apply(function, arguments) if isBuilder(function) => arguments.headOption
      case Apply(function, _) => pathArgument(function)
      case TypeApply(function, _) => pathArgument(function)
      case Select(qualifier, _) => pathArgument(qualifier)
      case _ => None

  def segmentsOf(using q: Quotes)(path: q.reflect.Term): Option[List[PatternSegment]] =
    import q.reflect.*
    val holeSpecSymbol = TypeRepr.of[HoleSpec[?, ?]].typeSymbol
    val slashes = Symbol.requiredMethod("marcel.routes./") :: List(
      TypeRepr.of[Pattern1[?, ?]],
      TypeRepr.of[Pattern2[?, ?, ?, ?]],
      TypeRepr.of[Pattern3[?, ?, ?, ?, ?, ?]]
    ).flatMap(_.typeSymbol.methodMember("/"))
    def isSlash(function: Term): Boolean = slashes.contains(function.symbol)
    def receiverOf(function: Term): Option[Term] = function match
      case TypeApply(inner, _) => receiverOf(inner)
      case Select(receiver, _) => Some(receiver)
      case Apply(extension, List(start)) if isSlash(extension) => Some(start)
      case _ => None
    def joined(left: Term, right: Term): Option[List[PatternSegment]] =
      for
        leftSegments <- walk(left)
        rightSegments <- walk(right)
      yield leftSegments ++ rightSegments
    def walk(term: Term): Option[List[PatternSegment]] = term match
      case Inlined(_, _, body) => walk(body)
      case Typed(inner, _) => walk(inner)
      case Literal(StringConstant(value)) =>
        Some(Routes.splitPath(value).map(PatternSegment.Literal(_)))
      case hole if hole.tpe.widen.derivesFrom(holeSpecSymbol) => Some(List(holeOf(hole.tpe.widen)))
      case Apply(function, List(next)) if isSlash(function) =>
        receiverOf(function).flatMap(joined(_, next))
      case _ => None
    walk(path)

  private def holeOf(using q: Quotes)(holeSpec: q.reflect.TypeRepr): PatternSegment =
    import q.reflect.*
    holeSpec.baseType(TypeRepr.of[HoleSpec[?, ?]].typeSymbol) match
      case AppliedType(_, List(_, urlType)) =>
        val valueType = urlType.dealias
        if valueType <:< TypeRepr.of[Int] then
          PatternSegment.Hole(valueType.show, _.toIntOption.isDefined, None)
        else if valueType <:< TypeRepr.of[Long] then
          PatternSegment.Hole(valueType.show, _.toLongOption.isDefined, None)
        else if valueType.typeSymbol.flags.is(Flags.Enum) then
          val caseSegments =
            valueType.typeSymbol.children
              .map(child => summon[UrlArg[String]].show(child.name))
              .toSet
          PatternSegment.Hole(valueType.show, caseSegments.contains, Some(caseSegments))
        else PatternSegment.Hole(valueType.show, _ => true, None)
      case _ => PatternSegment.Hole(holeSpec.show, _ => true, None)

private object RouteTypes:
  def caseTypeOf(using q: Quotes)(entryType: q.reflect.TypeRepr): Option[q.reflect.TypeRepr] =
    import q.reflect.*
    val routeClasses = Set(
      TypeRepr.of[Route0[?]].typeSymbol,
      TypeRepr.of[Route1[?, ?, ?, ?]].typeSymbol,
      TypeRepr.of[Route2[?, ?, ?, ?, ?, ?]].typeSymbol,
      TypeRepr.of[Route3[?, ?, ?, ?, ?, ?, ?, ?]].typeSymbol
    )
    entryType.dealias match
      case AppliedType(constructor, caseType :: _) if routeClasses(constructor.typeSymbol) =>
        Some(caseType)
      case _ => None

  def caseSymbol(using q: Quotes)(caseType: q.reflect.TypeRepr): Option[q.reflect.Symbol] =
    import q.reflect.*
    caseType match
      case singleton: TermRef => Some(normalizeCase(singleton.termSymbol))
      case other =>
        val symbol = other.dealias.typeSymbol
        Option.when(!symbol.isNoSymbol)(normalizeCase(symbol))

  def normalizeCase(using q: Quotes)(symbol: q.reflect.Symbol): q.reflect.Symbol =
    if !symbol.isClassDef && symbol.moduleClass.exists then symbol.moduleClass else symbol

  def tupleElements(using q: Quotes)(tupleType: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    tupleType.dealias match
      case AppliedType(_, List(head, tail)) if tupleType.dealias <:< TypeRepr.of[NonEmptyTuple] =>
        head :: tupleElements(tail)
      case _ => Nil
