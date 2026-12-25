package marcel.cli.inspection.readers

import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import scala.quoted.Quotes

/** Extracts only routes listed in the Scala.js `Routes` table. */
private[cli] object NavigationReader:

  private[cli] val PageObjectName = "[A-Z][A-Za-z0-9]*Page".r

  /** Wildcard parameters use the `:argN` fallback. */
  private val HoleName = "[a-z][A-Za-z0-9]*".r

  private val RouteBuilderForms: Set[String] =
    FrameworkTypes.RouteStaticForms ++ FrameworkTypes.RouteApplyForms

  def read(using
      quotes: Quotes
  )(
      apply: quotes.reflect.Apply,
      locate: quotes.reflect.Position => Option[SourceLocation],
      framework: FrameworkSymbols[quotes.type]
  ): List[(Int, ActualNavigation)] =
    import quotes.reflect.*

    def entriesOf(term: Term): List[Term] =
      FrameworkCall.varargElements(term).getOrElse(List(FrameworkCall.value(term)))

    /** Require the complete application, which has the `RouteEntry` type. */
    def isRouteBuilder(term: Term): Boolean =
      FrameworkCall.of(term).exists(_.isOneOf(RouteBuilderForms)) &&
        framework.isTypeConformingToAny(term.tpe.widen, Set(FrameworkMarker.RouteEntry))

    /** `.onMissing` returns the entry, so locate its original builder call. */
    def builderOf(entry: Term): Option[FrameworkCall[quotes.type]] =
      TreeSearch
        .inSourceOrder(entry) {
          case value: Apply if isRouteBuilder(value) => Some(value)
          case _ => None
        }
        .headOption
        .flatMap(FrameworkCall.of(_))

    /** Resolve the page object from the `init` member's owner symbol. */
    def pageRef(term: Term): Option[String] =
      TreeSearch
        .inSourceOrder(term) {
          case select: Select if select.name == "init" && select.symbol.exists =>
            Some(AppDefinitions.refOf(select.symbol.owner)).filter(PageObjectName.matches)
          case _ => None
        }
        .headOption

    /** Source offsets restore order in the left-nested path expression. */
    def patternTokens(term: Term): List[Option[String]] =
      TreeSearch.inSourceOrder(term) {
        case Literal(StringConstant(value)) => Some(Some(value))
        case value: Term
            if framework.isTypeOfAnyMarker(value.tpe.widen, Set(FrameworkMarker.HoleSpec)) =>
          Some(None)
        case _ => None
      }

    /** Keep blank parameter names so wildcards cannot shift later holes. */
    def holeNames(term: Term): List[Option[String]] =
      FrameworkCall
        .lambda(term)
        .toList
        .flatMap(_.termParamss.flatMap(_.params))
        .map(parameter => Option.when(HoleName.matches(parameter.name))(parameter.name))

    def route(pattern: Term, build: Term): String =
      val names = holeNames(build)
      val (_, segments) = patternTokens(pattern).foldLeft((0, List.empty[String])) {
        case ((hole, found), Some(literal)) =>
          hole -> (found ++ literal.split('/').toList.filter(_.nonEmpty))
        case ((hole, found), None) =>
          val name = names.lift(hole).flatten.getOrElse(s"arg${hole + 1}")
          (hole + 1) -> (found :+ s":$name")
      }
      if segments.isEmpty then "/" else segments.mkString("/", "/", "")

    def navigationOf(builder: FrameworkCall[quotes.type]): Option[(Int, ActualNavigation)] =
      val isStatic = builder.isOneOf(FrameworkTypes.RouteStaticForms)
      val (patternParameter, pageParameter) =
        if isStatic then (FrameworkTypes.RouteStaticPath, FrameworkTypes.RouteStaticPage)
        else (FrameworkTypes.RoutePattern, FrameworkTypes.RouteBuild)
      for
        pattern <- builder.argument(patternParameter).toOption
        page <- builder.argument(pageParameter).toOption
        ref <- pageRef(page)
        path <-
          if isStatic then FrameworkCall.stringLiteral(pattern).filter(_.nonEmpty)
          else Some(route(pattern, page))
        source <- locate(builder.position)
      yield builder.position.start -> ActualNavigation(ref, path, source)

    FrameworkCall
      .of(apply)
      .filter(_.isOneOf(FrameworkTypes.RoutesTableForms))
      .flatMap(_.argument(FrameworkTypes.RoutesEntries).toOption)
      .toList
      .flatMap(entriesOf)
      .flatMap(entry => builderOf(entry).flatMap(navigationOf))
