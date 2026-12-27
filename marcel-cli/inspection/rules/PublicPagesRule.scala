package marcel.cli.inspection.rules

import marcel.cli.compile.Platform
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.macros.{PatternSegment, RoutePatterns}
import scala.quoted.Quotes

private enum PublicPagesProblem(
    val code: InspectionCode,
    val message: String,
    val hint: String
):
  case WithoutRoute(address: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPageRouteMismatch,
        s"no route has the address $address",
        "Use the same shared/AppPaths.scala address, with the same param types, in " +
          "js/AppRoutes.scala and here."
      )

  case BehindLogin(address: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPageRouteMismatch,
        s"the page at $address requires login, so no visitor can open what it describes",
        "Remove the entry, or make the page a PublicPage."
      )

  case TakesRouteUrls(address: String, route: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPageRouteMismatch,
        s"$address also fits URLs of the route $route, which would show this page's data",
        s"List $route before $address, with DescribedPage(...) or UndescribedPage(...)."
      )

  case ListedTwice(address: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPageRouteMismatch,
        s"$address is already listed, and only its first entry counts",
        "Keep one entry for each address."
      )

  case TakenByEarlier(address: String, earlier: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPageRouteMismatch,
        s"the earlier entry $earlier takes URLs of $address",
        s"List $address before $earlier, as in js/AppRoutes.scala."
      )

  case NotInPlace
      extends PublicPagesProblem(
        InspectionCode.PublicPagesUnreadable,
        "a public page is not written in place, so it cannot be compared with the route table",
        "Write each DescribedPage(...) and UndescribedPage(...) inside PublicPages(...), with an " +
          "address of shared/AppPaths.scala."
      )

  case NotConnected(entryPoint: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPagesNotConnected,
        s"$entryPoint does not use the app's public pages",
        "Add `override def publicPages: marcel.routes.PublicPages = AppPublicPages.all`."
      )

/** Holds `PublicPages(...)` to the route table and the entry points. */
object PublicPagesRule:

  private[cli] final class Collector(sources: WorkspaceSources, platform: Platform)
      extends TastyPass[List[Diagnostic]](sources, Nil):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): List[Diagnostic] =
      import quotes.reflect.*

      final case class TableRoute(address: List[PatternSegment], requiresLogin: Boolean)
      final case class PageEntry(address: List[PatternSegment], isDescribed: Boolean)

      def report(problem: PublicPagesProblem, site: SourceLocation): Diagnostic =
        Diagnostic(
          problem.code,
          site.file,
          problem.message,
          hint = Some(problem.hint),
          source = Some(site)
        )

      def callsOf(forms: Set[String]): List[FrameworkCall[quotes.type]] =
        tasty.applications
          .flatMap(application => FrameworkCall.of(application.apply))
          .filter(call => call.isOneOf(forms) && call.hasAllArgumentLists)

      def routeTable: List[TableRoute] =
        callsOf(FrameworkTypes.RoutesTableEntryForms).flatMap { call =>
          call.arguments match
            case List(route, Literal(BooleanConstant(requiresLogin))) =>
              RoutePatterns.of(route).map(TableRoute(_, requiresLogin))
            case _ => None
        }

      def entryOf(term: Term): Option[PageEntry] =
        for
          call <- FrameworkCall.of(term)
          isDescribed <-
            if call.isOneOf(FrameworkTypes.DescribedPageForms) then Some(true)
            else Option.when(call.isOneOf(FrameworkTypes.UndescribedPageForms))(false)
          address <- call.arguments.headOption.flatMap(RoutePatterns.segmentsOf)
        yield PageEntry(address, isDescribed)

      def orderProblem(
          entry: PageEntry,
          earlierEntries: List[PageEntry]
      ): Option[PublicPagesProblem] =
        val address = RoutePatterns.show(entry.address)
        if earlierEntries.exists(earlier =>
            RoutePatterns.isSameAddress(earlier.address, entry.address)
          )
        then Some(PublicPagesProblem.ListedTwice(address))
        else
          earlierEntries
            .find(earlier => RoutePatterns.isShadowed(earlier.address, entry.address))
            .map(earlier =>
              PublicPagesProblem.TakenByEarlier(address, RoutePatterns.show(earlier.address))
            )

      def routeProblem(
          entry: PageEntry,
          earlierEntries: List[PageEntry],
          table: List[TableRoute]
      ): Option[PublicPagesProblem] =
        val address = RoutePatterns.show(entry.address)
        val (earlierRoutes, fromOwnRoute) =
          table.span(route => !RoutePatterns.isSameAddress(route.address, entry.address))
        def isListedEarlier(route: TableRoute): Boolean =
          earlierEntries.exists(earlier =>
            RoutePatterns.isSameAddress(earlier.address, route.address)
          )
        fromOwnRoute.headOption match
          case None => Some(PublicPagesProblem.WithoutRoute(address))
          case Some(_) if !entry.isDescribed => None
          case Some(route) if route.requiresLogin => Some(PublicPagesProblem.BehindLogin(address))
          case Some(_) =>
            earlierRoutes
              .find(route =>
                RoutePatterns
                  .canMatchSameUrl(route.address, entry.address) && !isListedEarlier(route)
              )
              .map(route =>
                PublicPagesProblem.TakesRouteUrls(address, RoutePatterns.show(route.address))
              )

      def tableFindings(pages: List[Term], table: List[TableRoute]): List[Diagnostic] =
        val entries = pages.map(entryOf)
        pages.zip(entries).zipWithIndex.flatMap { case ((page, entry), index) =>
          val earlierEntries = entries.take(index).flatten
          val problem = entry match
            case None => Some(PublicPagesProblem.NotInPlace)
            case Some(readable) =>
              orderProblem(readable, earlierEntries)
                .orElse(routeProblem(readable, earlierEntries, table))
          problem.flatMap(found => tasty.sources.spannedLocation(page.pos).map(report(found, _)))
        }

      def isConnected(entryPoint: Symbol): Boolean =
        (entryPoint.fieldMember(FrameworkTypes.PublicPagesMember) ::
          entryPoint.methodMember(FrameworkTypes.PublicPagesMember))
          .exists(member => member.exists && AppDefinitions.isAppOwned(member.owner))

      def connectionFindings: List[Diagnostic] =
        tasty.classes
          .filter(found =>
            tasty.framework
              .isClassDerivedFromAny(found.definition.symbol, FrameworkMarker.entryPointBases) &&
              !isConnected(found.definition.symbol)
          )
          .map(found =>
            report(
              PublicPagesProblem.NotConnected(AppDefinitions.refOf(found.definition.symbol)),
              found.location
            )
          )

      val declared = callsOf(FrameworkTypes.PublicPagesForms)
        .map(call => call.position -> call.literalElements)
      val hasPages = declared.exists((_, pages) => pages.forall(_.nonEmpty))
      val routeFindings = platform match
        case Platform.Jvm => Nil
        case Platform.ScalaJs =>
          val table = routeTable
          declared.flatMap {
            case (_, Some(pages)) => tableFindings(pages, table)
            case (position, None) =>
              tasty.sources
                .spannedLocation(position)
                .map(report(PublicPagesProblem.NotInPlace, _))
                .toList
          }
      Diagnostic.inSiteOrder(routeFindings ++ (if hasPages then connectionFindings else Nil))
