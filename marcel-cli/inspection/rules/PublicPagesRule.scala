package marcel.cli.inspection.rules

import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.macros.{PatternSegment, RoutePatterns}
import scala.quoted.Quotes

/** Holds the app's `PublicPages(...)` to its route table and to the entry points that serve it. */
object PublicPagesRule:

  // Only the Scala.js build has the route table.
  private[cli] final class Collector(sources: WorkspaceSources)
      extends TastyPass[List[Diagnostic]](sources, Nil):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): List[Diagnostic] =
      import quotes.reflect.*

      final case class TableRoute(address: List[PatternSegment], requiresLogin: Boolean)
      final case class PageEntry(address: List[PatternSegment], isDescribed: Boolean, site: Term)

      def report(code: InspectionCode, site: SourceLocation, message: String, hint: String) =
        Diagnostic(code, site.file, message, hint = Some(hint), source = Some(site))

      def callsOf(forms: Set[String]): List[FrameworkCall[quotes.type]] =
        tasty.applications
          .flatMap(application => FrameworkCall.of(application.apply))
          .filter(call => call.isOneOf(forms) && call.hasAllArgumentLists)

      val table: List[TableRoute] =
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
        yield PageEntry(address, isDescribed, term)

      def isSameAddress(first: List[PatternSegment], second: List[PatternSegment]): Boolean =
        RoutePatterns.show(first) == RoutePatterns.show(second)

      def routeProblem(
          entry: PageEntry,
          earlierEntries: List[PageEntry]
      ): Option[(String, String)] =
        val address = RoutePatterns.show(entry.address)
        val routeIndex = table.indexWhere(route => isSameAddress(route.address, entry.address))
        def isListedEarlier(route: TableRoute): Boolean =
          earlierEntries.exists(earlier => isSameAddress(earlier.address, route.address))
        if routeIndex < 0 then
          Some(
            s"no route has the address $address" ->
              "Use the same shared/AppPaths.scala address in js/AppRoutes.scala and here."
          )
        else if !entry.isDescribed then None
        else if table(routeIndex).requiresLogin then
          Some(
            s"the page at $address requires login, so no visitor can open what it describes" ->
              "Remove the entry, or make the page a PublicPage."
          )
        else
          table
            .take(routeIndex)
            .find(route =>
              RoutePatterns.canMatchSameUrl(route.address, entry.address) && !isListedEarlier(route)
            )
            .map { route =>
              val taken = RoutePatterns.show(route.address)
              s"$address also fits URLs of the route $taken, which would show this page's data" ->
                s"List $taken before $address, with DescribedPage(...) or UndescribedPage(...)."
            }

      def tableFindings(pages: List[Term]): List[Diagnostic] =
        pages.zip(pages.inits.toList.reverse).flatMap { (page, earlier) =>
          tasty.sources.spannedLocation(page.pos).toList.flatMap { site =>
            entryOf(page) match
              case None => List(unreadable(site))
              case Some(entry) =>
                routeProblem(entry, earlier.flatMap(entryOf)).map { (message, hint) =>
                  report(InspectionCode.PublicPageRouteMismatch, site, message, hint)
                }.toList
          }
        }

      def unreadable(site: SourceLocation): Diagnostic =
        report(
          InspectionCode.PublicPagesUnreadable,
          site,
          "a public page is not written in place, so it cannot be compared with the route table",
          "Write each DescribedPage(...) and UndescribedPage(...) inside PublicPages(...), with an " +
            "address of shared/AppPaths.scala."
        )

      def isConnected(entryPoint: Symbol): Boolean =
        (entryPoint.fieldMember(FrameworkTypes.PublicPagesMember) ::
          entryPoint.methodMember(FrameworkTypes.PublicPagesMember))
          .exists(member => member.exists && AppDefinitions.isAppOwned(member.owner))

      def connectionFindings: List[Diagnostic] =
        tasty.classes
          .filter(found =>
            tasty.framework
              .isClassDerivedFromAny(found.definition.symbol, FrameworkMarker.appBases) &&
              !isConnected(found.definition.symbol)
          )
          .map(found =>
            report(
              InspectionCode.PublicPagesNotConnected,
              found.location,
              s"${AppDefinitions.refOf(found.definition.symbol)} does not use the app's public pages",
              "Add `override def publicPages: marcel.routes.PublicPages = AppPublicPages.all`."
            )
          )

      val declared = callsOf(FrameworkTypes.PublicPagesForms)
        .map(call => call.position -> call.literalElements)
      val hasPages = declared.exists((_, pages) => pages.forall(_.nonEmpty))
      val routeFindings =
        if table.isEmpty then Nil
        else
          declared.flatMap {
            case (_, Some(pages)) => tableFindings(pages)
            case (position, None) =>
              tasty.sources.spannedLocation(position).map(unreadable).toList
          }
      Diagnostic.inSiteOrder(routeFindings ++ (if hasPages then connectionFindings else Nil))
