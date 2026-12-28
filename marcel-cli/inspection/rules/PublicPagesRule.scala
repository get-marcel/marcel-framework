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

  case StaticHidesRoute(address: String)
      extends PublicPagesProblem(
        InspectionCode.StaticPageMismatch,
        s"the static page $address has the address of a route, which nobody could open",
        "Give the route another address in js/AppRoutes.scala, or use DescribedPage(...) to keep " +
          "it as a page of the app."
      )

  case StaticWithoutView(address: String)
      extends PublicPagesProblem(
        InspectionCode.StaticPageMismatch,
        s"the static page $address has no view",
        s"Add StaticView($address)(...) to AppStaticViews.all in js/AppStaticViews.scala."
      )

  case NoStaticPage(address: String)
      extends PublicPagesProblem(
        InspectionCode.StaticPageMismatch,
        s"no static page has the address $address",
        "Use the address of a StaticPage(...) of shared/AppPublicPages.scala. A page of the app " +
          "takes AppRoutes.table.urlFor."
      )

  case UnreadableAddress(form: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPagesUnreadable,
        s"the address of this $form is not written in place, so it cannot be compared with the " +
          "static pages",
        s"Pass an address of shared/AppPaths.scala straight to $form(...)."
      )

  case NotInPlace
      extends PublicPagesProblem(
        InspectionCode.PublicPagesUnreadable,
        "a public page is not written in place, so it cannot be compared with the route table",
        "Write each DescribedPage(...), StaticPage(...) and UndescribedPage(...) inside PublicPages(...), with an " +
          "address of shared/AppPaths.scala."
      )

  case NotConnected(entryPoint: String)
      extends PublicPagesProblem(
        InspectionCode.PublicPagesNotConnected,
        s"$entryPoint does not use the app's public pages",
        "Add `override def publicPages: marcel.routes.PublicPages = AppPublicPages.all`."
      )

/** Holds `PublicPages(...)` to the route table, the static views, the links to static pages and the
  * entry points.
  */
object PublicPagesRule:
  private enum EntryKind derives CanEqual:
    case Described, Static, Undescribed

  private val EntryForms = List(
    FrameworkTypes.DescribedPageForms -> EntryKind.Described,
    FrameworkTypes.StaticPageForms -> EntryKind.Static,
    FrameworkTypes.UndescribedPageForms -> EntryKind.Undescribed
  )

  private[cli] final class Collector(sources: WorkspaceSources, platform: Platform)
      extends TastyPass[List[Diagnostic]](sources, Nil):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): List[Diagnostic] =
      import quotes.reflect.*

      final case class TableRoute(address: List[PatternSegment], requiresLogin: Boolean)
      final case class PageEntry(address: List[PatternSegment], kind: EntryKind)
      final case class StaticUse(
          form: String,
          address: Option[List[PatternSegment]],
          position: Position
      )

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
          kind <- EntryForms.collectFirst { case (forms, kind) if call.isOneOf(forms) => kind }
          address <- call.arguments.headOption.flatMap(RoutePatterns.segmentsOf)
        yield PageEntry(address, kind)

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
          case ownRoute if entry.kind == EntryKind.Static =>
            ownRoute.map(_ => PublicPagesProblem.StaticHidesRoute(address))
          case None => Some(PublicPagesProblem.WithoutRoute(address))
          case Some(_) if entry.kind == EntryKind.Undescribed => None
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

      def usesOf(form: String, names: Set[String]): List[StaticUse] =
        callsOf(names).map(call =>
          StaticUse(
            form,
            call.arguments.headOption.flatMap(RoutePatterns.segmentsOf),
            call.position
          )
        )

      lazy val views = usesOf("StaticView", FrameworkTypes.StaticViewForms)

      def viewProblem(entry: PageEntry): Option[PublicPagesProblem] =
        val isViewMissing = entry.kind == EntryKind.Static &&
          views.forall(_.address.exists(!RoutePatterns.isSameAddress(_, entry.address)))
        Option.when(isViewMissing)(
          PublicPagesProblem.StaticWithoutView(RoutePatterns.show(entry.address))
        )

      def staticUseFindings(staticPages: List[List[PatternSegment]]): List[Diagnostic] =
        def problemOf(use: StaticUse): Option[PublicPagesProblem] = use.address match
          case None => Some(PublicPagesProblem.UnreadableAddress(use.form))
          case Some(address) =>
            Option.unless(staticPages.exists(RoutePatterns.isSameAddress(_, address)))(
              PublicPagesProblem.NoStaticPage(RoutePatterns.show(address))
            )
        for
          use <- views ++ usesOf("StaticUrl", FrameworkTypes.StaticUrlForms)
          problem <- problemOf(use)
          site <- tasty.sources.spannedLocation(use.position)
        yield report(problem, site)

      def tableFindings(pages: List[Term], table: List[TableRoute]): List[Diagnostic] =
        val entries = pages.map(entryOf)
        pages.zip(entries).zipWithIndex.flatMap { case ((page, entry), index) =>
          val earlierEntries = entries.take(index).flatten
          val problem = entry match
            case None => Some(PublicPagesProblem.NotInPlace)
            case Some(readable) =>
              orderProblem(readable, earlierEntries)
                .orElse(routeProblem(readable, earlierEntries, table))
                .orElse(viewProblem(readable))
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
          val staticPages = declared
            .flatMap((_, pages) => pages.toList.flatten)
            .flatMap(entryOf)
            .filter(_.kind == EntryKind.Static)
            .map(_.address)
          staticUseFindings(staticPages) ++ declared.flatMap {
            case (_, Some(pages)) => tableFindings(pages, table)
            case (position, None) =>
              tasty.sources
                .spannedLocation(position)
                .map(report(PublicPagesProblem.NotInPlace, _))
                .toList
          }
      Diagnostic.inSiteOrder(routeFindings ++ (if hasPages then connectionFindings else Nil))
