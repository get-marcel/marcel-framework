package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.{AuthedPage, PublicPage}
import marcel.routes.*
import munit.FunSuite

/** `Routes[Page](...)` contract: compile-time totality (every Page case has exactly one route),
  * fromUrl/toUrl as inverses, entity hydration with `.onMissing` fallbacks, `.onUnmatched`
  * app-level fallback, and the per-render entity guard the shell uses for "deleted while viewing".
  */
class RoutesSpec extends FunSuite:

  case class Item(id: RefTo[Item], createdAt: Instant, updatedAt: Instant, name: String)
      extends Entity[Item] derives MarcelCodec, MarcelEntity

  enum Area derives EnumCodec:
    case billing, webhooks

  enum Filter derives EnumCodec:
    case Active, Archived

  enum Mark derives EnumCodec:
    case `...`, Star

  enum Page:
    case Home(n: Int)
    case About
    case ItemDetail(ref: RefTo[Item], model: String)
    case ItemHydrated(ref: RefTo[Item], name: String)
    case Board(filter: Filter, year: Int)
    case NotFound(path: String)

  final val routes = Routes[Page](
    Route.static[Page.Home]("/")(Page.Home(0)),
    Route.static[Page.About.type]("/about")(Page.About),
    Route[Page.ItemDetail]("/items" / arg[RefTo[Item]])(ref => Page.ItemDetail(ref, "init"))(_.ref),
    Route[Page.ItemHydrated]("/hydrated" / entity[Item])(item =>
      Page.ItemHydrated(item.id, item.name)
    )(
      _.ref
    ).onMissing(ref => Page.NotFound(s"gone:${ref.value}")),
    Route[Page.Board]("/board" / arg[Filter] / arg[Int])((f, y) => Page.Board(f, y))(board =>
      (board.filter, board.year)
    ),
    // the app's own not-found page is a page like any other: it needs a route too
    Route[Page.NotFound]("/404" / arg[String])(path => Page.NotFound(path))(_.path)
  )

  val itemRef: RefTo[Item] = RefTo[Item]("0196f3a2-aaaa-bbbb-cccc-000000000001")

  def dbWithItem: RawDb =
    Map(
      EntityName("item") -> Map(
        itemRef.toRef -> Map(
          "id" -> Json.fromString(itemRef.value),
          "createdAt" -> Json.fromLong(1L),
          "updatedAt" -> Json.fromLong(1L),
          "name" -> Json.fromString("Widget")
        )
      )
    )

  val emptyDb: RawDb = Map.empty

  test("static routes round-trip"):
    assertEquals(routes.toUrl(Page.Home(42)), "./")
    assertEquals(routes.toUrl(Page.About), "./about")
    assertEquals(routes.fromUrl("./", emptyDb), Right(Page.Home(0)))
    assertEquals(routes.fromUrl("about", emptyDb), Right(Page.About))
    assertEquals(routes.fromUrl("", emptyDb), Right(Page.Home(0)))

  test("a page URL matches by its path alone"):
    assertEquals(routes.fromUrl("/about", emptyDb), Right(Page.About))
    assertEquals(routes.fromUrl("about?session_id=cs_1#top", emptyDb), Right(Page.About))
    assertEquals(
      routes.fromUrl("board/Active/2026?from=stripe", emptyDb),
      Right(Page.Board(Filter.Active, 2026))
    )

  test("static singleton ownership distinguishes parameterless cases"):
    // Page.About and any other parameterless case share a runtime class; equality must pick the
    // right route for toUrl.
    assertEquals(routes.toUrl(Page.About), "./about")

  test("one-arg ref route round-trips"):
    val page = Page.ItemDetail(itemRef, "whatever-state")
    val url = routes.toUrl(page)
    assertEquals(url, s"./items/${itemRef.value}")
    assertEquals(routes.fromUrl(url, emptyDb), Right(Page.ItemDetail(itemRef, "init")))

  test("two-arg route with enum + primitive round-trips"):
    val page = Page.Board(Filter.Archived, 2026)
    val url = routes.toUrl(page)
    assertEquals(url, "./board/Archived/2026")
    assertEquals(routes.fromUrl(url, emptyDb), Right(page))

  test("malformed arg means the route does not match"):
    // year is not an Int -> no route matches -> Left (no onUnmatched declared)
    assertEquals(routes.fromUrl("board/Active/notayear", emptyDb), Left("/board/Active/notayear"))
    // unknown enum case
    assertEquals(routes.fromUrl("board/Nope/2026", emptyDb), Left("/board/Nope/2026"))

  test("unknown path is Left without onUnmatched, mapped with it"):
    assertEquals(routes.fromUrl("banana", emptyDb), Left("/banana"))
    val withFallback = routes.onUnmatched(path => Page.NotFound(path))
    assertEquals(withFallback.fromUrl("banana", emptyDb), Right(Page.NotFound("/banana")))

  test("onUnmatched receives the path decoded per segment while Left keeps the URL path"):
    val withFallback = routes.onUnmatched(path => Page.NotFound(path))
    assertEquals(routes.fromUrl("servi%C3%A7oz/a%2Fb", emptyDb), Left("/servi%C3%A7oz/a%2Fb"))
    assertEquals(
      withFallback.fromUrl("servi%C3%A7oz/a%2Fb/50%G1", emptyDb),
      Right(Page.NotFound("/serviçoz/a/b/50%G1"))
    )

  test("entity route hydrates the row into the builder"):
    val url = s"hydrated/${itemRef.value}"
    assertEquals(routes.fromUrl(url, dbWithItem), Right(Page.ItemHydrated(itemRef, "Widget")))

  test("entity route with unresolved ref lands on onMissing"):
    val url = s"hydrated/${itemRef.value}"
    assertEquals(routes.fromUrl(url, emptyDb), Right(Page.NotFound(s"gone:${itemRef.value}")))

  test("entityGuard: present entity passes, deleted entity yields the onMissing fallback"):
    val page = Page.ItemHydrated(itemRef, "Widget")
    assertEquals(routes.entityGuard(page, dbWithItem), None)
    assertEquals(
      routes.entityGuard(page, emptyDb),
      Some(Right(Page.NotFound(s"gone:${itemRef.value}")))
    )

  test("entityGuard ignores plain-arg routes"):
    assertEquals(routes.entityGuard(Page.ItemDetail(itemRef, "x"), emptyDb), None)

  test("fromUrl(toUrl(p)) == p for canonical pages (bijection)"):
    val canonical: List[Page] = List(
      Page.Home(0),
      Page.About,
      Page.ItemDetail(itemRef, "init"),
      Page.Board(Filter.Active, 1999)
    )
    canonical.foreach { p =>
      assertEquals(routes.fromUrl(routes.toUrl(p), dbWithItem), Right(p), routes.toUrl(p))
    }

  test("string args percent-encode round-trip"):
    enum SPage:
      case Search(q: String)
    val r = Routes[SPage](
      Route[SPage.Search]("/search" / arg[String])(q => SPage.Search(q))(_.q)
    )
    val page = SPage.Search("hello world & friends/é")
    val url = r.toUrl(page)
    assert(!url.drop(1).split('/').exists(_.contains(" ")), url)
    assertEquals(r.fromUrl(url, emptyDb), Right(page))

  test("dots-only string args survive the browser's dot-segment removal"):
    enum SearchPage:
      case Search(query: String)
    val searchRoutes = Routes[SearchPage](
      Route[SearchPage.Search]("/search" / arg[String])(SearchPage.Search(_))(_.query)
    )
    assertEquals(
      List(".", "..", "...").map(query => searchRoutes.toUrl(SearchPage.Search(query))),
      List("./search/...", "./search/....", "./search/.....")
    )
    List(".", "..", "...", "a.b").foreach { query =>
      assertEquals(
        searchRoutes.fromUrl(searchRoutes.toUrl(SearchPage.Search(query)), emptyDb),
        Right(SearchPage.Search(query))
      )
    }

  test("a string arg keeps a plus apart from a space"):
    enum SearchPage:
      case Search(query: String)
    val searchRoutes = Routes[SearchPage](
      Route[SearchPage.Search]("/search" / arg[String])(SearchPage.Search(_))(_.query)
    )
    assertEquals(searchRoutes.toUrl(SearchPage.Search("a+b c")), "./search/a%2Bb%20c")
    assertEquals(searchRoutes.fromUrl("search/a+b", emptyDb), Right(SearchPage.Search("a+b")))
    assertEquals(searchRoutes.fromUrl("search/a%20b", emptyDb), Right(SearchPage.Search("a b")))

  test("a literal matches its percent-encoded form, as a browser path carries it"):
    enum LocalizedPage:
      case Services
      case Faq
    val localizedRoutes = Routes[LocalizedPage](
      Route.static[LocalizedPage.Services.type]("/serviços")(LocalizedPage.Services),
      Route.static[LocalizedPage.Faq.type]("/help:faq")(LocalizedPage.Faq)
    )
    assertEquals(
      localizedRoutes.fromUrl("/servi%C3%A7os", emptyDb),
      Right(LocalizedPage.Services)
    )
    assertEquals(localizedRoutes.fromUrl("serviços", emptyDb), Right(LocalizedPage.Services))
    assertEquals(
      routes.fromUrl("board/Ar%63hived/2026", emptyDb),
      Right(Page.Board(Filter.Archived, 2026))
    )
    assertEquals(localizedRoutes.toUrl(LocalizedPage.Faq), "./help%3Afaq")
    assertEquals(localizedRoutes.fromUrl("help:faq", emptyDb), Right(LocalizedPage.Faq))

  test("a literal with path-significant characters renders a URL that reaches it"):
    enum HelpPage:
      case Faq
      case Spaced
      case Plus
    val helpRoutes = Routes[HelpPage](
      Route.static[HelpPage.Faq.type]("/help?faq")(HelpPage.Faq),
      Route.static[HelpPage.Spaced.type]("/a b")(HelpPage.Spaced),
      Route.static[HelpPage.Plus.type]("/a+b")(HelpPage.Plus)
    )
    assertEquals(
      List(HelpPage.Faq, HelpPage.Spaced, HelpPage.Plus).map(helpRoutes.toUrl),
      List("./help%3Ffaq", "./a%20b", "./a%2Bb")
    )
    assertEquals(helpRoutes.fromUrl("help%3Ffaq", emptyDb), Right(HelpPage.Faq))
    assertEquals(helpRoutes.fromUrl("a+b", emptyDb), Right(HelpPage.Plus))
    assertEquals(helpRoutes.fromUrl("a%20b", emptyDb), Right(HelpPage.Spaced))

  test("an enum arg round-trips a case name with path-significant characters"):
    enum Sign derives EnumCodec:
      case `A+B`, `A B`, `...`
    enum SignPage:
      case Show(sign: Sign)
    val signRoutes = Routes[SignPage](
      Route[SignPage.Show]("/sign" / arg[Sign])(SignPage.Show(_))(_.sign)
    )
    assertEquals(
      List(Sign.`A+B`, Sign.`A B`, Sign.`...`).map(sign => signRoutes.toUrl(SignPage.Show(sign))),
      List("./sign/A%2BB", "./sign/A%20B", "./sign/.....")
    )
    List(Sign.`A+B`, Sign.`A B`, Sign.`...`).foreach { sign =>
      assertEquals(
        signRoutes.fromUrl(signRoutes.toUrl(SignPage.Show(sign)), emptyDb),
        Right(SignPage.Show(sign))
      )
    }
    assertEquals(signRoutes.fromUrl("sign/A+B", emptyDb), Right(SignPage.Show(Sign.`A+B`)))

  test("a literal dot segment fails compilation"):
    val errors = compiletime.testing.typeCheckErrors(
      """enum P12:
  case Up
  case Here
marcel.routes.Routes[P12](
  marcel.routes.Route.static[P12.Up.type]("/docs/..")(P12.Up),
  marcel.routes.Route.static[P12.Here.type]("/./here")(P12.Here)
)"""
    )
    assertEquals(
      errors.map(_.message).filter(_.contains("browsers drop `.` and `..` path segments")).size,
      2,
      errors.map(_.message).mkString("\n")
    )

  test("the shell's root opens the root page ahead of onUnmatched"):
    val withFallback = inboxOnly.onUnmatched(_ => Tab.Archive(0))
    assertEquals(
      withFallback.matchUrlWithRoot("./", Tab.Inbox(7)).flatMap(_.resolve(emptyDb)),
      Right(Tab.Inbox(7))
    )
    assertEquals(
      withFallback.matchUrlWithRoot("", Tab.Inbox(7)).flatMap(_.resolve(emptyDb)),
      Right(Tab.Inbox(7))
    )
    assertEquals(
      withFallback.matchUrlWithRoot("x", Tab.Inbox(7)).flatMap(_.resolve(emptyDb)),
      Right(Tab.Archive(0))
    )
    assertEquals(withFallback.fromUrl("./", emptyDb), Right(Tab.Archive(0)))

  // ownsPage — "does any entry claim this value?", the guard behind toUrl/entityGuard

  test("ownsPage claims every case of a macro-validated table"):
    assert(routes.ownsPage(Page.Home(0)))
    assert(routes.ownsPage(Page.About))
    assert(routes.ownsPage(Page.ItemDetail(itemRef, "anything")))
    assert(routes.ownsPage(Page.ItemHydrated(itemRef, "Widget")))
    assert(routes.ownsPage(Page.Board(Filter.Active, 2026)))
    assert(routes.ownsPage(Page.NotFound("/x")))

  test("ownsPage ignores the non-URL model fields a page carries"):
    // A page's model changes on every update; ownership must stay stable across those changes.
    assertEquals(routes.ownsPage(Page.Home(0)), routes.ownsPage(Page.Home(999)))
    assertEquals(routes.ownsPage(Page.ItemDetail(itemRef, "init")), true)
    assertEquals(routes.ownsPage(Page.ItemDetail(itemRef, "edited")), true)

  test("ownsPage does not depend on the db: an unresolvable ref is still an owned page"):
    assert(routes.ownsPage(Page.ItemHydrated(RefTo[Item]("never-seeded"), "gone")))

  // A deliberately INCOMPLETE table: `Routes.unsafe` skips the macro's totality proof, which is
  // the only way to observe `ownsPage` answering false.
  enum Tab:
    case Inbox(unread: Int)
    case Archive(unread: Int)

  enum Screen:
    case Settings
    case Help

  val inboxOnly: Routes[Tab, Tuple] =
    Routes.unsafe[Tab](
      List(
        Routes.tableEntry(Route.static[Tab.Inbox]("/inbox")(Tab.Inbox(0)), requiresLogin = false)
      )
    )

  val settingsOnly: Routes[Screen, Tuple] =
    Routes.unsafe[Screen](
      List(
        Routes.tableEntry(
          Route.static[Screen.Settings.type]("/settings")(Screen.Settings),
          requiresLogin = false
        )
      )
    )

  test("ownsPage is false for a case no entry claims"):
    assert(inboxOnly.ownsPage(Tab.Inbox(3)))
    assertEquals(inboxOnly.ownsPage(Tab.Archive(3)), false)

  test("ownsPage separates two parameterless cases that share a runtime class"):
    assert(settingsOnly.ownsPage(Screen.Settings))
    assertEquals(settingsOnly.ownsPage(Screen.Help), false)

  test("toUrl falls back to the root exactly when ownsPage is false"):
    assertEquals(inboxOnly.toUrl(Tab.Inbox(1)), "./inbox")
    assertEquals(inboxOnly.toUrl(Tab.Archive(1)), "./")

  test("entityGuard stays silent for a page no entry claims"):
    assertEquals(inboxOnly.entityGuard(Tab.Archive(1), emptyDb), None)

  test("a Page case without a route fails compilation"):
    val errors = compiletime.testing.typeCheckErrors(
      """enum P2:
  case A(n: Int)
  case B(n: Int)
marcel.routes.Routes[P2](
  marcel.routes.Route.static[P2.A]("/a")(P2.A(0))
)"""
    )
    assert(errors.nonEmpty, "expected a compile error for the unrouted case")
    assert(
      errors.exists(e => e.message.contains("missing a route") && e.message.contains("B")),
      errors.map(_.message).mkString("\n")
    )

  test("a Page case routed twice fails compilation"):
    val errors = compiletime.testing.typeCheckErrors(
      """enum P3:
  case A(n: Int)
marcel.routes.Routes[P3](
  marcel.routes.Route.static[P3.A]("/a")(P3.A(0)),
  marcel.routes.Route.static[P3.A]("/also-a")(P3.A(1))
)"""
    )
    assert(errors.nonEmpty, "expected a compile error for the doubly-routed case")
    assert(errors.exists(_.message.contains("routed twice")), errors.map(_.message).mkString("\n"))

  test("urlFor renders a static route as its path below the base"):
    assertEquals(routes.urlFor[Page.Home].href, "./")
    assertEquals(routes.urlFor[Page.About.type].href, "./about")

  test("urlFor takes the URL params of one- and two-param routes"):
    assertEquals(routes.urlFor[Page.ItemDetail](itemRef).href, s"./items/${itemRef.value}")
    assertEquals(routes.urlFor[Page.Board](Filter.Archived, 2026).href, "./board/Archived/2026")

  test("a recognized destination builds the page through the route's builder"):
    assertEquals(
      routes
        .matchUrl(routes.urlFor[Page.ItemDetail](itemRef).destination.path)
        .flatMap(_.resolve(emptyDb)),
      Right(Page.ItemDetail(itemRef, "init"))
    )

  test("a recognized entity destination resolves against the supplied view"):
    val url = routes.urlFor[Page.ItemHydrated](itemRef)
    val destination = routes.matchUrl(url.destination.path).toOption.get
    assertEquals(destination.resolve(dbWithItem), Right(Page.ItemHydrated(itemRef, "Widget")))
    assertEquals(destination.resolve(emptyDb), Right(Page.NotFound(s"gone:${itemRef.value}")))

  enum GuardedPage:
    case Home extends GuardedPage, PublicPage
    case Profile extends GuardedPage, AuthedPage
    case ItemView(ref: RefTo[Item], year: Int, label: String) extends GuardedPage, AuthedPage

  final val guardedRoutes = Routes[GuardedPage](
    Route.static[GuardedPage.Home.type]("/")(GuardedPage.Home),
    Route.static[GuardedPage.Profile.type]("/profile")(GuardedPage.Profile),
    Route[GuardedPage.ItemView]("/private-items" / entity[Item] / arg[Int] / arg[String])(
      (item, year, label) => GuardedPage.ItemView(item.id, year, s"${item.name}:$label")
    )(page => (page.ref, page.year, page.label)).onMissing((_, _, _) => GuardedPage.Home)
  )

  test("a protected multi-argument destination retains its arguments for later resolution"):
    val destination =
      guardedRoutes.matchUrl(s"/private-items/${itemRef.value}/2026/details").toOption.get
    assertEquals(destination.requiresLogin, true)
    assertEquals(
      destination.resolve(dbWithItem),
      Right(GuardedPage.ItemView(itemRef, 2026, "Widget:details"))
    )
    assertEquals(destination.resolve(emptyDb), Right(GuardedPage.Home))

  test("recognition never evaluates the target builder or its missing-entity fallback"):
    val deferredRoutes = Routes[GuardedPage](
      Route.static[GuardedPage.Home.type]("/")(GuardedPage.Home),
      Route.static[GuardedPage.Profile.type]("/profile")(GuardedPage.Profile),
      Route[GuardedPage.ItemView]("/private-items" / entity[Item])(_ =>
        fail("the page builder must wait for resolution")
      )(_.ref).onMissing(_ => fail("the fallback must wait for resolution"))
    )
    assertEquals(
      deferredRoutes.matchUrl(s"/private-items/${itemRef.value}").map(_.requiresLogin),
      Right(true)
    )

  test("static targets and unmatched pages retain their own protection"):
    assertEquals(guardedRoutes.matchUrl("/").map(_.requiresLogin), Right(false))
    assertEquals(guardedRoutes.matchUrl("/profile").map(_.requiresLogin), Right(true))
    val withUnmatched = guardedRoutes.onUnmatched(_ => GuardedPage.Profile)
    assertEquals(withUnmatched.matchUrl("/unknown").map(_.requiresLogin), Right(true))
    assertEquals(withUnmatched.matchUrl("/profile").map(_.requiresLogin), Right(true))
    assertEquals(withUnmatched.matchUrl("/").map(_.requiresLogin), Right(false))
    assertEquals(
      withUnmatched.matchUrlWithRoot("/", GuardedPage.Profile).map(_.requiresLogin),
      Right(false)
    )

  test("an unrouted root carries the initial page's protection ahead of onUnmatched"):
    val withoutRoot = Routes
      .unsafe[GuardedPage](
        Seq(
          Routes.tableEntry(
            Route.static[GuardedPage.Home.type]("/home")(GuardedPage.Home),
            requiresLogin = false
          )
        )
      )
      .onUnmatched(_ => GuardedPage.Home)
    val root = withoutRoot.matchUrlWithRoot("/", GuardedPage.Profile).toOption.get
    assertEquals(root.requiresLogin, true)
    assertEquals(root.resolve(emptyDb), Right(GuardedPage.Profile))

  test("malformed arguments and unknown paths do not become protected destinations"):
    assertEquals(
      guardedRoutes.matchUrl(s"/private-items/${itemRef.value}/invalid/details"),
      Left(s"/private-items/${itemRef.value}/invalid/details")
    )
    assertEquals(guardedRoutes.matchUrl("/unknown"), Left("/unknown"))

  test("destinationOf the current page equals the link to it, whatever its model"):
    assertEquals(
      routes.destinationOf(Page.ItemDetail(itemRef, "edited")),
      Some(routes.urlFor[Page.ItemDetail](itemRef))
    )
    assertNotEquals(
      routes.destinationOf(Page.ItemDetail(RefTo[Item]("other"), "init")),
      Some(routes.urlFor[Page.ItemDetail](itemRef))
    )

  test("urlFor rejects a param of the wrong type"):
    val errors = compiletime.testing.typeCheckErrors(
      """routes.urlFor[Page.ItemDetail](RefTo[Filter]("x"))"""
    )
    assert(
      errors.exists(e =>
        e.message.contains("Found:") && e.message.contains("RefTo[") &&
          e.message.contains("Filter]") && e.message.contains("Required: marcel.core.RefTo[")
      ),
      errors.map(_.message).mkString("\n")
    )

  test("urlFor rejects a missing param and swapped params"):
    val missing = compiletime.testing.typeCheckErrors(
      """val url: InternalUrl = routes.urlFor[Page.Board](Filter.Active)"""
    )
    assert(missing.exists(_.message.contains("missing argument")), missing.map(_.message))
    val swapped = compiletime.testing.typeCheckErrors(
      """routes.urlFor[Page.Board](2026, Filter.Active)"""
    )
    assertEquals(
      swapped.map(_.message.linesIterator.map(_.trim).toList.last),
      List("Required: Int", "Required: RoutesSpec.this.Filter")
    )

  test("urlFor on a table whose type lost its entries says which value to call it on"):
    val errors = compiletime.testing.typeCheckErrors(
      """inboxOnly.urlFor[Tab.Inbox]"""
    )
    assert(
      errors.exists(_.message.contains("Call it on the table's own val")),
      errors.map(_.message).mkString("\n")
    )

  test("an entry that does not name its Page case fails compilation"):
    val errors = compiletime.testing.typeCheckErrors(
      """enum P4:
  case A(n: Int)
marcel.routes.Routes[P4](
  marcel.routes.Route.static("/a")(P4.A(0))
)"""
    )
    assert(
      errors.exists(_.message.contains("does not name its Page case")),
      errors.map(_.message).mkString("\n")
    )

  test("an unnamed entry's error shows how to name a case with and without fields"):
    val errors = compiletime.testing.typeCheckErrors(
      """enum P5:
  case About
  case Home(n: Int)
marcel.routes.Routes[P5](
  marcel.routes.Route.static("/about")(P5.About),
  marcel.routes.Route.static[P5.Home]("/")(P5.Home(0))
)"""
    )
    val message = errors.map(_.message).mkString("\n")
    assert(message.contains("Route.static[Page.X](path)(Page.X(...))"), message)
    assert(message.contains("Route.static[Page.X.type](path)(Page.X) for a case without"), message)
    assert(message.contains("Route[Page.X](pattern)(build)(extract)"), message)

  enum Deep:
    case Line(item: RefTo[Item], line: Int, note: String)
    case Triple(item: RefTo[Item], filter: Filter, year: Int)
    case Bare(item: RefTo[Item])
    case Lost(reason: String)

  final val deepRoutes = Routes[Deep](
    Route[Deep.Line]("/line" / entity[Item] / arg[Int])((item, line) =>
      Deep.Line(item.id, line, item.name)
    )(page => (page.item, page.line))
      .onMissing((item, line) => Deep.Lost(s"line:${item.value}:$line")),
    Route[Deep.Triple]("/triple" / entity[Item] / arg[Filter] / arg[Int])((item, filter, year) =>
      Deep.Triple(item.id, filter, year)
    )(page => (page.item, page.filter, page.year))
      .onMissing((item, _, _) => Deep.Lost(s"triple:${item.value}")),
    Route[Deep.Bare]("/bare" / entity[Item])(item => Deep.Bare(item.id))(_.item),
    Route[Deep.Lost]("/lost" / arg[String])(reason => Deep.Lost(reason))(_.reason)
  )

  test("a two-param entity route hydrates, and lands on its fallback when the row is gone"):
    val url = deepRoutes.urlFor[Deep.Line](itemRef, 3)
    assertEquals(url.href, s"./line/${itemRef.value}/3")
    assertEquals(deepRoutes.fromUrl(url.href, dbWithItem), Right(Deep.Line(itemRef, 3, "Widget")))
    assertEquals(
      deepRoutes.fromUrl(url.href, emptyDb),
      Right(Deep.Lost(s"line:${itemRef.value}:3"))
    )

  test("a three-param entity route hydrates, and lands on its fallback when the row is gone"):
    val url = deepRoutes.urlFor[Deep.Triple](itemRef, Filter.Active, 2026)
    assertEquals(url.href, s"./triple/${itemRef.value}/Active/2026")
    assertEquals(
      deepRoutes.fromUrl(url.href, dbWithItem),
      Right(Deep.Triple(itemRef, Filter.Active, 2026))
    )
    assertEquals(
      deepRoutes.fromUrl(url.href, emptyDb),
      Right(Deep.Lost(s"triple:${itemRef.value}"))
    )
    assertEquals(
      deepRoutes.entityGuard(Deep.Triple(itemRef, Filter.Active, 2026), emptyDb),
      Some(Right(Deep.Lost(s"triple:${itemRef.value}")))
    )

  test("an entity route without a fallback is not-found when its row is gone"):
    val url = deepRoutes.urlFor[Deep.Bare](itemRef)
    assertEquals(deepRoutes.fromUrl(url.href, emptyDb), Left(s"/bare/${itemRef.value}"))
    assertEquals(
      deepRoutes.entityGuard(Deep.Bare(itemRef), emptyDb),
      Some(Left(s"/bare/${itemRef.value}"))
    )

  test("a link built by another table is resolved by its URL"):
    val foreign = routes.urlFor[Page.ItemDetail](itemRef)
    assertEquals(deepRoutes.fromUrl(foreign.href, emptyDb), Left(s"/items/${itemRef.value}"))

  test("a path whose literal differs does not match a route of the same length"):
    assertEquals(routes.fromUrl("elsewhere/abc", emptyDb), Left("/elsewhere/abc"))

  test("pageCase names the Page case its links point to"):
    val link = routes.urlFor[Page.ItemDetail](itemRef)
    assertEquals(link.destination.pageCase, routes.pageCase[Page.ItemDetail])
    assertNotEquals(link.destination.pageCase, routes.pageCase[Page.Board])
    assertEquals(
      routes.urlFor[Page.About.type].destination.pageCase,
      routes.pageCase[Page.About.type]
    )
    assertNotEquals(routes.pageCase[Page.About.type], routes.pageCase[Page.Home])

  enum Section:
    case Overview
    case Detail(slug: String)

  private def rebuiltSectionRoutes = Routes[Section](
    Route.static[Section.Overview.type]("/")(Section.Overview),
    Route[Section.Detail]("/detail" / arg[String])(Section.Detail(_))(_.slug)
  )

  test("links and page cases from separate instances of one table are the same destination"):
    assertEquals(
      rebuiltSectionRoutes.destinationOf(Section.Detail("a")),
      Some(rebuiltSectionRoutes.urlFor[Section.Detail]("a"))
    )
    assertEquals(
      rebuiltSectionRoutes.destinationOf(Section.Overview),
      Some(rebuiltSectionRoutes.urlFor[Section.Overview.type])
    )
    assertEquals(
      rebuiltSectionRoutes.pageCase[Section.Detail],
      rebuiltSectionRoutes.pageCase[Section.Detail]
    )

  enum Shop:
    case NewOrder
    case Order(ref: RefTo[Item])
    case Numbered(number: Int)
    case FirstNumbered
    case Filtered(filter: Filter)
    case Year(year: Int)
    case Latest

  final val shopRoutes = Routes[Shop](
    Route.static[Shop.NewOrder.type]("/orders/new")(Shop.NewOrder),
    Route[Shop.Order]("/orders" / arg[RefTo[Item]])(Shop.Order(_))(_.ref),
    Route[Shop.Numbered]("/numbered" / arg[Int])(Shop.Numbered(_))(_.number),
    Route.static[Shop.FirstNumbered.type]("/numbered/first")(Shop.FirstNumbered),
    Route[Shop.Filtered]("/filtered" / arg[Filter])(Shop.Filtered(_))(_.filter),
    Route[Shop.Year]("/filtered" / arg[Int])(Shop.Year(_))(_.year),
    Route.static[Shop.Latest.type]("/filtered/latest")(Shop.Latest)
  )

  test("a literal route listed before an overlapping one opens its own links"):
    assertEquals(
      shopRoutes.fromUrl(shopRoutes.urlFor[Shop.NewOrder.type].href, emptyDb),
      Right(Shop.NewOrder)
    )
    assertEquals(
      shopRoutes.fromUrl(shopRoutes.urlFor[Shop.Order](itemRef).href, emptyDb),
      Right(Shop.Order(itemRef))
    )

  test("a literal its earlier param route cannot parse opens its own links"):
    assertEquals(
      shopRoutes.fromUrl(shopRoutes.urlFor[Shop.FirstNumbered.type].href, emptyDb),
      Right(Shop.FirstNumbered)
    )
    assertEquals(
      shopRoutes.fromUrl(shopRoutes.urlFor[Shop.Latest.type].href, emptyDb),
      Right(Shop.Latest)
    )

  test("a param route whose values cannot parse as the earlier enum param opens its own links"):
    assertEquals(
      shopRoutes.fromUrl(shopRoutes.urlFor[Shop.Year](2026).href, emptyDb),
      Right(Shop.Year(2026))
    )

  test("a route whose URLs an earlier route can take fails compilation"):
    val literalAfterParam = compiletime.testing.typeCheckErrors(
      """enum P5:
  case Detail(ref: RefTo[Item])
  case Create
marcel.routes.Routes[P5](
  marcel.routes.Route[P5.Detail]("/orders" / arg[RefTo[Item]])(P5.Detail(_))(_.ref),
  marcel.routes.Route.static[P5.Create.type]("/orders/new")(P5.Create)
)"""
    )
    assertEquals(
      literalAfterParam.map(_.message),
      List(
        "Routes[P5]: URLs of this route (/orders/new) can open the earlier route " +
          "/orders/:param instead. List the route with the literal segment first, or tell " +
          "the two paths apart by a literal."
      )
    )
    val paramAfterParam = compiletime.testing.typeCheckErrors(
      """enum P6:
  case ByNumber(number: Int)
  case BySlug(slug: String)
marcel.routes.Routes[P6](
  marcel.routes.Route[P6.ByNumber]("/items" / arg[Int])(P6.ByNumber(_))(_.number),
  marcel.routes.Route[P6.BySlug]("/items" / arg[String])(P6.BySlug(_))(_.slug)
)"""
    )
    assert(
      paramAfterParam.exists(_.message.contains("(/items/:param) can open the earlier route")),
      paramAfterParam.map(_.message).mkString("\n")
    )
    val enumCaseAfterEnum = compiletime.testing.typeCheckErrors(
      """enum P7:
  case ByFilter(filter: Filter)
  case Active
marcel.routes.Routes[P7](
  marcel.routes.Route[P7.ByFilter]("/board" / arg[Filter])(P7.ByFilter(_))(_.filter),
  marcel.routes.Route.static[P7.Active.type]("/board/Active")(P7.Active)
)"""
    )
    assert(
      enumCaseAfterEnum.exists(_.message.contains("(/board/Active) can open the earlier route")),
      enumCaseAfterEnum.map(_.message).mkString("\n")
    )

  test("an enum param and a literal compare by the segment their URLs spell"):
    val sameSegment = compiletime.testing.typeCheckErrors(
      """enum P13:
  case ByMark(mark: Mark)
  case Ellipsis
marcel.routes.Routes[P13](
  marcel.routes.Route[P13.ByMark]("/sign" / arg[Mark])(P13.ByMark(_))(_.mark),
  marcel.routes.Route.static[P13.Ellipsis.type]("/sign/.....")(P13.Ellipsis)
)"""
    )
    assertEquals(
      sameSegment.map(_.message),
      List(
        "Routes[P13]: URLs of this route (/sign/.....) can open the earlier route " +
          "/sign/:param instead. List the route with the literal segment first, or tell " +
          "the two paths apart by a literal."
      )
    )
    val caseNameOnly = compiletime.testing.typeCheckErrors(
      """enum P14:
  case ByMark(mark: Mark)
  case Ellipsis
marcel.routes.Routes[P14](
  marcel.routes.Route[P14.ByMark]("/sign" / arg[Mark])(P14.ByMark(_))(_.mark),
  marcel.routes.Route.static[P14.Ellipsis.type]("/sign/...")(P14.Ellipsis)
)"""
    )
    assertEquals(caseNameOnly.map(_.message), Nil)

  test("a route that starts with a namespace the app server owns fails compilation"):
    val literal = compiletime.testing.typeCheckErrors(
      """enum P8:
  case Logo
marcel.routes.Routes[P8](
  marcel.routes.Route.static[P8.Logo.type]("/assets/logos/big")(P8.Logo)
)"""
    )
    assertEquals(
      literal.map(_.message),
      List(
        "Routes[P8]: URLs of this route (/assets/logos/big) can start with /assets, which the " +
          "app server owns. A route cannot start with /__marcel, /auth, /webhooks, /assets."
      )
    )
    val enumCase = compiletime.testing.typeCheckErrors(
      """enum P9:
  case Section(area: Area)
marcel.routes.Routes[P9](
  marcel.routes.Route[P9.Section]("/" / arg[Area])(P9.Section(_))(_.area)
)"""
    )
    assert(
      enumCase.exists(_.message.contains("(/:param) can start with /webhooks,")),
      enumCase.map(_.message).mkString("\n")
    )

  private def pathNotReadable(pageName: String): List[String] = List(
    s"Routes[$pageName]: write this route inside Routes(...), with its path as a " +
      "`transparent inline def` of shared/AppPaths.scala or as string literals and arg[...] " +
      "holes in place, so the compiler can check it against the paths the app server owns."
  )

  object SharedPaths:
    transparent inline def newOrder = "/orders/new"
    transparent inline def order = "/orders" / arg[RefTo[Item]]
    inline def plainOrder = "/orders" / arg[RefTo[Item]]

  test("a table built from shared addresses opens its own links"):
    enum Order:
      case Create
      case Detail(ref: RefTo[Item])
    val orderRoutes = Routes[Order](
      Route.static[Order.Create.type](SharedPaths.newOrder)(Order.Create),
      Route[Order.Detail](SharedPaths.order)(Order.Detail(_))(_.ref)
    )
    assertEquals(
      List(Order.Create, Order.Detail(itemRef)).map(orderRoutes.toUrl),
      List("./orders/new", s"./orders/${itemRef.value}")
    )
    assertEquals(orderRoutes.fromUrl("orders/new", emptyDb), Right(Order.Create))

  test("shared addresses keep the table's compile checks"):
    val overlap = compiletime.testing.typeCheckErrors(
      """enum P19:
  case Detail(ref: RefTo[Item])
  case Create
marcel.routes.Routes[P19](
  marcel.routes.Route[P19.Detail](SharedPaths.order)(P19.Detail(_))(_.ref),
  marcel.routes.Route.static[P19.Create.type](SharedPaths.newOrder)(P19.Create)
)"""
    )
    assertEquals(
      overlap.map(_.message),
      List(
        "Routes[P19]: URLs of this route (/orders/new) can open the earlier route " +
          "/orders/:param instead. List the route with the literal segment first, or tell " +
          "the two paths apart by a literal."
      )
    )
    val plainInline = compiletime.testing.typeCheckErrors(
      """enum P20:
  case Detail(ref: RefTo[Item])
marcel.routes.Routes[P20](
  marcel.routes.Route[P20.Detail](SharedPaths.plainOrder)(P20.Detail(_))(_.ref)
)"""
    )
    assertEquals(plainInline.map(_.message), pathNotReadable("P20"))

  test("a route whose path the compiler cannot read fails compilation"):
    val stringVal = compiletime.testing.typeCheckErrors(
      """enum P11:
  case Login
val loginPath = "/auth/login"
marcel.routes.Routes[P11](
  marcel.routes.Route.static[P11.Login.type](loginPath)(P11.Login)
)"""
    )
    val patternVal = compiletime.testing.typeCheckErrors(
      """enum P15:
  case Profile(name: String)
val profilePath = "/auth" / arg[String]
marcel.routes.Routes[P15](
  marcel.routes.Route[P15.Profile](profilePath)(P15.Profile(_))(_.name)
)"""
    )
    val stringCall = compiletime.testing.typeCheckErrors(
      """enum P16:
  case Login
def loginPath(): String = "/auth/login"
marcel.routes.Routes[P16](
  marcel.routes.Route.static[P16.Login.type](loginPath())(P16.Login)
)"""
    )
    assertEquals(stringVal.map(_.message), pathNotReadable("P11"))
    assertEquals(patternVal.map(_.message), pathNotReadable("P15"))
    assertEquals(stringCall.map(_.message), pathNotReadable("P16"))

  test("a route whose path is a named argument is checked like a positional one"):
    val named = compiletime.testing.typeCheckErrors(
      """enum P17:
  case Home
  case Hook(name: String)
marcel.routes.Routes[P17](
  marcel.routes.Route.static[P17.Home.type](path = "/")(P17.Home),
  marcel.routes.Route[P17.Hook](pattern = "/webhooks" / arg[String])(P17.Hook(_))(_.name)
)"""
    )
    assertEquals(
      named.map(_.message),
      List(
        "Routes[P17]: URLs of this route (/webhooks/:param) can start with /webhooks, which " +
          "the app server owns. A route cannot start with /__marcel, /auth, /webhooks, /assets."
      )
    )
    val computed = compiletime.testing.typeCheckErrors(
      """enum P18:
  case Login
val loginPath = "/auth/login"
marcel.routes.Routes[P18](
  marcel.routes.Route.static[P18.Login.type](path = loginPath)(P18.Login)
)"""
    )
    assertEquals(computed.map(_.message), pathNotReadable("P18"))

  test("a route that starts with a parameter, or names a namespace later, compiles"):
    val accepted = compiletime.testing.typeCheckErrors(
      """enum P10:
  case Admin
  case Article(slug: String)
  case Edit(id: Int)
marcel.routes.Routes[P10](
  marcel.routes.Route.static[P10.Admin.type]("/admin/auth")(P10.Admin),
  marcel.routes.Route[P10.Edit]("/" / arg[Int] / "edit")(P10.Edit(_))(_.id),
  marcel.routes.Route[P10.Article]("/" / arg[String])(P10.Article(_))(_.slug)
)"""
    )
    assertEquals(accepted, Nil)

  test("isServerPath names every path that starts with a namespace the app server owns"):
    assertEquals(
      List(
        "auth/login",
        "/assets/terms.pdf",
        "__marcel/files/content/a/b.png",
        "webhooks/stripe",
        "auth",
        "%5F_marcel/db",
        "%61uth/login",
        "admin/stats",
        "/",
        "authors/ada",
        "%G1/login"
      ).map(Routes.isServerPath),
      List(true, true, true, true, true, true, true, false, false, false, false)
    )
