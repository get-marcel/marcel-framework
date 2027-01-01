# Pages, links and URLs

Part of the `frontend-tyrian` skill. `page-access.md`, beside this file, has the page
model and the auth tiers.

## Navigation links

### App pages

Every link to a page of this app comes from the route table. The table is
`AppRoutes.table` in `js/AppRoutes.scala` (a `val` without a type annotation),
and each entry names its case (`Route[Page.OrderDetail](...)`). `App.routes`
only hands it to the shell; call `urlFor` on `AppRoutes.table`.

- Write each address in `shared/AppPaths.scala` as a `transparent inline def`,
  such as `transparent inline def orderDetail = "/orders" / arg[RefTo[Order]]`,
  and pass it to the route (`Route[Page.OrderDetail](AppPaths.orderDetail)`).
  The compiler checks the table through it; a `val` or a plain `inline def`
  does not compile there. Public pages use the same address (Public pages:
  title, link preview and search).
- An entry is `Route.static[Page.Orders](AppPaths.orders)(page)` or
  `Route[Page.OrderDetail](address)(build)(extract)`, where `extract`
  (`_.orderId`) reads the URL params back from the case. A case without
  fields is named by its singleton type:
  `Route.static[Page.About.type](AppPaths.about)(Page.About)`, and likewise
  `urlFor[Page.About.type]` and `pageCase[Page.About.type]`.
- A URL opens the first route it matches, so list a literal route before a
  parameterized one that could match it (`/orders/new` before
  `/orders/:id`). A table where an earlier route can take a later route's
  URLs does not compile. Two routes that differ only in a parameter
  (`/items/:number`, `/items/:slug`) need a literal to tell them apart
  (`/items/by-slug/:slug`).
- A route cannot start with a word the app server owns; the compile error
  names the word. Start the route with another word (`/equipment/:id`, not
  `/assets/:id`). A route may start with a parameter (`/:slug`), but a URL
  whose first segment is one of those words always goes to the app server, so
  a `/:slug` page with that slug cannot open.
- `AppRoutes.table.urlFor[Page.Orders]` is the link to a static route;
  `urlFor[Page.OrderDetail](orderId)` takes the route's URL params, checked by
  the compiler.
- `Link(url)(...)` renders it. `cls` sets the class and `attrs` adds other
  attributes; an `href` in `attrs` is ignored.
- Menus go in `viewApp`. It receives the page views' `db`, `viewer` and
  `authContext`, so an entry may depend on who is signed in (manager-only
  entries, Sign in or Sign out), and `currentUrl: Option[InternalUrl]`, the
  page being shown (`None` on the framework 404). `NavLink(url, currentUrl)(...)`
  marks the entry `aria-current="page"` (plus `activeCls`) on exactly that page;
  `alsoActiveOn = List(AppRoutes.table.pageCase[Page.OrderDetail])` keeps it
  lit on related pages.
- `PageEffect.Navigate(AppRoutes.table.urlFor[Page.OrderDetail](orderId))`
  opens a page from `update`, exactly as opening its URL does: the route's
  builder runs, and an `entity[...]` row that is gone lands on `.onMissing`.
- Every other target is a typed value too. `Link(target)(...)` renders it and
  the browser follows it itself (honouring `target` and modifier keys);
  `PageEffect.Navigate(target)` loads it in this tab from `update`, such as a
  checkout URL a command returned:

  | Target | Value | From `update` |
  |---|---|---|
  | Another site | `UrlString("https://wa.me/5511999999999")`; the literal is checked at compile time, parse a runtime value once with `UrlString.parse` | `PageEffect.Navigate` |
  | Email, phone | `customer.email` (`mailto:`), `customer.phone` (`tel:`), from `Email` and `PhoneNumber` fields | link only |
  | Static page | `StaticUrl(AppPaths.landing)` (see Static pages) | `PageEffect.Navigate` |
  | Framework page | `NativePage.Login`, `NativePage.Register`, `NativePage.People` (see Framework pages) | `PageEffect.Navigate` |
  | Stored file | `receipt.file`, a `StoredFileRef` entity field; `file.url` is an `img` `src` | `PageEffect.Navigate` |
  | File the page builds | `DownloadFile(fileName, DownloadContent.Text(csv, TextMediaType.Csv))`, or `DownloadContent.Bytes(bytes, BinaryMediaType.Pdf)` | link only |

  Browsers block a new tab opened outside a click, so to open one for a URL
  `update` received, put it in the model and render
  `Link(checkoutUrl, attrs = List(target := "_blank"))(...)`.
- A string URL in page code, or in a public member of a data type a hatch file
  declares, fails `marcel app verify` with `FRONTEND_STRING_URL`: `href := ...`,
  `attribute("href", ...)`, `Nav.pushUrl(...)` and `Nav.loadUrl(...)`. A
  string bypasses the route table, so a renamed route breaks it silently.

<!-- compile-check-js -->
```scala
import marcel.entity.*
import marcel.values.*
import marcel.page.*
import tyrian.Html.*

object CustomerLinks:
  def view[M](
      customerEmail: Email,
      customerPhone: PhoneNumber,
      receipt: StoredFileRef,
      ordersCsv: String
  ): Html[M] =
    div(
      Link(customerEmail)(text("Email")),
      Link(customerPhone)(text("Call")),
      Link(receipt, attrs = List(target := "_blank"))(text("Receipt")),
      Link(
        DownloadFile(
          NonEmptyString.unsafe("orders.csv"),
          DownloadContent.Text(ordersCsv, TextMediaType.Csv)
        )
      )(text("Export CSV"))
    )
```

<!-- compile-check-js -->
```scala
import marcel.entity.*
import marcel.policy.*
import marcel.routes.*
import marcel.values.*
import marcel.page.*
import tyrian.Html.*

object ShopPages:
  enum Page[+M]:
    case Orders(model: Unit) extends Page[Unit], PublicPage
    case OrderDetail(orderId: String, model: Unit) extends Page[Unit], PublicPage
    case Account(model: Unit) extends Page[Unit], AuthedPage

// An app writes these in shared/AppPaths.scala.
object ShopPaths:
  transparent inline def orders = "/orders"
  transparent inline def orderDetail = "/orders" / arg[String]
  transparent inline def account = "/account"

object ShopRoutes:
  import ShopPages.Page

  val table = Routes[Page[Any]](
    Route.static[Page.Orders](ShopPaths.orders)(Page.Orders(())),
    Route[Page.OrderDetail](ShopPaths.orderDetail)(orderId =>
      Page.OrderDetail(orderId, ())
    )(_.orderId),
    Route.static[Page.Account](ShopPaths.account)(Page.Account(()))
  )

object ShopMenu:
  import ShopPages.Page

  // Called from `viewApp` with its `viewer` and `currentUrl`.
  def view[M](viewer: Viewer, currentUrl: Option[InternalUrl]): Html[M] =
    val accountEntry = viewer match
      case Viewer.LoggedIn(_) =>
        List(NavLink(ShopRoutes.table.urlFor[Page.Account], currentUrl)(text("Account")))
      case Viewer.Anonymous => List(Link(NativePage.Login)(text("Sign in")))
    nav(
      (List(
        NavLink(
          ShopRoutes.table.urlFor[Page.Orders],
          currentUrl,
          activeCls = "text-primary",
          alsoActiveOn = List(ShopRoutes.table.pageCase[Page.OrderDetail])
        )(text("Orders")),
        Link(UrlString("https://wa.me/5511999999999"))(text("WhatsApp"))
      ) ++ accountEntry)*
    )

object OrdersPage:
  import ShopPages.Page

  enum Msg:
    case Reopened(orderId: String)
    case CheckoutStarted(checkoutUrl: UrlString)
    case ReportReady(report: StoredFileRef)

  def view(orderIds: List[String]): Html[Msg] =
    ul(
      orderIds.map(orderId =>
        li(Link(ShopRoutes.table.urlFor[Page.OrderDetail](orderId))(text(orderId)))
      )
    )

  def update(msg: Msg): PageEffect[Msg, Schema, AuthContext] = msg match
    case Msg.Reopened(orderId) =>
      PageEffect.Navigate(ShopRoutes.table.urlFor[Page.OrderDetail](orderId))
    case Msg.CheckoutStarted(checkoutUrl) => PageEffect.Navigate(checkoutUrl)
    case Msg.ReportReady(report) => PageEffect.Navigate(report)
```

Unknown URLs land on the framework 404 (or the page from the table's
`.onUnmatched`).

### Public pages: title, link preview and search

`shared/AppPublicPages.scala` lists the pages meant for people outside the
app, each with its title, description and optional image. From that one
declaration the server fills in the HTML a search engine or a link preview
reads, serves `sitemap.xml` and `robots.txt`, and the browser tab follows the
page's title. An app with no public pages leaves the list empty.

Both entry points use the declaration through
`override def publicPages: marcel.routes.PublicPages = AppPublicPages.all`. A
new app already has this line in the `AppMain` object of `jvm/AppMain.scala`
and in the `App` object of `js/App.scala`; an older app adds it to both.

<!-- compile-check -->
```scala
import java.time.Instant
import marcel.entity.*
import marcel.routes.*

case class Recipe(
    id: RefTo[Recipe],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    summary: String,
    photo: Option[StoredFileRef]
) extends Entity[Recipe] derives MarcelCodec, MarcelEntity
object Recipe extends MarcelEntityCompanion[Recipe]

object RecipePaths:
  transparent inline def home = "/"
  transparent inline def newRecipe = "/recipes/new"
  transparent inline def recipe = "/recipes" / arg[RefTo[Recipe]]

object RecipePublicPages:
  val all: PublicPages = PublicPages(
    DescribedPage(RecipePaths.home)(
      PageInfo(
        title = "Family recipes",
        description = "Recipes tested at home.",
        image = Some(PageImage.Asset("share.png"))
      )
    ),
    UndescribedPage(RecipePaths.newRecipe),
    DescribedPage(RecipePaths.recipe)(recipe =>
      PageInfo(
        title = recipe.name,
        description = recipe.summary,
        image = recipe.photo.map(PageImage.Stored(_))
      )
    )
  )
```

- The function receives the row for `arg[RefTo[E]]` and for `entity[E]`, and
  the value itself for any other param. It is pure and sees nothing else, so
  put what the title needs on that entity.
- A URL belongs to the first address in the list that fits it, as in the route
  table. `/recipes/new` also fits `/recipes/:id`, so it is listed first, here
  with `UndescribedPage(address)`: that page keeps the title of
  `web/index.html`.
- `marcel app verify` compares the list with `AppRoutes.table`.
  `PUBLIC_PAGE_ROUTE_MISMATCH` names an address without a route, a page that
  requires login, an address listed twice or after one that takes its URLs, or
  a route whose URLs a described address would take.
  `PUBLIC_PAGES_UNREADABLE` means an entry is not written in place inside
  `PublicPages(...)`, and `PUBLIC_PAGES_NOT_CONNECTED` that `AppMain` or `App`
  lacks the line above.
- The app's own sentences come from `Copy`: `title = Message(Copy.homeTitle)`.
- The server reads the row as an anonymous visitor. A row the read policy
  hides from that visitor gives no title, stays out of the sitemap and tells
  search engines to skip the URL, so a page meant for the public needs a read
  rule that lets anyone see its rows.
- Whether a page opens without signing in is still its `PublicPage` or
  `AuthedPage` tier. List only `PublicPage` cases here.
- The published app also sends the content of a described page as HTML, drawn by
  the same view with the rows an anonymous visitor may read, and the browser
  then takes that page over. The live queries the view reads (`watch`) are
  answered first, as for an anonymous visitor, and so are queries that depend on
  their results, for up to three rounds. A page with a query that refuses that
  visitor is drawn by the browser instead. So is one that needs more rounds, or
  whose view or query throws, which the app log names. So keep `js.*` and
  `dom.*` calls out of views and of `App`'s initial values, in ports and widgets.
- The sitemap lists fixed pages and pages whose only param is a `RefTo` or an
  `entity`. Other pages get their title and preview but are not listed.
- Crawlers read `robots.txt` only at the root of a domain. An app served under
  a longer path needs its `sitemap.xml` submitted to the search engine by hand.
- `web/index.html` keeps the app's own title, description and image. Pages
  outside the list show them.
- An image is `PageImage.Asset("share.png")` for `web/assets/share.png`,
  `PageImage.Stored(ref)` for an uploaded file anyone may read, or
  `PageImage.External(url)`.

### Static pages: landing page, pricing, terms

A page that shows the same thing to everyone and needs nothing from the app is a
`StaticPage`. The build writes its HTML once, it opens without the app's
JavaScript, and a CDN in front of the app can answer it. Use `DescribedPage`
instead when the page shows app data, a form or who is signed in.

List it in `shared/AppPublicPages.scala`, and leave it out of `AppRoutes.table`
and of the `Page` enum:

<!-- compile-check -->
```scala
import marcel.routes.*

object SchoolPaths:
  transparent inline def landing = "/"
  transparent inline def exercises = "/exercises"

object SchoolPublicPages:
  val all: PublicPages = PublicPages(
    StaticPage(SchoolPaths.landing)(
      PageInfo("Learn grammar", "Exercises for your entrance exam.")
    )
  )
```

Give it a view in `js/AppStaticViews.scala`. That object must have this name, and
no other file of the app may name it:

<!-- compile-check-js -->
```scala
import marcel.page.*
import marcel.routes.*
import tyrian.Html
import tyrian.Html.*

object LandingPage:
  def view: Html[Nothing] =
    main(_class := "mx-auto max-w-2xl px-6 py-16")(
      h1(_class := "text-display")("Learn grammar"),
      p(id := "example")("I only said that I loved you."),
      Link(to = NativePage.Login)(text("Sign in"))
    )

object AppStaticViews extends StaticViews:
  def all: List[StaticView] = List(
    StaticView("/", scripts = List("landing.js"), styles = List("landing.css"))(LandingPage.view)
  )
```

- The view is `Html[Nothing]`: it has no `db`, `viewer` or messages, so
  `onClick(...)` does not compile there. Text may come from `Copy`.
- `scripts` and `styles` are files under `web/assets/`, by their path there. A
  script loads as a module after the content is on the page. Put small
  interactions in it. The page also gets `app.css`, but not `app.js` or
  `web/boot.js`. Other `<script>` tags of `web/index.html` stay.
- Point `src` and `href` at files as `assets/photo.jpg`. The build adds a hash
  of the content to each one, and stops when the file does not exist.
- Link to it with `Link(to = StaticUrl(AppPaths.landing))(...)`, from the app or
  from another static page. A static page links to the app with
  `AppRoutes.table.urlFor`, as any page.
- When `/` is static, give the app's `initialPage` another address, such as
  `/exercises`. People who sign in go there.
- `STATIC_PAGE_MISMATCH` from `marcel app verify` names a static page without a
  view, one that shares its address with a route, or a view or `StaticUrl`
  without a static page.
  `PUBLIC_PAGES_UNREADABLE` names a `StaticView` or `StaticUrl` whose address
  is computed: write one of `shared/AppPaths.scala` in place.
- In the AppContract a static page is a `navigation` with the page's address as
  its `route`, `public` access, and no `shows`, `triggers` or `uses`.
- In `marcel dev`, a save that changes the page's code takes a few seconds more
  to appear on a static page, which reloads by itself.

### Framework pages

The framework serves sign-in, sign-up and People itself. Link to them with
`Link(NativePage.Login)`, `Link(NativePage.Register)` or
`Link(NativePage.People)`, such as a "Sign in" link on a public page. To open
one from `update`, return `PageEffect.Navigate(NativePage.People)`:

<!-- compile-check-js -->
```scala
import marcel.routes.NativePage
import marcel.page.PageEffect

object SettingsPage:
  final case class Model()

  enum Msg:
    case PeopleClicked

  def update(model: Model, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) =
    msg match
      case Msg.PeopleClicked =>
        (model, PageEffect.Navigate(NativePage.People))
```

Both resolve the page under the app's `/apps/<uuid>/` prefix and load the
full document.

Page update dispatchers use one combined match and return the current
model, never a `Page`:

<!-- compile-check-js -->
```scala
def updatePublic[M](
    page: Page[M] & PublicPage,
    appState: AppState,
    db: Db,
    viewer: Viewer,
    authContext: AuthContext,
    msg: PageMsg
): (M, PageEffect[PageMsg, Schema, AuthContext]) =
  (page, msg) match
    case (Page.Home(model), PageMsg.Home(pageMsg)) =>
      val (nextModel, effect) = HomePage.update(model, db, viewer, authContext, pageMsg)
      (nextModel, effect.map(PageMsg.Home(_)))
    case _ => throw new MatchError((page, msg))
```

Only `PageEffect.Navigate(AppRoutes.table.urlFor[Page.ItemDetail](ref))` changes page identity.
Returning a different model type or a `Page` from an update is a compile
error.

After a framework upgrade, if the app fails to compile on the old routing API
(`PageEffect.To`, `PageEffect.Navigate(Page.X(...))`, a route without its
case), a `viewApp` override, a UI kit link component,
`CalendarLinks.icsDataUrl` or the `PercentEncoding` import, or
`marcel app verify` reports `FRONTEND_STRING_URL` at page code that sets a
link URL as a string, follow `UPGRADING-TYPED-LINKS.md` beside `SKILL.md`.

After a framework upgrade, if `marcel app verify` reports
`FRONTEND_STRING_URL` at `Nav.pushUrl` or `Nav.loadUrl`, or at a public member
of a hatch data type, or a test fails to compile on a match of
`PageEffect.Navigate(...)`, follow `UPGRADING-TYPED-NAVIGATION.md` beside this
skill.

After a framework upgrade, if the route table fails to compile because a route
starts with a path the app server owns, follow
`UPGRADING-RESERVED-ROUTES.md` beside `SKILL.md`.

After a framework upgrade, if app code or a test names a framework route by a
string URL (`commands/`, `queries/`, `db`, an auth API such as
`auth/change-password`), or `app.css.src` has a relative `url(...)`, follow
`UPGRADING-MARCEL-PATHS.md` beside `SKILL.md`.

After a framework upgrade, if a test fails on a page URL spelled with `#/`,
from `toUrl`, a rendered link's `href` or `fromUrl`, follow `UPGRADING-PATH-URLS.md`
beside `SKILL.md`.
