# Upgrading an app built before typed links

Older apps kept the route table in `App.scala`, returned `PageEffect.To`,
navigated with `PageEffect.Navigate(Page.X(...))` and linked with string
`href`s. After a framework upgrade they fail to compile, and
`marcel app verify` reports `FRONTEND_STRING_URL` for each string link.

Done when the app compiles, `marcel app verify` passes, the Scala.js tests
pass, every link opens the page it opened before, and every other control
sends the message it sent before. Report each URL whose page changed (a route
an earlier one used to shadow) and each page state you now derive from the URL
or the `Db`.

1. Move the table from `App` to `js/AppRoutes.scala`, shaped like the
   skeleton's: `object AppRoutes` with `val table = Routes[Page[Any]](...)`
   and no type annotation on `table`. In `App`, write
   `def routes = AppRoutes.table`. Name each entry's case:
   `Route.static("/")(...)` becomes `Route.static[Page.Home]("/")(...)`, and
   `Route("/items" / arg[RefTo[Item]])(build) { case Page.ItemDetail(ref, _) => ref }`
   becomes `Route[Page.ItemDetail]("/items" / arg[RefTo[Item]])(build)(_.ref)`.
   A case without fields is named by its singleton type:
   `Route.static[Page.About.type]("/about")(Page.About)`.
   Keep every path, `.onMissing` and `.onUnmatched`. When the compiler says
   an earlier route can take a later route's URLs, move the literal one up.
   When both are parameterized, the later route never opened: add a literal
   segment to its path, change that page's navigation `route` in
   `.studio/app-contract.json` to match, and report it.
2. Replace `PageEffect.To[Page[Any], PageMsg, Schema, AuthContext]` with
   `PageEffect[PageMsg, Schema, AuthContext]` in every signature
   (`updatePublic`, `updateAuthed`, `initPage`, `commandConfirmed`,
   `presenceRejected`, page modules).
3. Replace `PageEffect.Navigate(Page.X(ref, XPage.init(...)))` with
   `PageEffect.Navigate(AppRoutes.table.urlFor[Page.X](ref))`, and a string
   navigation to an app page (`PageEffect.Run(Nav.pushUrl(...))`) the same
   way. The route's builder now builds the page: when the old call handed the
   page state its builder cannot rebuild, derive that state from the URL
   params or the `Db`.
4. Replace every `href := ...` and `attribute("href", ...)` in page code with
   `Link` and the typed target from the targets table in the skill's
   "Navigation links". Parse a URL known only at runtime once with
   `UrlString.parse`.
5. An existing `viewApp` override takes
   `(appState, db, viewer, authContext, currentUrl, pageContent)`. A menu
   repeated on each page moves into `viewApp`, with `NavLink(..., currentUrl)`
   per entry; entries shown only to some people read `viewer` or
   `authContext` there.
6. The UI kit's link components take the same typed targets (`ui-kit`),
   and each has a button form for a message that stays on the page:
   - `BreadcrumbLink(href = Some(...))` becomes `BreadcrumbLink(url)`, and
     `BreadcrumbLink(onClick = Some(msg))` becomes
     `BreadcrumbButton(onClick = msg)`.
   - `PaginationLink(isActive = ..., onClick = Some(msg))` becomes
     `PaginationButton(onClick = msg, isActive = ...)`, and
     `PaginationPrevious` and `PaginationNext` take `onClick = msg`. With an
     `href` they become `PaginationLink(url, currentUrl)`,
     `PaginationPreviousLink(url)` and `PaginationNextLink(url)`, where
     `currentUrl` is the shown page's own link.
   - `SidebarMenuSubButton(isActive = ..., href = ...)` becomes
     `SidebarMenuSubLink(url, currentUrl)`, active exactly as a `NavLink` is,
     and `SidebarMenuSubButton(onClick = Some(msg), isActive = ...)` becomes
     `SidebarMenuSubButton(onClick = msg, isActive = ...)`.
   - An `onClick` whose message only opens a page of this app takes the link
     form with that page's `AppRoutes.table.urlFor[Page.X](...)`, as in step 3.
7. `CalendarLinks.icsDataUrl` is gone: wrap `CalendarLinks.ics(...)` in
   `Link(DownloadFile(fileName, DownloadContent.Text(body, TextMediaType.Calendar)))`.
   `CalendarLinks.google` returns a `UrlString`, which `Link` takes directly.
   `PercentEncoding` is imported from `marcel`, not `marcel.extras.calendar`
   (`add-to-calendar`).
8. A test asserting `PageEffect.Navigate(Page.X(...))` asserts
   `PageEffect.Navigate(AppRoutes.table.urlFor[Page.X](...))`: two links to
   the same page and params are equal.
