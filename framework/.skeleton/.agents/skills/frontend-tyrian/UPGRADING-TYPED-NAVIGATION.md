# Upgrading an app built before typed navigation

Older apps navigated from `update` by string URL, with
`PageEffect.Run(Nav.pushUrl(...))` or `PageEffect.Run(Nav.loadUrl(...))`, and
their tests could match `PageEffect.Navigate(url)`. After a framework upgrade
`marcel app verify` reports `FRONTEND_STRING_URL` at each `Nav.pushUrl` and
`Nav.loadUrl` in page code and at each string URL in a public member of a data
type a hatch file declares, and a test matching `PageEffect.Navigate(...)`
fails to compile.

Done when the app compiles, `marcel app verify` reports no
`FRONTEND_STRING_URL`, the Scala.js tests pass, and every navigation opens the
page, framework page, file or site it opened before. Report each page state
you now derive from the URL or the `Db`.

1. Replace each `PageEffect.Run(Nav.pushUrl(...))` with
   `PageEffect.Navigate(AppRoutes.table.urlFor[Page.X](...))` of the page it
   opened. The route's builder builds the page: when the old URL's page
   relied on state its builder cannot rebuild, derive that state from the URL
   params or the `Db`.
2. Replace each `PageEffect.Run(Nav.loadUrl(...))` with `PageEffect.Navigate`
   of the typed target it loaded: the `urlFor` of an app page,
   `NativePage.Login` for `"auth/login"` (likewise `Register` and `People`),
   the file's `StoredFileRef` field for a stored file's `url` (a `String`
   path becomes one through
   `app-assets/UPGRADING-READ-ONLY-FILE-STORAGE.md`), and for another site the
   `UrlString` parsed once where the URL entered the app (`UrlString.parse`).
3. A navigation batched with other commands,
   `PageEffect.Run(Cmd.Batch(Nav.pushUrl(...), other))`, becomes
   `PageEffect.batch(PageEffect.Run(other), PageEffect.Navigate(...))` with
   the target of step 1 or 2.
4. Delete each public member of a hatch data type that links or navigates by
   string (`href`, `Nav.pushUrl`, `Nav.loadUrl`). Where page code used it, the
   page passes the typed target of step 2 to `Link` or `PageEffect.Navigate`.
   Where only the hatch object used it, move that navigation into the hatch
   object, such as a port's `handle`; an app page stays the page's to open.
5. A test matching `case PageEffect.Navigate(url) =>` compares the whole
   effect: `assertEquals(effect, PageEffect.Navigate(AppRoutes.table.urlFor[Page.X](...)))`.
