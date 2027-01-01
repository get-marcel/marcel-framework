# Frontend auth gates are framework-owned

Declare `enum Page[+M]`. Every stateful case has a field named `model`
whose type exactly matches its parent, such as
`case Room(roomId: RefTo[Room], model: RoomPage.Model) extends
Page[RoomPage.Model], PublicPage`. Updates return only that current
model; the framework puts it back into the same case while preserving
route and identity fields. A stateless case extends `Page[Nothing]` and
does not receive page messages. Use `Page[Any]` for the shell-level
`initialPage`, routes, page tiers, handle scan, init, and subscriptions.
Changing page identity is always explicit through
`PageEffect.Navigate(AppRoutes.table.urlFor[Page.ItemDetail](ref))`; returning a `Page` from an
update or confirmation does not compile.

Page addresses live in `shared/AppPaths.scala`. Pages meant for people outside the app also get a
title, description and image in `shared/AppPublicPages.scala`, which feeds search engines, link
previews and the browser tab (`frontend-tyrian`, "Public pages"). A page that is the same for
everyone, such as a landing page, is a `StaticPage` there, with its view in
`js/AppStaticViews.scala` and no route (`frontend-tyrian`, "Static pages").

Links and navigation come from `AppRoutes.table.urlFor[Page.X](...)` (`js/AppRoutes.scala`): pages
link with `Link(...)`, menus in `viewApp` mark the page shown with `NavLink(..., currentUrl)`, and
`update` opens a page with `PageEffect.Navigate(...)`. Full rules: `frontend-tyrian`, "Navigation
links".

Page updates return their model with one `PageEffect`; `initPage` returns the effect alone, while
confirmation and presence-rejection hooks optionally return a model-effect pair. Use
`PageEffect.Run(cmd)` for page-local browser work and the other cases for shell work such as
commands, queries, navigation, presence, toasts, logout, and errors. Lift a page module's effect
into `PageMsg` with `effect.map(PageMsg.MyPage.apply)`. Use `PageEffect.batch(first, second)` only
when two independent effects must start from the same update; dependent work should have `Run` emit
a message whose next update returns the shell effect.

Every `Page` case declares its auth tier in the type: `extends
Page[PageModel], PublicPage` renders for everyone; `extends
Page[PageModel], AuthedPage` waits for a current server-validated admitted
user. `PageTiers.derived[Page[Any]]` rejects a case with no tier. Never
decide access from browser storage. The JWT lives in an httpOnly cookie;
`localStorage["marcel-uid"]` is only a non-secret session hint.

The framework synchronizes visible rows, the admitted User and application
AuthContext as one authorized view. Optimistic rows are presentation;
command authorization and navigation guards use confirmed facts. App code
never refreshes authentication per page or invalidates context after a
command. Authed pages receive `user: User` directly in
`viewAuthed`/`updateAuthed`; public pages receive `viewer: Viewer`
(`Viewer.Anonymous | Viewer.LoggedIn(user)`) in
`viewPublic`/`updatePublic`.

Anonymous cache may paint historical public content during validation.
Credential-associated cache never opens protected pages. Page initialization
and subscriptions wait for the current authorized view. Admission loss
closes protected pages and uses the existing `/auth/login` entry flow;
valid credentials remain available to native membership handling. Once the
page is current, an empty list means zero rows. `Slice.Pending` on
`@unbounded` entities uses `.fold(skeleton)(rows => ...)`, with no manual
loading flags (see `partial-entities`). Brand the initial loading screen by
overriding `MarcelTyrianApp.loadingView`.

If a user can log in, they MUST be able to log out: any app with an
`AuthedPage` (or a logged-in viewer) needs a visible logout control.
Emit `PageEffect.Logout` on click — the shell runs the canonical teardown
(drop the JWT, wipe caches, go to login). The framework imposes no
chrome, so YOU place the control (top bar, sidebar, account menu, near
the signed-in user's name). A missing logout is a bug. See
`users-and-auth`.

Which login METHODS the app offers (email/password, Google, GitHub) is
operator config, set where the app runs. It is never app code.
For a new app, AppContract `identity` is `public-only`, `logged-in`, or `mixed`;
a `public-only` app needs no login method. Never hand-roll OAuth, provider
buttons or password reset. The framework owns them. See `users-and-auth`.
