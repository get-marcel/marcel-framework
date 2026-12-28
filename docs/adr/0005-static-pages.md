---
status: accepted
---

# The build writes static pages, in the app's own views and address

An app lists a page as `StaticPage` and gives it a view that takes nothing. The
build runs that view and saves its HTML. The server answers the page's address
with that document, without the app's JavaScript, and lets a CDN keep it. A
landing page can so live at `/` of the same app that has the login, in the same
repository, build and deploy.

Recorded for FEL-722.

## Why

A page listed as `DescribedPage` already arrives with its content (ADR 0004),
but it is still a page of the app: the server draws it for each visit from the
data of that moment, and the browser then loads the whole app to take it over.
A landing page shows the same thing to everyone. Its visitors come once, often on
a phone, and gain nothing from either.

**The kind of page is chosen per address.** One list, `AppPublicPages`, says how
each public page is written, and the two kinds share their title, link preview
and place in the sitemap. A second site in a second folder would need its own
domain or proxy rules, and could link to a page of the app that no longer exists.

**The view cannot depend on anything.** Its type is `Html[Nothing]`, without
rows, viewer or state, so a button that sends a message does not compile. What
the build writes is therefore right for every visitor. A view that watches a
live query stops the build. Pages that need the app's data stay with ADR 0004.

**The views live outside `App`.** They are in `AppStaticViews`, which the app does
not name, so the app's script does not carry the landing page's text. The build
finds the object by its name, as it finds `App`.

**Behaviour comes from a script of its own.** A small interaction does not need
the app's runtime. The page names files under `web/assets/`, and the content
security policy allows them because they are files.

**A static page takes the address, and the route table does not have it.** The
app could never open a page at that address, since a visit gets the document. So
`marcel app verify` refuses an address that is both, and the app's router leaves
a link to a static page to the browser.

**With `/` static, the app opens at the address of `initialPage`.** Signing in,
accepting an invitation and leaving the people page used to go to the app's root.
They would now end on the landing page. The build knows the route table, so it
saves that address beside the pages, and nobody declares it twice.

**A build without its static pages fails.** For a `DescribedPage`, a view that
does not compile for the server costs only the early HTML. A static page has
nothing else to show, so the build stops, and a server that lacks the pages its
app declares does not start.

**A CDN keeps the pages, and no deploy has to clear it.** The pages carry
`CDN-Cache-Control` with one minute of freshness and one day in which the CDN may
still answer with the old copy while it asks for a new one, or while the app is
down. Browsers get `no-cache` and an `ETag`, so they never show a page that the
CDN has already replaced. `s-maxage` would do the first part in one header, but
it forbids a stale answer. The HTML names each file with a hash of its content, so
a new page never meets an old file.

**`marcel dev` draws them on each visit** from the views it compiles after a
save. Until those are ready the page says so and reloads itself.
