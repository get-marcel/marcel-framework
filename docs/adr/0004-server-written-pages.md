---
status: accepted
---

# The server writes public pages with the app's own views

A published app answers a page listed in `AppPublicPages` with the HTML of its
content. The server draws it with the same view the browser runs, compiled for
the JVM, from the rows an anonymous visitor may read. The browser later takes
that HTML over instead of drawing the page again. Whatever keeps the server from
writing a page, the visitor gets the page as before: an empty root that the
browser fills.

Recorded for FEL-756.

## Why

Before this, a visitor saw nothing until the app's JavaScript had loaded,
started and synchronized, which takes seconds on a slow phone, and readers that
run no JavaScript found an empty page.

**The app's code does not change.** Views are pure functions from state to
Tyrian HTML, so they run anywhere they compile. The framework's few browser
calls sit behind `PageHost` and `PageLocal`, which have a browser half and a
server half. A second template language, or views under `shared/`, would have
made the Coder write each public page twice or move it.

**Compiled for the JVM, not the class files Scala.js leaves behind.** Those
class files run, but nothing promises they will: a name that exists only in the
browser would fail when a visitor opens the page. Compiling reports it when the
app is built. Tyrian and scalajs-dom publish no JVM build, so those two still
come as their Scala.js artifacts.

**In a class loader of their own.** An app may name a view and a server class
alike, and the server must not change because views exist. The build puts them
under `marcel-views/` in the app's jar; `ViewsLoader` reads them there and takes
everything else, entities included, from the server.

**Only listed pages, only without live queries.** The list already names the
pages meant for people outside the app. A live query has its own access rule and
cost, so its pages stay with the browser until the server can answer it here.

**The browser holds the server's page until it can draw the same one.** Drawing
earlier would replace the content with a loading state. The vendored Snabbdom
pairs the existing nodes with the first view, changes only what differs and
gives the app what the visitor typed or ticked in the meantime.
Until then the app cannot say that the server is unreachable.

**Class names merge from the same data.** The browser merges Tailwind classes
with `tailwind-merge`. The server reads the groups exported from that library
rather than a hand-written copy, so an upgrade changes both.
