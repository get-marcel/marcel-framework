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

Recorded for FEL-756 and FEL-759.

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

**Only listed pages.** The list already names the pages meant for people outside
the app.

**Live queries are answered between draws.** Only the view knows which queries
it reads, so the server draws it, runs the queries it read as an anonymous
visitor, and draws it again with their results. A result can lead to further
queries, so this repeats, for at most three rounds of answers. Declaring a
page's queries beside its address would save a draw and give the Coder a second
list to keep right. Access is decided for every page, because an access rule may
look at the clock. What the query computed depends only on the rows, its
arguments and the proof of access, so it is kept until a commit changes an entity
it read, and visits and robots do not repeat a search. Visitors choose the
arguments, so only the 100 results used last are kept. One over 100,000
characters of JSON is not, and runs again for each page that needs it. A page
with a query that refuses the visitor, or fails, is left to the browser.

**The browser holds the server's page until it can draw the same one.** Drawing
earlier would replace the content with a loading state. The shell therefore
holds only the page's place in its view: what surrounds it, such as the notice
that the server is unreachable, is live from the first render. The browser asks
the page's live queries again as it synchronizes. After that, a read or a live
query that takes longer than three seconds no longer holds the page, and its
part shows as loading. A page the visitor has typed in waits for all of them,
since a loading state would drop the field with its text.

The vendored Snabbdom pairs the held nodes with the first view of the page,
changes only what differs, keeps what the visitor opened, closed or chose, and
gives the app what they entered. Widgets mount after that, when the app already
hears their events.

**One state gives a response its rows and its content.** The read rules of an
entity run when a page first reads it, and the pages that follow share the
answers, so a page costs nothing for entities it does not show. The answers of
the last published state are kept for one second, because a read rule may look at
the clock and change its answer without a commit. A page can therefore show a
row for up to a second, plus the time its render takes, after such a rule hides
it; a commit takes effect at once.

**A visitor waits at most two seconds for the server's page.** Then the index
goes out without it. The server draws as many pages at once as half of its
processors. Nothing stops a view that is still running, so it keeps its place
until it ends. While such views hold every place, each visitor waits the two
seconds and gets the index alone, and the server says so in its log.

**Raw HTML stays inside its element, and brings no scripts.** The server closes
it the way the browser's `innerHTML` does, which never runs its scripts either.

**An app that describes no page pays nothing.** Its build skips compiling the
views a second time.

**`marcel dev` writes them too, a few seconds after a save.** It compiles the
views once the saved app already runs, so a save takes as long as before, and
until then the browser draws the page. The views are a jar of their own there:
the running server reads it again when it changes, and a save that changes the
page withdraws it first, so nobody is shown an earlier version.

**Class names merge from the same data.** The browser merges Tailwind classes
with `tailwind-merge`. The server reads the groups exported from that library
rather than a hand-written copy, so an upgrade changes both.
