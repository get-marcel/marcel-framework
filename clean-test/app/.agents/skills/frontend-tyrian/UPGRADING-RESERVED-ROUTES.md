# Upgrading an app whose page routes start with a server path

Page URLs are real paths, and the app server owns every path whose first
segment is one of a few reserved words. After a framework upgrade the route
table fails to compile at each route that starts with one of them, as a
literal or as an enum case, and the error names the word.

Done when the app compiles, every page opens from its links as before, and
the AppContract's navigation routes equal the new routes. Report each old and
new route.

1. In `js/AppRoutes.scala`, fix each failing route and keep the rest of it as
   it was:
   - A route that starts with a reserved word: replace that word with another
     that keeps its meaning (`/assets/:id` becomes `/equipment/:id`).
   - A route that starts with an enum parameter whose case is a reserved
     word: start the route with a literal word (`/:area` becomes
     `/areas/:area`).
2. In `.studio/app-contract.json`, set the `route` of each navigation use case
   whose page moved to its new route, and change nothing else.
3. Links need no change: `urlFor`, `Link` and `PageEffect.Navigate` follow the
   table. Replace a moved path that tests or copy spell out as text.
