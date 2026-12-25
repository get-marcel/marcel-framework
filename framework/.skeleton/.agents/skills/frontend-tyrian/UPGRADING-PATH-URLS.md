# Upgrading an app whose tests spell page URLs with `#/`

Page URLs are paths below the app's address. `toUrl` and a rendered link's
`href` return `"./orders/42"`, and `"./"` for the root, where they returned
`"#/orders/42"` and `"#/"`. `fromUrl` reads the path and ignores any `#...`
part, so `fromUrl("#/orders/42", db)` now reads as the root path `/`. After a
framework upgrade a test that compares or parses a `#/` page URL fails.

Done when the app's JVM and Scala.js tests pass and no test or copy spells an
app page URL with `#/`. Report each file you changed.

1. In each test, replace the `#/` that starts a page URL with `./`:
   `"#/orders/42"` becomes `"./orders/42"`, and `"#/"` becomes `"./"`. This
   covers both the URLs a test expects from `toUrl` or a link and the URLs it
   passes to `fromUrl`. Write the rest of the URL as `toUrl` returns it:
   - Characters other than letters, digits and `-._~` are percent-encoded:
     `"#/serviços"` becomes `"./servi%C3%A7os"`.
   - A space in a String arg is `%20` where the `#/` URL had `+`:
     `"#/search/new+york"` becomes `"./search/new%20york"`.
   - A String arg made only of dots gains two dots: `"#/search/."` becomes
     `"./search/..."`.
2. Make the same replacement where copy or a hatch file spells an app page
   URL. A `#/` URL that leaves the app, such as a payment return URL, keeps
   working without a change: the app moves it to its path when it opens.
