# Library documentation (Context7)

Use the Context7 MCP server whenever you have any doubt about API, syntax,
or behavior of Tyrian, Scala 3, Scala.js, or Scala CLI. When it is not among
your tools, read the library's own documentation site instead. **Tyrian in
particular: always check — your training data is outdated and the API changes
between versions.**

- **`query-docs`** — the one you usually want.
  - `libraryId` (string, required): e.g. `/websites/tyrian_indigoengine_io`.
  - `query` (string, required): a specific question, not a keyword. Good:
    `"HtmlAttributes — list of attributes including draggable, title, disabled"`.
    Bad: `"attributes"`, `"hooks"`.
- **`resolve-library-id`** — only when you don't have a `/org/project`
  ID yet. Skip it for the libraries below; their IDs are pre-resolved.

Pre-resolved IDs:

| Library | libraryId |
|---|---|
| Tyrian (Scala.js frontend) | `/websites/tyrian_indigoengine_io` |
| Scala 3 | `/scala/scala3` |
| Scala Docs (official site) | `/scala/docs.scala-lang` |
| Scala.js | `/scala-js/scala-js-website` |
| Scala CLI | `/virtuslab/scala-cli` |

**Forbidden workarounds.** Do NOT use `javap`, `jar tf`, `scaladoc -d`,
or grepping Coursier's cache to discover Tyrian/Scala APIs. Read the
documentation first. Introspection is fine only for libraries Context7
doesn't cover (e.g. Playwright Java).
