# Command

Public API: `Command`, `CommandGroup`, `CommandItem`, `CommandSeparator`, `CommandEmpty`, `CommandShortcut`, `CommandFuzzy`.

Source of truth: `framework/js/ui/Command.scala`. For exact signatures, read `framework/api-cheatsheet/ui.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Command palette — Dialog-style modal with a search input + filtered item list.

The page supplies filtered items and owns keyboard navigation:

  - Filtering: the page computes the visible `CommandItem`s (typically with a
    `_.label.toLowerCase.contains(m.query.value.toLowerCase)` filter) and passes only those.
  - Keyboard nav: open the palette on `Cmd+K` by returning `KeyPressPort.subscribe` from the
    page's `subscriptions` and matching `KeyPress("k", _, _, true, _)` in `update`; arrow-key
    navigation between items is deferred (use mouse for v1).

```scala
import marcel.i18n.t

case class Model(cmdOpen: Boolean = false, cmdQuery: Input.Value = Input.Value.empty, ...)

enum Msg:
  case ToggleCmd, CloseCmd
  case CmdQuery(observation: Input.Observation)
  case NewProject, OpenSettings
  case OpenRecent(slug: String)

// shared/Copy.scala — every label and empty state the palette shows
val noResults = copy("No results.")
val suggestionsHeading = copy("Suggestions")
val newProject = copy("New project")
val openSettings = copy("Open settings")

// update: m.copy(cmdQuery = m.cmdQuery.updated(observation))
// clear: m.copy(cmdQuery = m.cmdQuery.reset())
// view:
val q = m.cmdQuery.value.toLowerCase
val suggestions = List(
  (t(Copy.newProject),   Msg.NewProject),
  (t(Copy.openSettings), Msg.OpenSettings)
).filter(_._1.toLowerCase.contains(q))

if m.cmdOpen then
  Command(
    open = true,
    onClose = Msg.CloseCmd,
    query = m.cmdQuery,
    queryId = "command-query",
    onQueryChange = Msg.CmdQuery(_)
  )(
    if suggestions.isEmpty then
      CommandEmpty()(text(t(Copy.noResults)))
    else
      CommandGroup(heading = t(Copy.suggestionsHeading))(
        suggestions.map { case (label, msg) =>
          CommandItem(onSelect = Some(msg))(text(label))
        }*
      )
  )
else Html.empty
```

Fuzzy filter + ranker for command-palette item labels. Pages use this in their `update` to
derive the displayed subset from `(query, allItems)`.

Algorithm:
  - **Substring match wins**: items whose label contains the full query as a substring rank
    above subsequence-only matches. Within substring matches, earlier position = higher rank.
  - **Subsequence fallback**: items where the query chars appear in label order (e.g. `"npr"`
    matches `"New Project"`). Score = number of contiguous runs (fewer = better).
  - Empty query returns all items in input order.
  - Case-insensitive throughout.

```scala
val ranked = CommandFuzzy.rank(
  m.cmdQuery.value,
  allCommands.map(c => (c.label, c.msg))
)
// Render ranked.take(8) in CommandGroup
```
