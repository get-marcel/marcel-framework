# EmptyState

Public API: `EmptyState`.

Source of truth: `framework/js/ui/EmptyState.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Placeholder for empty lists / fresh pages — formalizes the pattern in the `ui-design` skill. Far
better than bare "No data" or "Empty list".

```scala
EmptyState(
  icon = Some(text("📋")),
  title = "No projects yet",
  description = Some(text("Create the first one to get started.")),
  action = Some(Button(onClick = Some(Msg.NewProject))(text("New project")))
)
```

`icon` is any `Elem[M]` — emoji via `text("📋")`, an `<svg>` via raw Tyrian, or your own
`img`/`span`. `description` and `action` are `Option`s — pass `None` to skip the slot.
