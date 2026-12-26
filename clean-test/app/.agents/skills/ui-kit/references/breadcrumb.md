# Breadcrumb

Public API: `Breadcrumb`, `BreadcrumbList`, `BreadcrumbItem`, `BreadcrumbLink`, `BreadcrumbButton`, `BreadcrumbPage`, `BreadcrumbSeparator`, `BreadcrumbEllipsis`.

Source of truth: `framework/js/ui/Breadcrumb.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Breadcrumb (v4 — new-york-v4 registry, fetched 2026-05-13). Defaults the separator to `›`
since we don't ship Lucide icons — shadcn uses `<ChevronRight />` from lucide. New:
`BreadcrumbEllipsis` for collapsed mid-paths.

```scala
Breadcrumb()(
  BreadcrumbList()(
    BreadcrumbItem()(BreadcrumbLink(AppRoutes.table.urlFor[Page.Home])(text("Home"))),
    BreadcrumbSeparator()(),
    BreadcrumbItem()(BreadcrumbEllipsis()),
    BreadcrumbSeparator()(),
    BreadcrumbItem()(
      BreadcrumbLink(AppRoutes.table.urlFor[Page.Projects])(text("Projects"))
    ),
    BreadcrumbSeparator()(),
    BreadcrumbItem()(BreadcrumbPage()(text("Project Alpha")))
  )
)
```

`BreadcrumbButton(onClick = msg)` is a crumb that stays on the page, such as an earlier step of
a wizard kept in the page model.
