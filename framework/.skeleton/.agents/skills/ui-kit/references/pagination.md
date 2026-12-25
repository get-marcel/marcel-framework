# Pagination

Public API: `Pagination`, `PaginationContent`, `PaginationItem`, `PaginationButton`, `PaginationLink`, `PaginationPrevious`, `PaginationPreviousLink`, `PaginationNext`, `PaginationNextLink`, `PaginationEllipsis`.

Source of truth: `framework/js/ui/Pagination.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Pagination (v4 — new-york-v4 registry, fetched 2026-05-13). Verbatim ports of class
strings. Uses Button's variant classes via the same `ButtonVariant` enum (Outline for active,
Ghost for inactive) instead of reimplementing the styling — matching upstream's reuse of
`buttonVariants()`.

```scala
Pagination()(
  PaginationContent()(
    PaginationItem()(PaginationPrevious(onClick = Msg.PrevPage)),
    PaginationItem()(
      PaginationButton(onClick = Msg.GoToPage(1), isActive = model.page == 1)(text("1"))
    ),
    PaginationItem()(
      PaginationButton(onClick = Msg.GoToPage(2), isActive = model.page == 2)(text("2"))
    ),
    PaginationItem()(PaginationEllipsis()),
    PaginationItem()(PaginationNext(onClick = Msg.NextPage))
  )
)
```

When the page number is a route param, link each control to its page instead, with the shown
page's own link as `currentUrl`:
`PaginationLink(AppRoutes.table.urlFor[Page.Orders](2), currentUrl)` is active exactly when
`currentUrl` is that link. `PaginationPreviousLink(...)` and `PaginationNextLink(...)` take the
neighbouring page's link.
