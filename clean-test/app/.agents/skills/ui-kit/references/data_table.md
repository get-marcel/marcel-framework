# DataTable

Public API: `SortDirection`, `DataColumn`, `DataTableSelection`, `DataTable`.

Source of truth: `framework/js/ui/DataTable.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Lightweight DataTable — wraps the existing `Table` family with sortable headers.

shadcn's "DataTable" page is a recipe that composes TanStack Table directly; there's no single
primitive to verbatim-port. This is the Marcel adaptation: state-as-prop, page Model owns the
source data, sorted/filtered/paginated view, and current sort key+direction.

The DataTable renders headers + rows + sort indicators. The page applies the actual
sort/filter/page transforms before passing `rows` in (via `db.users.all.sortBy(...)` etc.). Pair
with `marcel.ui.Pagination` below the table for paging, and `marcel.ui.Input` for a global
search box.

```scala
import marcel.i18n.fmt

case class Row(name: String, status: String, total: MoneyCents["BRL"])
case class Model(
    rows: List[Row] = Nil,
    sortKey: String = "name",
    sortDir: SortDirection = SortDirection.Asc,
    filter: String = "",
    page: Int = 1
)

enum Msg:
  case Sort(key: String)
  case FilterChanged(s: String)
  case GoToPage(n: Int)

val columns: List[DataColumn[Row, Msg]] = List(
  DataColumn("name", "Name", row => text(row.name)),
  DataColumn("status", "Status", row => Badge()(text(row.status))),
  DataColumn(
    "total",
    "Total",
    row => text(fmt.money(row.total.value, "BRL")),
    cls = "text-right"
  )
)

// In view (page derives the sliced view):
val filtered = m.rows.filter(_.name.toLowerCase.contains(m.filter.toLowerCase))
val sorted = m.sortKey match
  case "status" => filtered.sortBy(_.status)
  case "total" => filtered.sortBy(_.total.value)
  case _ => filtered.sortBy(_.name)
val ordered = if m.sortDir == SortDirection.Asc then sorted else sorted.reverse
val pageSize = 20
val visible = ordered.slice((m.page - 1) * pageSize, m.page * pageSize)

DataTable(
  columns = columns,
  rows = visible,
  sortKey = Some(m.sortKey),
  sortDir = m.sortDir,
  onSort = Some(Msg.Sort(_))
)
```
