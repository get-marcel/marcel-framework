package marcel.ui

import marcel.i18n.{t, FrameworkCopy}
import marcel.ui.Internal.boolAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum SortDirection:
  case Asc, Desc
  def flipped: SortDirection = this match
    case SortDirection.Asc => SortDirection.Desc
    case SortDirection.Desc => SortDirection.Asc
  def wire: String = this match
    case SortDirection.Asc => "asc"
    case SortDirection.Desc => "desc"

/** A column descriptor for `DataTable`. `key` identifies the column for sort dispatch; `render`
  * produces the cell content for one row. `sortable` toggles the clickable header indicator. `align
  * \= "right"` etc. routed through to `TableHead`/`TableCell` via `cls`.
  */
final case class DataColumn[T, M](
    key: String,
    header: String,
    render: T => Elem[M],
    sortable: Boolean = true,
    cls: String = ""
)

/** Lightweight DataTable — wraps the existing `Table` family with sortable headers.
  *
  * shadcn's "DataTable" page is a recipe that composes TanStack Table directly; there's no single
  * primitive to verbatim-port. This is the Marcel adaptation: state-as-prop, page Model owns the
  * source data, sorted/filtered/paginated view, and current sort key+direction.
  *
  * The DataTable renders headers + rows + sort indicators. The page applies the actual
  * sort/filter/page transforms before passing `rows` in (via `db.users.all.sortBy(...)` etc.). Pair
  * with `marcel.ui.Pagination` below the table for paging, and `marcel.ui.Input` for a global
  * search box.
  *
  * ```scala
  * import marcel.i18n.fmt
  *
  * case class Row(name: String, status: String, total: MoneyCents["BRL"])
  * case class Model(
  *     rows: List[Row] = Nil,
  *     sortKey: String = "name",
  *     sortDir: SortDirection = SortDirection.Asc,
  *     filter: String = "",
  *     page: Int = 1
  * )
  *
  * enum Msg:
  *   case Sort(key: String)
  *   case FilterChanged(s: String)
  *   case GoToPage(n: Int)
  *
  * val columns: List[DataColumn[Row, Msg]] = List(
  *   DataColumn("name", "Name", row => text(row.name)),
  *   DataColumn("status", "Status", row => Badge()(text(row.status))),
  *   DataColumn(
  *     "total",
  *     "Total",
  *     row => text(fmt.money(row.total.value, "BRL")),
  *     cls = "text-right"
  *   )
  * )
  *
  * // In view (page derives the sliced view):
  * val filtered = m.rows.filter(_.name.toLowerCase.contains(m.filter.toLowerCase))
  * val sorted = m.sortKey match
  *   case "status" => filtered.sortBy(_.status)
  *   case "total" => filtered.sortBy(_.total.value)
  *   case _ => filtered.sortBy(_.name)
  * val ordered = if m.sortDir == SortDirection.Asc then sorted else sorted.reverse
  * val pageSize = 20
  * val visible = ordered.slice((m.page - 1) * pageSize, m.page * pageSize)
  *
  * DataTable(
  *   columns = columns,
  *   rows = visible,
  *   sortKey = Some(m.sortKey),
  *   sortDir = m.sortDir,
  *   onSort = Some(Msg.Sort(_))
  * )
  * ```
  */
/** Row-selection state for `DataTable`. Drives a leading checkbox column. State is page-owned (no
  * Set[Ref] hidden in the component) — pages typically keep a `selected: Set[Ref]` or similar and
  * implement the callbacks against it.
  *
  *   - `isSelected(row)` — for each rendered row, decides whether the checkbox is checked.
  *   - `onToggleRow(row)` — fired when the user clicks a row checkbox.
  *   - `allSelected` — drives the master-checkbox in the header.
  *   - `onToggleAll(selectAll)` — fired when the master is clicked; `selectAll = !allSelected`.
  */
final case class DataTableSelection[T, M](
    isSelected: T => Boolean,
    onToggleRow: T => M,
    allSelected: Boolean,
    onToggleAll: Boolean => M
)

object DataTable:
  def apply[M, T](
      columns: List[DataColumn[T, M]],
      rows: List[T],
      sortKey: Option[String] = None,
      sortDir: SortDirection = SortDirection.Asc,
      onSort: Option[String => M] = None,
      onRowClick: Option[T => M] = None,
      selection: Option[DataTableSelection[T, M]] = None,
      emptyMessage: String = t(FrameworkCopy.noResults),
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val totalCols = columns.length + (if selection.isDefined then 1 else 0)
    val selectionHeader: Option[Elem[M]] = selection.map { sel =>
      TableHead(cls = "w-10")(
        Checkbox.render[M](
          name = "",
          elemId = "",
          checked = sel.allSelected,
          disabled = false,
          required = false,
          cls = "",
          onClick = Some(sel.onToggleAll(!sel.allSelected)),
          attrs = List(attribute("aria-label", t(FrameworkCopy.selectAllRows)))
        )
      )
    }
    Table(cls = cls, attrs = attrs ++ List(attribute("data-slot", "data-table")))(
      TableHeader()(
        TableRow()(
          (selectionHeader.toList ++ columns.map { col =>
            val isActive = sortKey.contains(col.key)
            val indicator: Elem[M] =
              if !col.sortable then text("")
              else if !isActive then span(_class := "ml-1 opacity-30")(text("↕"))
              else if sortDir == SortDirection.Asc then span(_class := "ml-1 opacity-70")(text("↑"))
              else span(_class := "ml-1 opacity-70")(text("↓"))
            val headerCls =
              if col.sortable then s"cursor-pointer select-none hover:text-foreground/80 ${col.cls}"
              else col.cls
            val clickAttr: List[Attr[M]] =
              if col.sortable then onSort.toList.map(f => Html.onClick(f(col.key)))
              else Nil
            val headAttrs = List(
              attribute("data-sortable", if col.sortable then "true" else "false"),
              attribute("data-active", if isActive then "true" else "false")
            ) ++
              boolAttr(isActive, "data-sort-direction", sortDir.wire) ++
              clickAttr
            TableHead(cls = headerCls.trim, attrs = headAttrs)(
              span()(text(col.header)),
              indicator
            )
          })*
        )
      ),
      TableBody()(
        {
          val bodyRows: Seq[Elem[M]] =
            if rows.isEmpty then
              Seq(
                TableRow()(
                  TableCell(
                    cls = "text-center py-8 text-muted-foreground",
                    attrs = List(attribute("colspan", totalCols.toString))
                  )(text(emptyMessage))
                )
              )
            else
              rows.map { row =>
                val rowClick: List[Attr[M]] =
                  onRowClick.toList.map(f => Html.onClick(f(row)))
                val rowCls = if onRowClick.isDefined then "cursor-pointer" else ""
                val checked = selection.exists(_.isSelected(row))
                val selectionCell: Option[Elem[M]] = selection.map { sel =>
                  TableCell(cls = "w-10")(
                    Checkbox.render[M](
                      name = "",
                      elemId = "",
                      checked = checked,
                      disabled = false,
                      required = false,
                      cls = "",
                      onClick = Some(sel.onToggleRow(row)),
                      attrs = List(attribute("aria-label", t(FrameworkCopy.selectRow)))
                    )
                  )
                }
                val dataAttrs: List[Attr[M]] =
                  if selection.isDefined then List(attribute("data-selected", checked.toString))
                  else Nil
                TableRow(cls = rowCls, attrs = rowClick ++ dataAttrs)(
                  (selectionCell.toList ++ columns.map(col =>
                    TableCell(cls = col.cls)(col.render(row))
                  ))*
                )
              }
          bodyRows
        }*
      )
    )
