package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn Table (v4 — new-york-v4 registry, fetched 2026-05-13). The outer `Table()` wraps
  * `<table>` in a `<div data-slot="table-container">` so horizontal overflow scrolls without
  * breaking the page layout.
  *
  * ```scala
  * import marcel.i18n.fmt
  *
  * Table()(
  *   TableCaption()(text("Recent orders")),
  *   TableHeader()(
  *     TableRow()(
  *       TableHead()(text("Order")),
  *       TableHead()(text("Customer")),
  *       TableHead(cls = "text-right")(text("Total"))
  *     )
  *   ),
  *   TableBody()(
  *     TableRow()(
  *       TableCell(cls = "text-label")(text("#1042")),
  *       TableCell()(text("Alice")),
  *       TableCell(cls = "text-right")(text(fmt.money(8900, "BRL")))
  *     )
  *   )
  * )
  * ```
  */
object Table:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"w-full caption-bottom text-body $cls"
    div(
      _class := "relative w-full overflow-x-auto",
      attribute("data-slot", "table-container")
    )(
      table(
        (List[Attr[M]](_class := ClassNames(classes), attribute("data-slot", "table")) ++ attrs)*
      )(content*)
    )

object TableHeader:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"[&_tr]:border-b $cls"
    thead(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "table-header")
      ) ++ attrs)*
    )(content*)

object TableBody:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"[&_tr:last-child]:border-0 $cls"
    tbody(
      (List[Attr[M]](_class := ClassNames(classes), attribute("data-slot", "table-body")) ++ attrs)*
    )(content*)

object TableFooter:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"border-t bg-muted/50 text-label [&>tr]:last:border-b-0 $cls"
    tfoot(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "table-footer")
      ) ++ attrs)*
    )(content*)

object TableRow:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes =
      s"border-b transition-colors hover:bg-muted/50 has-aria-expanded:bg-muted/50 " +
        s"data-[state=selected]:bg-muted $cls"
    tr(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "table-row")
      ) ++ attrs)*
    )(content*)

object TableHead:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes =
      s"h-10 px-2 text-left align-middle text-label whitespace-nowrap text-foreground " +
        s"[&:has([role=checkbox])]:pr-0 [&>[role=checkbox]]:translate-y-[2px] $cls"
    th(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "table-head")
      ) ++ attrs)*
    )(content*)

object TableCell:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes =
      s"p-2 align-middle whitespace-nowrap [&:has([role=checkbox])]:pr-0 " +
        s"[&>[role=checkbox]]:translate-y-[2px] $cls"
    td(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "table-cell")
      ) ++ attrs)*
    )(content*)

object TableCaption:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"mt-4 text-body text-muted-foreground $cls"
    caption(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "table-caption")
      ) ++ attrs)*
    )(content*)
