package marcel.ui

import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Render conditionally on `m.filterOpen`. Wrap the trigger and popover in a `relative` div so the
  * popover anchors to the trigger.
  *
  * ```scala
  * div(_class := "relative inline-block")(
  *   Button(onClick = Some(Msg.ToggleFilter))(text("Filter")),
  *   if m.filterOpen then
  *     Popover(onClose = Msg.CloseFilter)(
  *       PopoverContent()(
  *         div(_class := "flex flex-col gap-3")(
  *           Label()(text("Search")),
  *           Input(m.query, "query", placeholder = "...", onInput = Some(Msg.QueryChanged(_)))
  *         )
  *       )
  *     )
  *   else Html.empty
  * )
  * ```
  */
object Popover:
  def apply[M](
      onClose: M,
      align: Align = Align.End,
      cls: String = ""
  )(content: Elem[M]*): Html[M] =
    div(_class := ClassNames(cls), attribute("data-slot", "popover"))(
      div(_class := "fixed inset-0 z-40", Html.onClick(onClose))(),
      div(
        _class := ClassNames(s"absolute ${align.positionClasses} top-full z-50 mt-2"),
        attribute("data-align", align.wire)
      )(content*)
    )

object PopoverContent:
  private val base =
    "z-50 w-72 max-h-[80vh] overflow-y-auto rounded-md border bg-popover p-4 " +
      "text-popover-foreground shadow-md outline-hidden animate-fade-zoom-in"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "popover-content")
      ) ++ attrs)*
    )(content*)
