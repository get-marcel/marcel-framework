package marcel.ui

import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn Sheet (v4 — new-york-v4 registry, fetched 2026-05-13). State-as-prop architecture (no
  * Radix Trigger/Portal — render conditionally on `m.sheetOpen`).
  *
  * The `side` param uses the shared `marcel.ui.Side` enum — same one Tooltip/HoverCard read.
  *
  * ```scala
  * if m.editOpen then
  *   Sheet(side = Side.Right, onClose = Msg.CloseEdit)(
  *     SheetHeader()(
  *       SheetTitle()(text("Edit profile")),
  *       SheetDescription()(text("Update name and avatar."))
  *     ),
  *     div(_class := "px-4 py-4 space-y-4")( /* fields */ ),
  *     SheetFooter()(
  *       Button(onClick = Some(Msg.SaveEdit))(text("Save"))
  *     )
  *   )
  * else Html.empty
  * ```
  */
object Sheet:
  private def sideClasses(s: Side): String = s match
    case Side.Top =>
      "inset-x-0 top-0 h-auto border-b animate-slide-in-from-top"
    case Side.Bottom =>
      "inset-x-0 bottom-0 h-auto border-t animate-slide-in-from-bottom"
    case Side.Left =>
      "inset-y-0 left-0 h-full w-3/4 border-r animate-slide-in-from-left sm:max-w-sm"
    case Side.Right =>
      "inset-y-0 right-0 h-full w-3/4 border-l animate-slide-in-from-right sm:max-w-sm"

  private val baseContent =
    "fixed z-50 flex flex-col gap-4 bg-background shadow-lg transition ease-in-out"

  def apply[M](
      side: Side = Side.Right,
      onClose: M,
      cls: String = ""
  )(content: Elem[M]*): Html[M] =
    val combined = s"$baseContent ${sideClasses(side)} $cls"
    div(_class := "", attribute("data-slot", "sheet"))(
      // backdrop (SheetOverlay)
      div(
        _class := "fixed inset-0 z-50 bg-black/50 animate-fade-in",
        attribute("data-slot", "sheet-overlay"),
        Html.onClick(onClose)
      )(),
      // sheet content
      div(
        _class := ClassNames(combined),
        attribute("data-slot", "sheet-content"),
        attribute("data-side", side.wire),
        attribute("role", "dialog"),
        attribute("aria-modal", "true")
      )(content*)
    )

object SheetHeader:
  private val base = "flex flex-col gap-1.5 p-4"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sheet-header")
      ) ++ attrs)*
    )(content*)

object SheetFooter:
  private val base = "mt-auto flex flex-col gap-2 p-4"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sheet-footer")
      ) ++ attrs)*
    )(content*)

object SheetTitle:
  private val base = "text-section text-foreground"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    h2(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sheet-title")
      ) ++ attrs)*
    )(content*)

object SheetDescription:
  private val base = "text-body text-muted-foreground"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    p(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "sheet-description")
      ) ++ attrs)*
    )(content*)

/** Bag of content children — kept for back-compat from earlier API. shadcn's SheetContent is the
  * outer panel which `Sheet(...)` already renders; this is just a styled inner wrapper.
  */
object SheetContent:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"flex flex-col h-full $cls"
    div((List[Attr[M]](_class := ClassNames(classes)) ++ attrs)*)(content*)
