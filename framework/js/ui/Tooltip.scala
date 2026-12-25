package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn Tooltip (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference: shadcn
  * uses Radix Tooltip (Portal + state-driven open). We use CSS-only `group-hover` /
  * `group-focus-within` so there's no state to track per page. Tooltip content classes mirror the
  * upstream closed-state look (bg-foreground, text-background, etc.).
  *
  * ```scala
  * Tooltip(content = "Save the form")(
  *   Button(size = ButtonSize.IconSm, attrs = List(attribute("aria-label", "Save")))(text("💾"))
  * )
  * ```
  *
  * Caveats: no touch-device behavior (no hover); no delay; content is always in DOM. For
  * controlled-open / rich content use `HoverCard` (CSS-only too) or `Popover` (state-driven).
  */
object Tooltip:
  private def positionClass(s: Side): String = s match
    case Side.Top => "bottom-full left-1/2 -translate-x-1/2 mb-2"
    case Side.Bottom => "top-full left-1/2 -translate-x-1/2 mt-2"
    case Side.Left => "right-full top-1/2 -translate-y-1/2 mr-2"
    case Side.Right => "left-full top-1/2 -translate-y-1/2 ml-2"

  private val contentBase =
    "absolute z-50 w-fit rounded-md bg-foreground px-3 py-1.5 text-caption text-balance " +
      "text-background opacity-0 invisible " +
      "group-hover:opacity-100 group-hover:visible " +
      "group-focus-within:opacity-100 group-focus-within:visible " +
      "transition pointer-events-none"

  def apply[M](
      content: String,
      side: Side = Side.Top,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(trigger: Elem[M]*): Html[M] =
    val tooltipClasses = s"$contentBase ${positionClass(side)} $cls"
    div(
      (List[Attr[M]](
        _class := "group relative inline-flex",
        attribute("data-slot", "tooltip")
      ) ++ attrs)*
    )(
      (trigger :+ div(
        _class := ClassNames(tooltipClasses),
        attribute("data-slot", "tooltip-content"),
        attribute("role", "tooltip")
      )(text(content)))*
    )
