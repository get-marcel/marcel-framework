package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn ScrollArea (v4 — new-york-v4 registry, fetched 2026-05-13).
  *
  * Architecture difference from upstream: shadcn renders custom scrollbar tracks/thumbs on top of a
  * Radix-managed scroll viewport (so the bar visuals follow the design system, not OS chrome). That
  * needs JS to read scroll position + drag-to-scroll. We render a plain styled `overflow-auto`
  * wrapper and leave the scrollbars to the browser — pair with `cls = "max-h-72"` to clip and
  * activate scrolling.
  *
  * If you really want custom scrollbar visuals, add `[&::-webkit-scrollbar]:w-2
  * [&::-webkit-scrollbar-thumb]:rounded-full [&::-webkit-scrollbar-thumb]:bg-border` to `cls`.
  *
  * ```scala
  * ScrollArea(cls = "max-h-72 rounded-md border p-4")(
  *   items.map(it => div(_class := "py-1")(text(it)))*
  * )
  * ```
  */
object ScrollArea:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"relative $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "scroll-area")
      ) ++ attrs)*
    )(
      div(
        _class := "size-full overflow-auto rounded-[inherit] transition-[color,box-shadow] " +
          "outline-none focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
          "focus-visible:outline-1",
        attribute("data-slot", "scroll-area-viewport"),
        attribute("tabindex", "0")
      )(content*)
    )
