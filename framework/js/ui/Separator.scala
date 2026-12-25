package marcel.ui

import tyrian.*
import tyrian.Html.*

enum SeparatorOrientation:
  case Horizontal, Vertical
  def wire: String = this match
    case SeparatorOrientation.Horizontal => "horizontal"
    case SeparatorOrientation.Vertical => "vertical"

/** shadcn Separator (v4 — new-york-v4 registry, fetched 2026-05-13). Single class string driven by
  * `data-orientation`. shadcn's `decorative` prop (Radix `aria-hidden` toggle) defaults to true
  * upstream and is implicit here — we don't expose it.
  */
object Separator:
  private val base =
    "shrink-0 bg-border " +
      "data-[orientation=horizontal]:h-px data-[orientation=horizontal]:w-full " +
      "data-[orientation=vertical]:h-full data-[orientation=vertical]:w-px"

  def apply[M](
      orientation: SeparatorOrientation = SeparatorOrientation.Horizontal,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        attribute("data-slot", "separator"),
        attribute("data-orientation", orientation.wire),
        attribute("role", "none"),
        attribute("aria-orientation", orientation.wire)
      ) ++ attrs
    div(built*)()
