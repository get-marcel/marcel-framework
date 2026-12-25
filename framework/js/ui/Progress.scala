package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn Progress (v4 — new-york-v4 registry, fetched 2026-05-13). Verbatim classes. shadcn moved
  * the outer track from `bg-secondary` to `bg-primary/20` (more on-brand). `value` is 0-100
  * (clamped).
  */
object Progress:
  private val baseOuter = "relative h-2 w-full overflow-hidden rounded-full bg-primary/20"
  private val baseInner = "h-full w-full flex-1 bg-primary transition-all"

  def apply[M](
      value: Double = 0.0,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val pct = math.max(0.0, math.min(100.0, value))
    val translateX = -(100.0 - pct)
    val classes = s"$baseOuter $cls"
    val outerAttrs: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        attribute("data-slot", "progress"),
        attribute("role", "progressbar"),
        attribute("aria-valuemin", "0"),
        attribute("aria-valuemax", "100"),
        attribute("aria-valuenow", f"$pct%.0f")
      ) ++ attrs
    div(outerAttrs*)(
      div(
        _class := baseInner,
        attribute("data-slot", "progress-indicator"),
        attribute("style", s"transform: translateX($translateX%)")
      )()
    )
