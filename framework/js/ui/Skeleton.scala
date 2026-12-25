package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn Skeleton (v4 — new-york-v4 registry, fetched 2026-05-13). Verbatim. shadcn moved from
  * `bg-muted` to `bg-accent` for a slightly more visible pulse. Size with `cls` (e.g. `cls = "h-4
  * w-32"`).
  */
object Skeleton:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"animate-pulse rounded-md bg-accent $cls"
    div(
      (List[Attr[M]](_class := ClassNames(classes), attribute("data-slot", "skeleton")) ++ attrs)*
    )()
