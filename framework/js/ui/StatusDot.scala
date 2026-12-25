package marcel.ui

import tyrian.*
import tyrian.Html.*

enum StatusDotColor:
  case Default, Success, Warning, Error, Info, Muted

/** Small colored dot for status indicators (online/offline/pending/syncing/...). Inline by default
  * — pair with a label inside a flex container:
  *
  * ```scala
  * div(_class := "flex items-center gap-2")(
  *   StatusDot(color = StatusDotColor.Success),
  *   span()(text("Online"))
  * )
  * ```
  *
  * `pulse = true` adds `animate-pulse` for live/syncing states.
  */
object StatusDot:
  private def colorClass(c: StatusDotColor): String = c match
    case StatusDotColor.Default => "bg-foreground"
    case StatusDotColor.Success => "bg-success"
    case StatusDotColor.Warning => "bg-warning"
    case StatusDotColor.Error => "bg-destructive"
    case StatusDotColor.Info => "bg-info"
    case StatusDotColor.Muted => "bg-muted-foreground"

  def apply[M](
      color: StatusDotColor = StatusDotColor.Default,
      pulse: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val animClass = if pulse then "animate-pulse" else ""
    val classes =
      s"inline-block h-2 w-2 rounded-full shrink-0 ${colorClass(color)} $animClass $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("role", "status"),
        attribute("aria-hidden", "true")
      ) ++ attrs)*
    )()
