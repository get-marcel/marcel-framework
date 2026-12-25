package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn HoverCard (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference:
  * shadcn uses Radix HoverCard (state + delays). We use CSS-only `group-hover` /
  * `group-focus-within` for richer content than Tooltip. Closed-state classes mirror upstream
  * (`w-64`, `bg-popover`, etc.).
  *
  * ```scala
  * HoverCard()(
  *   HoverCardTrigger()(
  *     Link(AppRoutes.table.urlFor[Page.UserProfile](u.id), "underline")(text(u.name))
  *   ),
  *   HoverCardContent(side = Side.Bottom)(
  *     div(_class := "flex items-center gap-3")(
  *       Avatar()(AvatarFallback()(text(u.initials))),
  *       div()(
  *         div(_class := "text-label")(text(u.name)),
  *         div(_class := "text-body text-muted-foreground")(text(u.email))
  *       )
  *     )
  *   )
  * )
  * ```
  *
  * Caveats: content always in DOM (just hidden); no touch behavior; no open delay. For
  * controlled-open or delay, use `Popover` with explicit state.
  */
object HoverCard:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"group relative inline-block $cls"
    div(
      (List[Attr[M]](_class := ClassNames(classes), attribute("data-slot", "hover-card")) ++ attrs)*
    )(content*)

object HoverCardTrigger:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = cls.trim
    val built: List[Attr[M]] =
      (if classes.nonEmpty then List[Attr[M]](_class := ClassNames(classes)) else Nil) ++
        List(attribute("data-slot", "hover-card-trigger")) ++ attrs
    span(built*)(content*)

object HoverCardContent:
  private def positionClass(s: Side): String = s match
    case Side.Top => "bottom-full left-1/2 -translate-x-1/2 mb-2"
    case Side.Bottom => "top-full left-1/2 -translate-x-1/2 mt-2"
    case Side.Left => "right-full top-1/2 -translate-y-1/2 mr-2"
    case Side.Right => "left-full top-1/2 -translate-y-1/2 ml-2"

  private val base =
    "absolute z-50 w-64 max-h-[80vh] overflow-y-auto rounded-md border bg-popover p-4 " +
      "text-popover-foreground shadow-md outline-hidden opacity-0 invisible " +
      "group-hover:opacity-100 group-hover:visible " +
      "group-focus-within:opacity-100 group-focus-within:visible " +
      "transition pointer-events-none group-hover:pointer-events-auto"

  def apply[M](
      side: Side = Side.Bottom,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base ${positionClass(side)} $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "hover-card-content")
      ) ++ attrs)*
    )(content*)
