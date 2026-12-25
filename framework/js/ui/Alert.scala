package marcel.ui

import tyrian.*
import tyrian.Html.*

enum AlertVariant:
  case Default, Destructive
  def wire: String = this match
    case AlertVariant.Default => "default"
    case AlertVariant.Destructive => "destructive"

/** shadcn Alert (v4 — new-york-v4 registry, fetched 2026-05-13). All sub-components are `<div>`
  * (shadcn dropped the `<h5>` tag for AlertTitle). The base uses CSS grid: when an `<svg>` is the
  * first child, it becomes the first column (icon spot); otherwise the layout collapses to
  * single-column.
  */
object Alert:
  private val base =
    "relative grid w-full grid-cols-[0_1fr] items-start gap-y-0.5 rounded-lg border " +
      "px-4 py-3 text-body has-[>svg]:grid-cols-[calc(var(--spacing)*4)_1fr] " +
      "has-[>svg]:gap-x-3 [&>svg]:size-4 [&>svg]:translate-y-0.5 [&>svg]:text-current"

  private def variantClass(v: AlertVariant): String = v match
    case AlertVariant.Default => "bg-card text-card-foreground"
    case AlertVariant.Destructive =>
      "bg-card text-destructive " +
        "*:data-[slot=alert-description]:text-destructive/90 " +
        "[&>svg]:text-current"

  def apply[M](
      variant: AlertVariant = AlertVariant.Default,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base ${variantClass(variant)} $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert"),
        attribute("data-variant", variant.wire),
        attribute("role", "alert")
      ) ++ attrs)*
    )(content*)

object AlertTitle:
  private val base = "col-start-2 line-clamp-1 min-h-4 text-label"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert-title")
      ) ++ attrs)*
    )(content*)

object AlertDescription:
  private val base =
    "col-start-2 grid justify-items-start gap-1 text-body text-muted-foreground"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert-description")
      ) ++ attrs)*
    )(content*)
