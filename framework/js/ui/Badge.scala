package marcel.ui

import tyrian.*
import tyrian.Html.*

enum BadgeVariant:
  case Default, Secondary, Destructive, Outline, Ghost, Link
  def wire: String = this match
    case BadgeVariant.Default => "default"
    case BadgeVariant.Secondary => "secondary"
    case BadgeVariant.Destructive => "destructive"
    case BadgeVariant.Outline => "outline"
    case BadgeVariant.Ghost => "ghost"
    case BadgeVariant.Link => "link"

/** shadcn Badge (v4 — new-york-v4 registry, fetched 2026-05-13). Renders as `<span>` (shadcn moved
  * away from `<div>`). 6 variants, including the new Ghost and Link. The `[a&]:hover:` variants
  * only kick in if the Badge is rendered as an anchor — we render `<span>` so those are no-ops
  * here.
  */
object Badge:
  private val base =
    "inline-flex w-fit shrink-0 items-center justify-center gap-1 overflow-hidden " +
      "rounded-full border border-transparent px-2 py-0.5 text-caption " +
      "whitespace-nowrap transition-[color,box-shadow] " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "dark:aria-invalid:ring-destructive/40 " +
      "[&>svg]:pointer-events-none [&>svg]:size-3"

  private def variantClass(v: BadgeVariant): String = v match
    case BadgeVariant.Default =>
      "bg-primary text-primary-foreground [a&]:hover:bg-primary/90"
    case BadgeVariant.Secondary =>
      "bg-secondary text-secondary-foreground [a&]:hover:bg-secondary/90"
    case BadgeVariant.Destructive =>
      "bg-destructive text-destructive-foreground " +
        "dark:focus-visible:ring-destructive/40 " +
        "[a&]:hover:bg-destructive/90"
    case BadgeVariant.Outline =>
      "text-foreground " +
        "[a&]:hover:bg-accent [a&]:hover:text-accent-foreground"
    case BadgeVariant.Ghost =>
      "[a&]:hover:bg-accent [a&]:hover:text-accent-foreground"
    case BadgeVariant.Link =>
      "text-primary underline-offset-4 [a&]:hover:underline"

  def apply[M](
      variant: BadgeVariant = BadgeVariant.Default,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base ${variantClass(variant)} $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "badge"),
        attribute("data-variant", variant.wire)
      ) ++ attrs)*
    )(content*)
