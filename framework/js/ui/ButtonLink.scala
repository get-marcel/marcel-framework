package marcel.ui

import marcel.page.{Link, LinkTarget}
import tyrian.*

/** An anchor to `to` that looks like a `Button` with the same `variant` and `size`.
  *
  * ```scala
  * ButtonLink(AppRoutes.table.urlFor[Page.Orders], ButtonVariant.Outline, ButtonSize.Sm)(
  *   text("All orders")
  * )
  * ```
  */
object ButtonLink:
  def apply[M, Target](
      to: Target,
      variant: ButtonVariant = ButtonVariant.Default,
      size: ButtonSize = ButtonSize.Default
  )(content: Elem[M]*)(using LinkTarget[Target]): Html[M] =
    Link(to, Button.classes(variant, size, ""))(content*)
