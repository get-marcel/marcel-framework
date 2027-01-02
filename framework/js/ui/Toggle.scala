package marcel.ui

import marcel.ui.Internal.boolAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum ToggleVariant:
  case Default, Outline
  def wire: String = this match
    case ToggleVariant.Default => "default"
    case ToggleVariant.Outline => "outline"

enum ToggleSize:
  case Default, Sm, Lg
  def wire: String = this match
    case ToggleSize.Default => "default"
    case ToggleSize.Sm => "sm"
    case ToggleSize.Lg => "lg"

/** shadcn Toggle (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference: shadcn
  * uses Radix Toggle (state-driven `data-state="on"|"off"`); we set `data-state` ourselves from the
  * `pressed` Boolean (no state machine needed).
  *
  * ```scala
  * Toggle(pressed = m.bold, onClick = Some(Msg.ToggleBold))(text("B"))
  * ```
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object Toggle:
  private val base =
    "inline-flex items-center justify-center gap-2 rounded-md text-label " +
      "whitespace-nowrap transition-[color,box-shadow] outline-none " +
      "hover:bg-muted hover:text-muted-foreground " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:pointer-events-none disabled:opacity-50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "data-[state=on]:bg-accent data-[state=on]:text-accent-foreground " +
      "dark:aria-invalid:ring-destructive/40 " +
      "[&_svg]:pointer-events-none [&_svg]:shrink-0 " +
      "[&_svg:not([class*='size-'])]:size-4"

  private def variantClass(v: ToggleVariant): String = v match
    case ToggleVariant.Default => "bg-transparent"
    case ToggleVariant.Outline =>
      "border border-input bg-transparent shadow-xs"

  private def sizeClass(s: ToggleSize): String = s match
    case ToggleSize.Default => "h-9 min-w-9 px-2"
    case ToggleSize.Sm => "h-8 min-w-8 px-1.5"
    case ToggleSize.Lg => "h-10 min-w-10 px-2.5"

  def apply[M](
      pressed: Boolean = false,
      variant: ToggleVariant = ToggleVariant.Default,
      size: ToggleSize = ToggleSize.Default,
      disabled: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base ${variantClass(variant)} ${sizeClass(size)} $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := "button",
        attribute("data-slot", "toggle"),
        attribute("data-state", if pressed then "on" else "off"),
        attribute("data-variant", variant.wire),
        attribute("data-size", size.wire),
        attribute("aria-pressed", if pressed then "true" else "false")
      ) ++
        boolAttr(disabled, "disabled") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    button(built*)(content*)
