package marcel.ui

import marcel.ui.Internal.{boolAttr, nonEmptyAttr}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum ButtonVariant:
  case Default, Destructive, Outline, Secondary, Ghost, Link
  def wire: String = this match
    case ButtonVariant.Default => "default"
    case ButtonVariant.Destructive => "destructive"
    case ButtonVariant.Outline => "outline"
    case ButtonVariant.Secondary => "secondary"
    case ButtonVariant.Ghost => "ghost"
    case ButtonVariant.Link => "link"

enum ButtonSize:
  case Default, Xs, Sm, Lg, Icon, IconXs, IconSm, IconLg
  def wire: String = this match
    case ButtonSize.Default => "default"
    case ButtonSize.Xs => "xs"
    case ButtonSize.Sm => "sm"
    case ButtonSize.Lg => "lg"
    case ButtonSize.Icon => "icon"
    case ButtonSize.IconXs => "icon-xs"
    case ButtonSize.IconSm => "icon-sm"
    case ButtonSize.IconLg => "icon-lg"

enum ButtonType:
  case Button, Submit, Reset
  def wire: String = this match
    case ButtonType.Button => "button"
    case ButtonType.Submit => "submit"
    case ButtonType.Reset => "reset"

/** A native `<button>`. `disabled = true` sets the native `disabled` attribute, so clicks are
  * ignored. For a "visually disabled" look that still dispatches clicks (recommended), leave
  * `disabled = false` and style through `cls`. `busy = true` is for a button whose command is on
  * its way: it ignores clicks and sets `aria-busy` and `aria-disabled`, but keeps the keyboard
  * focus, which `disabled` would lose. Pass the command's pending state to it (see
  * `FormUi.submitButton`); it wins over `disabled`. Navigation that looks like a button uses
  * `ButtonLink`.
  *
  * ```scala
  * Button(variant = ButtonVariant.Outline, onClick = Some(Msg.CancelClicked))(text("Cancel"))
  * Button(
  *   variant = ButtonVariant.Destructive,
  *   busy = m.remove.pending,
  *   onClick = Some(Msg.RemoveClicked)
  * )(text("Delete"))
  * ```
  */
object Button:
  private val busyAttributes = List("aria-busy" -> "true", "aria-disabled" -> "true")

  private[marcel] val busySelector: String =
    busyAttributes.map((name, value) => s"[$name='$value']").mkString("button", "", "")

  private[ui] val base: String =
    "inline-flex shrink-0 items-center justify-center gap-2 rounded-md text-label " +
      "whitespace-nowrap transition-all outline-none focus-visible:border-ring " +
      "focus-visible:ring-[3px] focus-visible:ring-ring/50 disabled:pointer-events-none " +
      "disabled:opacity-50 aria-disabled:cursor-default aria-disabled:opacity-50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "dark:aria-invalid:ring-destructive/40 [&_svg]:pointer-events-none [&_svg]:shrink-0 " +
      "[&_svg:not([class*='size-'])]:size-4"

  private[ui] def variantClass(v: ButtonVariant): String = v match
    case ButtonVariant.Default =>
      "bg-primary text-primary-foreground hover:bg-primary/90"
    case ButtonVariant.Destructive =>
      "bg-destructive text-destructive-foreground hover:bg-destructive/90 " +
        "dark:focus-visible:ring-destructive/40"
    case ButtonVariant.Outline =>
      "border bg-background shadow-xs hover:bg-accent hover:text-accent-foreground " +
        "dark:border-input dark:bg-input/30 dark:hover:bg-input/50"
    case ButtonVariant.Secondary =>
      "bg-secondary text-secondary-foreground hover:bg-secondary/80"
    case ButtonVariant.Ghost =>
      "hover:bg-accent hover:text-accent-foreground dark:hover:bg-accent/50"
    case ButtonVariant.Link =>
      "text-primary underline-offset-4 hover:underline"

  private[ui] def sizeClass(s: ButtonSize): String = s match
    case ButtonSize.Default => "h-9 px-4 py-2 has-[>svg]:px-3"
    case ButtonSize.Xs =>
      "h-6 rounded-md px-2 has-[>svg]:px-1.5"
    case ButtonSize.Sm => "h-8 rounded-md px-3 has-[>svg]:px-2.5"
    case ButtonSize.Lg => "h-10 rounded-md px-6 has-[>svg]:px-4"
    case ButtonSize.Icon => "size-9"
    case ButtonSize.IconXs =>
      "size-6 rounded-md"
    case ButtonSize.IconSm => "size-8"
    case ButtonSize.IconLg => "size-10"

  private[ui] def classes(variant: ButtonVariant, size: ButtonSize, cls: String): String =
    ClassNames(s"$base ${variantClass(variant)} ${sizeClass(size)} $cls")

  def apply[M](
      variant: ButtonVariant = ButtonVariant.Default,
      size: ButtonSize = ButtonSize.Default,
      buttonType: ButtonType = ButtonType.Button,
      disabled: Boolean = false,
      busy: Boolean = false,
      elemId: String = "",
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val built: List[Attr[M]] =
      List(
        _class := classes(variant, size, cls),
        `type` := buttonType.wire,
        attribute("data-slot", "button"),
        attribute("data-variant", variant.wire),
        attribute("data-size", size.wire)
      ) ++
        nonEmptyAttr(elemId)(id := _) ++
        boolAttr(disabled && !busy, "disabled") ++
        (if busy then busyAttributes.map(attribute(_, _)) else Nil) ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    button(built*)(content*)
