package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn ToggleGroup (v4 — new-york-v4 registry, fetched 2026-05-13). Wraps multiple toggle
  * buttons. shadcn uses React Context to propagate variant/size/spacing to children — we don't have
  * Context in Tyrian, so each `ToggleGroupItem` carries its own variant/size (and naturally falls
  * through to whatever the parent visually communicates).
  *
  * The shadcn `spacing` prop (with `data-[spacing=0]:first:rounded-l-md ...` for connected
  * pill-groups) is deferred — not common in domain tools. If needed, pass `cls = "..."` on items
  * directly.
  *
  * ```scala
  * ToggleGroup()(
  *   ToggleGroupItem(pressed = m.bold, onClick = Some(Msg.ToggleBold))(text("B")),
  *   ToggleGroupItem(pressed = m.italic, onClick = Some(Msg.ToggleItalic))(text("I")),
  *   ToggleGroupItem(pressed = m.underline, onClick = Some(Msg.ToggleUnderline))(text("U"))
  * )
  * ```
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object ToggleGroup:
  private val base =
    "group/toggle-group flex w-fit items-center gap-1 rounded-md"

  def apply[M](
      variant: ToggleVariant = ToggleVariant.Default,
      size: ToggleSize = ToggleSize.Default,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "toggle-group"),
        attribute("data-variant", variant.wire),
        attribute("data-size", size.wire),
        attribute("role", "group")
      ) ++ attrs)*
    )(content*)

/** Same styling as `Toggle`; lives inside `ToggleGroup`. Variants/sizes/pressed handled
  * identically. shadcn upstream propagates variant/size from the group via React Context — we
  * require each item to set its own (or rely on the parent's `data-*` attrs for siblings-only
  * selectors).
  */
object ToggleGroupItem:
  def apply[M](
      pressed: Boolean = false,
      variant: ToggleVariant = ToggleVariant.Default,
      size: ToggleSize = ToggleSize.Default,
      disabled: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val extraCls = "w-auto shrink-0 focus:z-10 focus-visible:z-10"
    val combinedCls = s"$extraCls $cls"
    Toggle(
      pressed,
      variant,
      size,
      disabled,
      combinedCls,
      onClick,
      attrs ++ List(attribute("data-slot", "toggle-group-item"))
    )(content*)
