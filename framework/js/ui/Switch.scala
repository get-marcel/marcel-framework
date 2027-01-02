package marcel.ui

import marcel.ui.Internal.{boolAttr, nonEmptyAttr}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum SwitchSize:
  case Default, Sm
  def wire: String = this match
    case SwitchSize.Default => "default"
    case SwitchSize.Sm => "sm"

/** shadcn Switch (v4 — new-york-v4 registry, fetched 2026-05-13). Same `<button role="switch">`
  * approach (no Radix needed for the static markup; we set `data-state` ourselves based on
  * `checked`).
  *
  * State is external: pass `checked = model.someFlag` and emit `Msg.Toggle` via `onClick`. Adds a
  * `size: SwitchSize` param (Default / Sm) matching upstream's data-size variants.
  *
  * ```scala
  * div(_class := "flex items-center gap-2")(
  *   Switch(checked = m.isPublic, elemId = "is-public", onClick = Some(Msg.PublicToggled)),
  *   Label(htmlFor = "is-public")(text("Public"))
  * )
  * ```
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object Switch:
  private val base =
    "peer group/switch inline-flex shrink-0 items-center rounded-full border " +
      "border-transparent shadow-xs transition-all outline-none cursor-pointer " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:cursor-not-allowed disabled:opacity-50 " +
      "data-[size=default]:h-[1.15rem] data-[size=default]:w-8 " +
      "data-[size=sm]:h-3.5 data-[size=sm]:w-6 " +
      "data-[state=checked]:bg-primary data-[state=unchecked]:bg-input " +
      "dark:data-[state=unchecked]:bg-input/80"

  private val thumb =
    "pointer-events-none block rounded-full bg-background ring-0 transition-transform " +
      "group-data-[size=default]/switch:size-4 group-data-[size=sm]/switch:size-3 " +
      "data-[state=checked]:translate-x-[calc(100%-2px)] " +
      "data-[state=unchecked]:translate-x-0 " +
      "dark:data-[state=checked]:bg-primary-foreground " +
      "dark:data-[state=unchecked]:bg-foreground"

  def apply[M](
      checked: Boolean = false,
      size: SwitchSize = SwitchSize.Default,
      disabled: Boolean = false,
      elemId: String = "",
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val state = if checked then "checked" else "unchecked"
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := "button",
        attribute("data-slot", "switch"),
        attribute("data-size", size.wire),
        attribute("data-state", state),
        attribute("role", "switch"),
        attribute("aria-checked", if checked then "true" else "false")
      ) ++
        nonEmptyAttr(elemId)(id := _) ++
        boolAttr(disabled, "disabled") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    button(built*)(
      span(
        _class := thumb,
        attribute("data-slot", "switch-thumb"),
        attribute("data-state", state)
      )()
    )
