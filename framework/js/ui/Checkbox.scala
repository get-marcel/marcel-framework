package marcel.ui

import marcel.ui.Internal.{boolAttr, boolProp, hasNativeFeedback, nonEmptyAttr, withNativeFeedback}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Native checkbox. Pass `checked` and `onClick` when the page owns the selection. The input sits
  * in a `display: contents` wrapper. Once the browser rejects a required checkbox, the wrapper
  * shows a translated error, linked to the input and placed after any enclosing label. Checking the
  * box clears it. An `invalid` listener in `attrs` owns the feedback instead.
  *
  * ```scala
  * label(_class := "flex items-center gap-2")(
  *   Checkbox(checked = m.wantsUpdates, onClick = Some(Msg.UpdatesToggled)),
  *   text("Email me updates")
  * )
  * ```
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object Checkbox:
  private val base =
    "peer size-4 shrink-0 rounded-[4px] border border-input shadow-xs transition-shadow " +
      "outline-none focus-visible:border-ring focus-visible:ring-[3px] " +
      "focus-visible:ring-ring/50 disabled:cursor-not-allowed disabled:opacity-50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "dark:bg-input/30 dark:aria-invalid:ring-destructive/40 accent-primary"

  def apply[M](
      name: String = "",
      elemId: String = "",
      checked: Boolean = false,
      disabled: Boolean = false,
      required: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    withNativeFeedback(
      render(name, elemId, checked, disabled, required, cls, onClick, attrs),
      required,
      attrs,
      isPeer = true
    )

  private[ui] def render[M](
      name: String,
      elemId: String,
      checked: Boolean,
      disabled: Boolean,
      required: Boolean,
      cls: String,
      onClick: Option[M],
      attrs: List[Attr[M]]
  ): Html[M] =
    val classes = s"$base $cls"
    val isObserved = hasNativeFeedback(required, attrs)
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := "checkbox",
        attribute("data-slot", "checkbox")
      ) ++
        nonEmptyAttr(name)(Html.name := _) ++
        nonEmptyAttr(elemId)(id := _) ++
        boolProp(checked, "checked") ++
        boolAttr(isObserved, "data-marcel-checked", checked.toString) ++
        boolAttr(disabled, "disabled") ++
        boolAttr(required, "required") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    input(built*)
