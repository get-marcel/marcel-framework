package marcel.ui

import marcel.ui.Internal.{boolAttr, boolProp, nonEmptyAttr, withNativeFeedback}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Layout for native radios. Radios with the same name and form share one selection and one
  * translated error when the browser rejects the required group.
  *
  * ```scala
  * RadioGroup()(
  *   div(_class := "flex items-center space-x-2")(
  *     RadioGroupItem(groupName = "size", value = "s", elemId = "size-s"),
  *     Label(htmlFor = "size-s")(text("Small"))
  *   ),
  *   div(_class := "flex items-center space-x-2")(
  *     RadioGroupItem(groupName = "size", value = "m", elemId = "size-m"),
  *     Label(htmlFor = "size-m")(text("Medium"))
  *   )
  * )
  * ```
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object RadioGroup:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"grid gap-3 $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "radio-group")
      ) ++ attrs)*
    )(content*)

object RadioGroupItem:
  private val base =
    "aspect-square size-4 shrink-0 rounded-full border border-input text-primary " +
      "shadow-xs transition-[color,box-shadow] outline-none " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:cursor-not-allowed disabled:opacity-50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "dark:bg-input/30 dark:aria-invalid:ring-destructive/40 accent-primary"

  /** The input sits in a `display: contents` wrapper. One item with a `required` attribute speaks
    * for the group, the first the browser validates or else the first, and shows the group's error
    * at the end of the radios' common container, linked to the radios the browser validates.
    * Selecting a radio clears it. A caller `invalid` listener owns that item's feedback instead.
    */
  def apply[M](
      groupName: String,
      value: String,
      elemId: String = "",
      checked: Boolean = false,
      disabled: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := "radio",
        Html.name := groupName,
        Html.value := value,
        attribute("data-slot", "radio-group-item")
      ) ++
        nonEmptyAttr(elemId)(id := _) ++
        boolProp(checked, "checked") ++
        List(attribute("data-marcel-checked", checked.toString)) ++
        boolAttr(disabled, "disabled") ++
        onClick.toList.map(m => Html.onClick(m)) ++
        attrs
    withNativeFeedback(input(built*), isRequired = false, attrs, group = Some(groupName))
