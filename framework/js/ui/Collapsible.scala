package marcel.ui

import marcel.ui.Internal.{boolAttr, nonEmptyAttr}
import tyrian.*
import tyrian.Html.*

/** Single collapsible section. Like a one-item Accordion. Backed by native `<details>` /
  * `<summary>` so the browser owns open/closed state — no Tyrian state needed.
  *
  * ```scala
  * Collapsible(defaultOpen = false)(
  *   CollapsibleTrigger()(text("More options")),
  *   CollapsibleContent()(
  *     div(_class := "space-y-2 pt-2")(
  *       Label()(text("Notes")),
  *       Textarea(Input.Value.empty, "details")
  *     )
  *   )
  * )
  * ```
  *
  * For controlled open state (e.g. animated transitions, programmatic toggle from a button
  * elsewhere on the page), use plain `if m.open then div(...)` conditional render.
  */
object Collapsible:
  def apply[M](
      defaultOpen: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = ClassNames(cls)
    val built: List[Attr[M]] =
      nonEmptyAttr(classes)(_class := _) ++
        List(attribute("data-slot", "collapsible")) ++
        boolAttr(defaultOpen, "open") ++
        attrs
    tag("details")(built*)(content*)

object CollapsibleTrigger:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes =
      s"cursor-pointer select-none [&::-webkit-details-marker]:hidden $cls"
    tag("summary")(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "collapsible-trigger")
      ) ++ attrs)*
    )(content*)

object CollapsibleContent:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = ClassNames(cls)
    val built: List[Attr[M]] =
      nonEmptyAttr(classes)(_class := _) ++
        List(attribute("data-slot", "collapsible-content")) ++ attrs
    div(built*)(content*)
