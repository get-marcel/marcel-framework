package marcel.ui

import marcel.ui.Internal.boolAttr
import tyrian.*
import tyrian.Html.*

/** shadcn Accordion (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference:
  * shadcn uses Radix Accordion with state-driven `data-state`; we use native `<details>` /
  * `<summary>` so the browser owns open/closed per item.
  *
  * ```scala
  * Accordion()(
  *   AccordionItem(defaultOpen = true)(
  *     AccordionTrigger()(text("How does Marcel work?")),
  *     AccordionContent()(text("Event-sourced, log-as-truth, …"))
  *   ),
  *   AccordionItem()(
  *     AccordionTrigger()(text("Where do apps live?")),
  *     AccordionContent()(text("~/.marcel/marcel-apps/<uuid>/"))
  *   )
  * )
  * ```
  */
object Accordion:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"w-full $cls"
    div(
      (List[Attr[M]](_class := ClassNames(classes), attribute("data-slot", "accordion")) ++ attrs)*
    )(content*)

object AccordionItem:
  def apply[M](
      defaultOpen: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"border-b last:border-b-0 $cls"
    val built: List[Attr[M]] =
      List(_class := ClassNames(classes), attribute("data-slot", "accordion-item")) ++
        boolAttr(defaultOpen, "open") ++
        attrs
    tag("details")(built*)(content*)

object AccordionTrigger:
  private val base =
    "flex flex-1 items-start justify-between gap-4 rounded-md py-4 text-left text-label " +
      "transition-all outline-none cursor-pointer hover:underline " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:pointer-events-none disabled:opacity-50 " +
      "[&::-webkit-details-marker]:hidden"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    tag("summary")(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "accordion-trigger")
      ) ++ attrs)*
    )(content*)

object AccordionContent:
  private val base = "overflow-hidden text-body"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val outerClasses = base
    val innerClasses = s"pt-0 pb-4 $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(outerClasses),
        attribute("data-slot", "accordion-content")
      ) ++ attrs)*
    )(div(_class := ClassNames(innerClasses))(content*))
