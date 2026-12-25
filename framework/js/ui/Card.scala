package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn Card (v4 — new-york-v4 registry, fetched 2026-05-13). All sub-components render as
  * `<div>` (shadcn dropped the semantic h3/p tags for Title/Description). New: `CardAction`.
  *
  * ```scala
  * Card()(
  *   CardHeader()(
  *     CardTitle()(text("Project")),
  *     CardDescription()(text("A short blurb.")),
  *     CardAction()(Button(variant = ButtonVariant.Outline)(text("Edit")))
  *   ),
  *   CardContent()( /* body */ ),
  *   CardFooter()(Button()(text("Save")))
  * )
  * ```
  */
object Card:
  private val base =
    "flex flex-col gap-6 rounded-xl border bg-card py-6 text-card-foreground shadow-sm"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](_class := ClassNames(classes), attribute("data-slot", "card")) ++ attrs)*
    )(content*)

object CardHeader:
  private val base =
    "@container/card-header grid auto-rows-min grid-rows-[auto_auto] items-start " +
      "gap-2 px-6 has-data-[slot=card-action]:grid-cols-[1fr_auto] [.border-b]:pb-6"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "card-header")
      ) ++ attrs)*
    )(content*)

object CardTitle:
  private val base = "text-section"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](_class := ClassNames(classes), attribute("data-slot", "card-title")) ++ attrs)*
    )(content*)

object CardDescription:
  private val base = "text-body text-muted-foreground"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "card-description")
      ) ++ attrs)*
    )(content*)

/** Action area in the header, e.g. an edit/delete button. Auto-positioned via CSS grid when present
  * (CardHeader switches to a 2-column layout).
  */
object CardAction:
  private val base = "col-start-2 row-span-2 row-start-1 self-start justify-self-end"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "card-action")
      ) ++ attrs)*
    )(content*)

object CardContent:
  private val base = "px-6"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "card-content")
      ) ++ attrs)*
    )(content*)

object CardFooter:
  private val base = "flex items-center px-6 [.border-t]:pt-6"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "card-footer")
      ) ++ attrs)*
    )(content*)
