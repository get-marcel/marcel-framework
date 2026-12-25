package marcel.ui

import tyrian.*
import tyrian.Html.*

/** shadcn AlertDialog (v4 — new-york-v4 registry, fetched 2026-05-13). Same architecture difference
  * as `Dialog` (state-as-prop instead of Radix). Like Dialog but **cannot be dismissed by clicking
  * the backdrop** — `role="alertdialog"` flags it as a destructive-confirm.
  *
  * ```scala
  * if m.deleteOpen then
  *   AlertDialog()(
  *     AlertDialogContent()(
  *       AlertDialogHeader()(
  *         AlertDialogTitle()(text("Delete project?")),
  *         AlertDialogDescription()(
  *           text("This will permanently remove Project Alpha and all its data.")
  *         )
  *       ),
  *       AlertDialogFooter()(
  *         AlertDialogCancel(onClick = Some(Msg.CancelDelete))(text("Cancel")),
  *         AlertDialogAction(onClick = Some(Msg.ConfirmDelete))(text("Delete"))
  *       )
  *     )
  *   )
  * else Html.empty
  * ```
  */
object AlertDialog:
  def apply[M](cls: String = "")(content: Elem[M]*): Html[M] =
    div(_class := ClassNames(cls), attribute("data-slot", "alert-dialog"))(
      // Static backdrop — NOT clickable to close.
      div(
        _class := "fixed inset-0 z-50 bg-black/50 animate-fade-in",
        attribute("data-slot", "alert-dialog-overlay")
      )(),
      // Centering layer (click-through) + content (catches clicks).
      div(_class := "fixed inset-0 z-50 grid place-items-center p-4 pointer-events-none")(
        content*
      )
    )

object AlertDialogContent:
  private val base =
    "relative grid w-full max-w-[calc(100%-2rem)] gap-4 rounded-lg border bg-background " +
      "p-6 shadow-lg duration-200 pointer-events-auto animate-fade-zoom-in sm:max-w-lg"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert-dialog-content"),
        attribute("role", "alertdialog"),
        attribute("aria-modal", "true")
      ) ++ attrs)*
    )(content*)

object AlertDialogHeader:
  private val base = "flex flex-col gap-2 text-center sm:text-left"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert-dialog-header")
      ) ++ attrs)*
    )(content*)

object AlertDialogFooter:
  private val base = "flex flex-col-reverse gap-2 sm:flex-row sm:justify-end"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert-dialog-footer")
      ) ++ attrs)*
    )(content*)

object AlertDialogTitle:
  private val base = "text-section"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    h2(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert-dialog-title")
      ) ++ attrs)*
    )(content*)

object AlertDialogDescription:
  private val base = "text-body text-muted-foreground"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    p(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "alert-dialog-description")
      ) ++ attrs)*
    )(content*)

object AlertDialogAction:
  def apply[M](
      onClick: Option[M] = None,
      variant: ButtonVariant = ButtonVariant.Default,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    Button(
      variant = variant,
      onClick = onClick,
      cls = cls,
      attrs = attrs ++ List(attribute("data-slot", "alert-dialog-action"))
    )(content*)

object AlertDialogCancel:
  def apply[M](
      onClick: Option[M] = None,
      variant: ButtonVariant = ButtonVariant.Outline,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    Button(
      variant = variant,
      onClick = onClick,
      cls = cls,
      attrs = attrs ++ List(attribute("data-slot", "alert-dialog-cancel"))
    )(content*)
