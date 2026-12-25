package marcel.ui

import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn Dialog (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture differs from shadcn
  * upstream: we render conditionally based on a page-Model `Boolean` (state-as-prop) instead of
  * Radix `Dialog.Root` + `Trigger`.
  *
  * ```scala
  * if m.confirmOpen then
  *   Dialog(onClose = Msg.CancelConfirm)(
  *     DialogContent()(
  *       DialogHeader()(
  *         DialogTitle()(text("Delete project?")),
  *         DialogDescription()(text("This action cannot be undone."))
  *       ),
  *       DialogFooter()(
  *         Button(variant = ButtonVariant.Outline, onClick = Some(Msg.CancelConfirm))(
  *           text("Cancel")
  *         ),
  *         Button(variant = ButtonVariant.Destructive, onClick = Some(Msg.ConfirmDelete))(
  *           text("Delete")
  *         )
  *       )
  *     )
  *   )
  * else Html.empty
  * ```
  *
  * Backdrop click and explicit buttons drive `onClose`; for Escape, return
  * `DialogShell.escapeKey(m.confirmOpen, Msg.CancelConfirm)` from the page's `subscriptions`. No
  * focus trap: Tab can reach the background.
  */
object Dialog:
  def apply[M](onClose: M, cls: String = "")(content: Elem[M]*): Html[M] =
    div(_class := ClassNames(cls), attribute("data-slot", "dialog"))(
      // Overlay (DialogOverlay) — clickable to close.
      div(
        _class :=
          "fixed inset-0 z-50 bg-black/50 animate-fade-in",
        attribute("data-slot", "dialog-overlay"),
        Html.onClick(onClose)
      )(),
      // Centering layer (click-through) + content (catches clicks).
      div(
        _class := "fixed inset-0 z-50 grid place-items-center p-4 pointer-events-none"
      )(content*)
    )

object DialogContent:
  private val base =
    "relative grid w-full max-w-[calc(100%-2rem)] gap-4 rounded-lg border bg-background " +
      "p-6 shadow-lg duration-200 outline-none pointer-events-auto animate-fade-zoom-in " +
      "sm:max-w-lg"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        attribute("data-slot", "dialog-content"),
        attribute("role", "dialog"),
        attribute("aria-modal", "true")
      ) ++ attrs
    div(built*)(content*)

object DialogHeader:
  private val base = "flex flex-col gap-2 text-center sm:text-left"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "dialog-header")
      ) ++ attrs)*
    )(content*)

object DialogTitle:
  private val base = "text-section"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    h2(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "dialog-title")
      ) ++ attrs)*
    )(content*)

object DialogDescription:
  private val base = "text-body text-muted-foreground"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    p(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "dialog-description")
      ) ++ attrs)*
    )(content*)

object DialogFooter:
  private val base = "flex flex-col-reverse gap-2 sm:flex-row sm:justify-end"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "dialog-footer")
      ) ++ attrs)*
    )(content*)
