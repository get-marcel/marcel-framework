# Dialog

Public API: `Dialog`, `DialogContent`, `DialogHeader`, `DialogTitle`, `DialogDescription`, `DialogFooter`.

Source of truth: `framework/js/ui/Dialog.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Dialog (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture differs from shadcn
upstream: we render conditionally based on a page-Model `Boolean` (state-as-prop) instead of
Radix `Dialog.Root` + `Trigger`.

```scala
if m.confirmOpen then
  Dialog(onClose = Msg.CancelConfirm)(
    DialogContent()(
      DialogHeader()(
        DialogTitle()(text("Delete project?")),
        DialogDescription()(text("This action cannot be undone."))
      ),
      DialogFooter()(
        Button(variant = ButtonVariant.Outline, onClick = Some(Msg.CancelConfirm))(
          text("Cancel")
        ),
        Button(variant = ButtonVariant.Destructive, onClick = Some(Msg.ConfirmDelete))(
          text("Delete")
        )
      )
    )
  )
else Html.empty
```

Backdrop click and explicit buttons drive `onClose`; for Escape, return
`DialogShell.escapeKey(m.confirmOpen, Msg.CancelConfirm)` from the page's `subscriptions`. No
focus trap: Tab can reach the background.
