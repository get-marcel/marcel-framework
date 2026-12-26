# AlertDialog

Public API: `AlertDialog`, `AlertDialogContent`, `AlertDialogHeader`, `AlertDialogFooter`, `AlertDialogTitle`, `AlertDialogDescription`, `AlertDialogAction`, `AlertDialogCancel`.

Source of truth: `framework/js/ui/AlertDialog.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn AlertDialog (v4 — new-york-v4 registry, fetched 2026-05-13). Same architecture difference
as `Dialog` (state-as-prop instead of Radix). Like Dialog but **cannot be dismissed by clicking
the backdrop** — `role="alertdialog"` flags it as a destructive-confirm.

```scala
if m.deleteOpen then
  AlertDialog()(
    AlertDialogContent()(
      AlertDialogHeader()(
        AlertDialogTitle()(text("Delete project?")),
        AlertDialogDescription()(
          text("This will permanently remove Project Alpha and all its data.")
        )
      ),
      AlertDialogFooter()(
        AlertDialogCancel(onClick = Some(Msg.CancelDelete))(text("Cancel")),
        AlertDialogAction(onClick = Some(Msg.ConfirmDelete))(text("Delete"))
      )
    )
  )
else Html.empty
```
