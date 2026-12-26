# Toast

Public API: `ToastVariant`, `ToasterSide`, `ToastId`, `ToastIntent`, `ToastItem`, `Toast`, `Toaster`.

Source of truth: `framework/js/ui/Toast.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

What a page hands to the shell when it wants to show a toast. The shell mints the `ToastId`,
stores the resulting `ToastItem` in its model, and (if `durationMs` is `Some`) schedules a
dismiss after that many milliseconds. Override `toasterSide` in `App` to move the stack.

Return it as `PageEffect.Toast` from a page's `update` or from the `commandConfirmed` override
in `App`; `PageEffect.batch` pairs it with another effect:

```scala
case Msg.LinkCopied =>
  (m, PageEffect.Toast(ToastIntent.success(t(Copy.linkCopied))))

case Msg.ProjectArchived =>
  val effect = PageEffect.batch(
    PageEffect.Toast(ToastIntent.message(t(Copy.projectArchived))),
    PageEffect.Navigate(AppRoutes.table.urlFor[Page.Projects])
  )
  (m, effect)
```
