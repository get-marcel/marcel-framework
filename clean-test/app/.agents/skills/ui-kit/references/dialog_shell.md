# DialogShell

Public API: `DialogShell`.

Source of truth: `framework/js/ui/DialogShell.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Shared subscription helpers for modal overlays (`Dialog` / `AlertDialog` / `Sheet`). Wires the
Escape-to-close behaviour that each page would otherwise need to write inline.

The components themselves stay pure markup — they don't open a `dom.window` listener under the
hood (would require Cats Effect `Resource` ownership tied to the vdom lifecycle, which Tyrian
doesn't expose). So pages opt in by composing one of these subs in their `subscriptions`.

```scala
def subscriptions(m: Model): Sub[IO, Msg] =
  Sub.Batch(
    DialogShell.escapeKey(m.dialogOpen, Msg.CloseDialog),
    DialogShell.escapeKey(m.sheetOpen, Msg.CloseSheet)
  )
```

Focus on open is not automatic: the update that opens the modal returns
`PageEffect.Run(ElementPort.run(ElementCommand.Focus(elemId)))` for its first field.

Deferred: **focus trap** — needs DOM querying (`querySelectorAll` for focusable elements) +
Tab/Shift+Tab interception. Practical impact is moderate (Tab can wander to background page
elements while modal is open). Add when an a11y audit demands it.
