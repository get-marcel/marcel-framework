# SliceView

Public API: `SliceView`.

Source of truth: `framework/js/ui/SliceView.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Default rendering for `Slice` / `SliceOne` reads of `@unbounded` entities: a pulsing skeleton
while `Pending`, your content when hydrated. Saves the per-call `.fold(...)` when a generic
skeleton is fine; reach for `.fold` directly when the pending state needs to mirror the real
layout (table rows, chat bubbles).

```scala
SliceView(db.messages.referencing(_.channelId, m.channel)) { ms =>
  div(_class := "flex flex-col gap-2")(ms.map(renderMessage)*)
}
```
