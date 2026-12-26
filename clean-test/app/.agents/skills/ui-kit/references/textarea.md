# Textarea

Public API: `Textarea`.

Source of truth: `framework/js/ui/Textarea.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Controlled multiline text editor. Initialize `Input.Value` in the page model, apply edits with
`current.updated(observation)`, and replace or clear with `current.reset(next)`.

`elemId` identifies the native textarea. Parameters and `attrs` target that editor; caller keys
target its stable wrapper. `field-sizing-content` lets the editor grow with its content.
Command-form fields use `FormUi.textarea`. `onInput` and native validation feedback follow
`Input`.

```scala
Textarea(m.note, "note", rows = Some(4), onInput = Some(Msg.NoteChanged(_)))
```
