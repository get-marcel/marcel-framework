# NumberInput

Public API: `NumberStep`, `NumberHints`, `NumberInput`.

Source of truth: `framework/js/ui/NumberInput.scala`. For exact signatures, read `framework/api-cheatsheet/typed-inputs.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Native number editing stays quiet; blur and Enter validate. Apply events to the current owner.
Initialize with `State.empty`; replace or clear with `state.reset(value)` so a same-wire reset
also replaces the native editor. Number wire parsing is locale-independent; the browser owns
localized display and editing.

```scala
import marcel.ui.{NumberHints, NumberInput, NumberStep}
enum QuantityMsg:
  case Changed(event: NumberInput.Event)
val state = NumberInput.State.empty
val control = NumberInput(
  state,
  QuantityMsg.Changed.apply,
  elemId = "quantity",
  hints = NumberHints(step = NumberStep.Any)
)
val cleared = state.reset()
```
