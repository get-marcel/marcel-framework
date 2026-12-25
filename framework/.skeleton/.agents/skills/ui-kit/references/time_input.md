# TimeInput

Public API: `TimeInput`.

Source of truth: `framework/js/ui/TimeInput.scala`. For exact signatures, read `framework/api-cheatsheet/typed-inputs.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Native time control with a preserved draft and translated inline errors.

Keep `State` in the page model and apply each `Event` to its current value. Partial native
editing stays quiet until Enter, blur, or native validation; a text fallback holds values the
browser cannot show, including nanoseconds. Initialize with `State.initial`, replace through the
current state's `reset`, and call `validate` to show feedback without replacing the editor.
Recheck current `TimeRules` before using a value.

```scala
import java.time.LocalTime
import marcel.forms.TimeRules

case class Model(startsAt: TimeInput.State = TimeInput.State.initial())
enum Msg:
  case StartsAtChanged(event: TimeInput.Event)

def update(model: Model, event: TimeInput.Event): Model =
  model.copy(startsAt = model.startsAt.updated(event))

TimeInput(
  value = model.startsAt,
  onChange = Msg.StartsAtChanged.apply,
  elemId = "starts-at",
  rules = TimeRules(min = Some(LocalTime.of(8, 0))),
  isRequired = true
)
```
