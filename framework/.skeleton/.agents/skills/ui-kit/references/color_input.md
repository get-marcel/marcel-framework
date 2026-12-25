# ColorInput

Public API: `ColorInput`.

Source of truth: `framework/js/ui/ColorInput.scala`. For exact signatures, read `framework/api-cheatsheet/typed-inputs.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

A color selection with an explicit candidate, confirmation and cancellation.

Keep State in the model. Forward both results of updated: the new State and its focus command.
Initialize with initial or fromDraft; use the current state's reset or resetDraft for
replacement. result distinguishes absence from invalid drafts. Command forms use FormUi.color
instead.

```scala
import cats.effect.IO
import marcel.ui.ColorInput
import tyrian.Cmd
case class ColorModel(color: ColorInput.State = ColorInput.State.initial())
enum ColorMsg:
  case Changed(event: ColorInput.Event)
def edited(model: ColorModel, event: ColorInput.Event): (ColorModel, Cmd[IO, Nothing]) =
  val (next, focus) = model.color.updated(event)
  (model.copy(color = next), focus)
val model = ColorModel()
ColorInput[ColorMsg](model.color, ColorMsg.Changed.apply, elemId = "color")
```
