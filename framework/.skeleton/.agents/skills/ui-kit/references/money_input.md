# MoneyInput

Public API: `MoneyInput`.

Source of truth: `framework/js/ui/MoneyInput.scala`. For exact signatures, read `framework/api-cheatsheet/typed-inputs.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

A controlled localized money draft. Apply observations with the current `Input.Value.updated`
and replace it with `reset`. Invalid and incomplete text stays visible with inline failures.
`elemId` must be unique to associate the input and its error. `onInput` receives text edits
only; a required input shows the browser's rejection as `Input` does. Command forms use
`FormUi.money` for field errors.

```scala
import marcel.values.{MoneyCents, MoneyText}
import marcel.i18n.I18n
import marcel.ui.{Input, MoneyInput}

enum PriceMsg:
  case Edited(observation: Input.Observation)

val existingPrice = MoneyCents.unsafe["BRL"](1990L)
val draft = Input.Value.initial(MoneyText.format(existingPrice, I18n.inputLocale))
val input = MoneyInput[PriceMsg](draft, PriceMsg.Edited.apply, elemId = "price")
val parsed = MoneyText.parse["BRL"](draft.value, I18n.inputLocale)
```
