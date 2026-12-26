# Select

Public API: `SelectCoder`, `SelectOption`, `SelectError`, `SelectSize`, `Select`.

Source of truth: `framework/js/ui/Select.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Rejected selections require an explicit choice before the state becomes valid again.

A rejected event returns `Left(SelectError.InvalidSelection)` and displays a translated linked
error. When the browser rejects a required control without a choice, the state stays
`Right(None)` and the control shows the translated required error until a choice or until the
control stops being required. Semantic option values remain available to native FormData.

```scala
enum Currency:
  case BRL, USD

given SelectCoder[Currency] = SelectCoder(_.toString)

// Model field: currency: Select.State[Currency] = Right(Some(Currency.BRL))
Select(
  options = List(SelectOption(Currency.BRL, "Real"), SelectOption(Currency.USD, "Dollar")),
  state = m.currency,
  elemId = "currency",
  onChange = Msg.CurrencyChanged(_)
)
```

An excluded current value keeps its translated label until explicitly replaced.

```scala
import app.Copy.given

Select.forEnum[Msg, Currency](
  state = m.currency,
  elemId = "currency",
  onChange = Msg.CurrencyChanged(_)
)
```

Labels come from the app's [[EnumCopy]] declaration and active catalog.
