# Combobox

Public API: `Combobox`.

Source of truth: `framework/js/ui/Combobox.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Searchable Select. State is external — the page Model tracks `(open, query, selected)`. The page
emits Msgs for toggle / query change / item selection / outside-click close.

```scala
enum Currency:
  case BRL, USD, EUR

given SelectCoder[Currency] = SelectCoder(_.toString)

case class Model(
    cbOpen: Boolean = false,
    cbQuery: Input.Value = Input.Value.empty,
    currency: Option[Currency] = None
)

enum Msg:
  case ToggleCurrencyCb
  case CurrencyQuery(observation: Input.Observation)
  case PickCurrency(c: Currency)
  case CloseCurrencyCb

// update: m.copy(cbQuery = m.cbQuery.updated(observation))
// clear: m.copy(cbQuery = m.cbQuery.reset())
Combobox(
  open = m.cbOpen,
  query = m.cbQuery,
  queryId = "currency-query",
  selected = m.currency,
  options = List(
    SelectOption(Currency.BRL, "Real"),
    SelectOption(Currency.USD, "Dollar"),
    SelectOption(Currency.EUR, "Euro")
  ),
  placeholder = "Pick a currency...",
  onToggle = Msg.ToggleCurrencyCb,
  onQueryChange = Msg.CurrencyQuery(_),
  onSelect = Msg.PickCurrency(_),
  onClose = Msg.CloseCurrencyCb
)
```

Item filter: case-insensitive substring match on `label`. v1 doesn't do fuzzy / multi-word
scoring (that's `Command`).

v1 limitations: no arrow-key highlight and no Enter to pick; the component owns the filtered
list, so a page cannot add them. For Esc to close, return
`DialogShell.escapeKey(m.cbOpen, Msg.CloseCurrencyCb)` from the page's `subscriptions`.

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
