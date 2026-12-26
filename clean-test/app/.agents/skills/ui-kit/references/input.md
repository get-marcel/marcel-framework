# Input

Public API: `InputType`, `Input`.

Source of truth: `framework/js/ui/Input.scala`. For exact signatures, read `framework/api-cheatsheet/ui.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Controlled String editor. Initialize `Value` once, apply each observation with
`currentValue.updated(observation)`, and replace or clear it with `currentValue.reset(next)`.
Numeric ranges use `Slider` with `SliderSelection`. For command forms, register the required
`Double` field with `CommandFormHandle.registerSlider`, then bind it with `FormUi.slider`.

```scala
import marcel.ui.Input
import tyrian.Html
case class SearchModel(query: Input.Value = Input.Value.empty)
enum SearchMsg:
  case QueryChanged(observation: Input.Observation)
def search(model: SearchModel): Html[SearchMsg] =
  Input(model.query, "query", onInput = Some(SearchMsg.QueryChanged.apply))
def edited(model: SearchModel, observation: Input.Observation): SearchModel =
  model.copy(query = model.query.updated(observation))
def cleared(model: SearchModel): SearchModel =
  model.copy(query = model.query.reset())
```
