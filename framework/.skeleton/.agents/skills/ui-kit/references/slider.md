# Slider

Public API: `SliderError`, `SliderRules`, `SliderRangeEvaluator`, `SliderObservation`, `SliderSelection`, `Slider`.

Source of truth: `framework/js/ui/Slider.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

A required, single-thumb native range. Apply observations to the current selection.

```scala
val range = SliderRangeEvaluator.browser
case class Model(level: SliderSelection)
val initial = Model(SliderSelection.initial(SliderRules(0, 100, 5), range))
enum Msg:
  case LevelChanged(observation: SliderObservation)

def update(model: Model, observation: SliderObservation): Model =
  model.copy(level = model.level.updated(observation))

Slider(
  model.level,
  Msg.LevelChanged.apply,
  elemId = "level",
  attrs = List(attribute("aria-label", t(Copy.level)))
)
```
