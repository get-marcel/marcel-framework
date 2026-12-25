# Native feedback wrappers in framework 84.0.0

Every `Checkbox` and `RadioGroupItem` now sits in a `display: contents`
wrapper, required or not. A standalone `Select` gains the wrapper inside its
existing container. Standalone `Input`, `Textarea` and `MoneyInput` gain it
inside their editor wrapper, as do the search inputs of `Combobox` and
`Command`. `FormUi.select` and `FormUi.selectPath` now return a
`display: contents` wrapper around the native `select`. Pass native attributes
through `attrs`. Attributes chained onto the result land on the wrapper.

Update selectors that expect the native control to be a direct child or sibling.
Target the native control by its existing `elemId` or `data-slot`. The built-in
`Label` still styles a disabled `Checkbox` through its wrapper. For custom
Tailwind `peer-*` rules beside a checkbox or radio, move the styling to the shared
field container and use `:has()` to inspect the native control state.
