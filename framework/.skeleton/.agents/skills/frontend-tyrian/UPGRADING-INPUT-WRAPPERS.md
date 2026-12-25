# Input wrappers in framework 67.0.0

`Input`, `FormUi.input/inputPath`, and `FormUi.phone/phonePath` now return a stable
`span.contents` containing the native input. Command and Combobox query editors use
the same component.

Inspect CSS and DOM selectors that require direct-child or sibling inputs, including
`> input`, `input + ...`, `input ~ ...` and Tailwind `peer-*` styles. The input is now
inside the wrapper. Select it by its stable `elemId` or query editor's `queryId`, and
adjust selectors to cross the wrapper. Input and FormUi use `data-slot="input"`;
Command uses `data-slot="command-input"`. Keep label and field-error links pointed
at the native input's id.

Tailwind `space-y-*`/`space-x-*` margins on a `display: contents` wrapper do not space
its native input. Use `flex flex-col gap-*` or grid gaps on the layout parent.
For sibling-dependent styling, move the styling relationship to explicit field
wrappers or update the selector to match the native input inside its wrapper.

Chained root attributes on the returned Html still compile and now target the span.
For Input and the FormUi helpers, move attributes needed by the editor into the
helper's `attrs` parameter, or its explicit identity, class and required/disabled
parameters. For Command/Combobox query editors, `queryId` identifies the native input.
Attributes deliberately styling the outer wrapper may remain chained. Caller keys can remain on the wrapper.

This migration requires no change to `.studio/app-contract.json`.
