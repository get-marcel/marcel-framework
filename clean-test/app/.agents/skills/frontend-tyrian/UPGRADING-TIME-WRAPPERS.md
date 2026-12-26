# Time form wrappers in framework 73.0.0

`FormUi.time/timePath` return a stable `span.contents` around the input. Standalone
`TimeInput` keeps its existing outer div, input and alert without an added wrapper.

Update direct-child and sibling selectors such as `form > input`, `input + ...`,
`input ~ ...` and Tailwind `peer-*` styles to cross the form wrapper, or place
sibling styling on an explicit field container. Use flex or grid gaps when
`space-x-*`/`space-y-*` margins on a contents wrapper no longer space its input.

Select the input by its stable `elemId` or `data-slot="time-input"`. Its label,
name, classes, supplied `attrs` and ARIA attributes still belong to that input.
The field alert is now a sibling of the span; follow `aria-describedby` instead
of assuming `input.nextElementSibling` is the alert. Caller keys belong to the
outer wrapper, while reset and native/text transitions replace its inner editor.

This migration requires no change to `.studio/app-contract.json`.
