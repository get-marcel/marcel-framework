# Money wrappers in framework 72.0.0

`FormUi.money/moneyPath` now return a stable `span.contents` containing the native
input. Standalone `MoneyInput` keeps its outer div and error alert; the input is
now inside a `span.contents`, beside the alert's container.

Update direct-child and sibling selectors such as `> input`, `input + ...`,
`input ~ ...` and Tailwind `peer-*` styles to cross that wrapper, or put sibling
styling on explicit field containers. Use flex or grid gaps on the layout parent
when `space-x-*`/`space-y-*` margins on the contents wrapper stop spacing the input.
Select the native editor by its stable `elemId` or `data-slot="money-input"`;
keep label and field-error links pointed at its id. Native attributes still
belong in the control's parameters or `attrs`.

This migration requires no change to `.studio/app-contract.json`.
