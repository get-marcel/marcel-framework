# Textarea wrappers in framework 70.0.0

`Textarea` and `FormUi.textarea/textareaPath` return a stable `span.contents`
containing the native textarea. Update direct-child and sibling selectors such as
`> textarea`, `textarea + ...`, `textarea ~ ...` and Tailwind `peer-*` styles to
cross that wrapper, or move sibling styling to explicit field containers. Select
the native editor by its stable `elemId` or `data-slot="textarea"`; keep label and
field-error links pointed at its id.

Use flex or grid gaps on the layout parent when `space-x-*`/`space-y-*` margins on
the contents wrapper stop spacing the editor. Keep native editor attributes in
the control's `attrs` or explicit parameters. Caller keys may remain on the wrapper.

This migration requires no change to `.studio/app-contract.json`.
