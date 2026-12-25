# Money drafts in framework 56.0.0

Money editing drafts now contain localized major units. Command JSON and stored
`MoneyCents` still contain integer cents.

Standalone `MoneyInput` now takes a string `value` and `onInput` callback. Seed
the draft with `MoneyText.format`, retain every emitted edit, and derive typed
cents with `MoneyText.parse[Currency]` when needed. Use `I18n.inputLocale` for
both operations. Handle parsing failures separately from empty input.

1. Follow compiler errors for the renamed interfaces. Route input text through
   `setDraft`; initialize typed field values through `setValue`. The old `set`
   methods are removed. Required fields take their domain value;
   optional fields take `Option` of that value. Keep field errors visible.
2. Find all money-field initialization, reset and edit paths. Replace internal
   cents strings with typed initialization: `form.setValue(_.price, price)` or
   `form.setValue(_.salePrice, salePrice)`. Reset restores schema defaults;
   reapply `setValue` after `reset` when an edit form must retain its prefill.
   A previous cents string `"1990"`
   meant 19.90 major units; `setDraft(_.price, "1990")` now means 1,990 major
   units. Preserve the existing typed money value instead of scaling by hand.
3. Find money draft readers using `valueOf` or `values`. Replace cents-string
   conversions such as `toLongOption` with `MoneyText.parse[Currency](raw, form.locale)`
   on `FormHandle`, or `form.handle.locale` on `CommandFormHandle`. Handle invalid
   and empty drafts separately. Use typed submit arguments for command execution.
4. Verify existing prices survive prefill, edit, submit and rejection unchanged.
   Typed 1,990 cents must display `19,90` in pt-BR or `19.90` in English and
   submit 1,990 cents. Confirm malformed nonempty required and optional drafts
   stay visible, show field errors and block submit. Test empty values separately.
