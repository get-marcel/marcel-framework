# Busy buttons ignore clicks after framework 0.0.1

This migration ships in the first framework release after 0.0.1.

`Button(busy = true)` used to set only `aria-busy`, so its `onClick` still ran. It
now ignores clicks and shows as unavailable, and keeps the keyboard focus. The call
still compiles. `FormUi.submitButton` needs no change.

1. Search `js/` for each `Button` that receives `busy`.
2. When its click must work while `busy` is true, as in a button that cancels the
   running action, remove `busy` from it and pass
   `attrs = List(attribute("aria-busy", "true"))` while the action runs.
3. When it also passes the same condition to `disabled`, remove `disabled`: `busy`
   already ignores clicks, and wins over `disabled`.

Done when every `Button` with `busy` may ignore clicks for as long as it is busy.
