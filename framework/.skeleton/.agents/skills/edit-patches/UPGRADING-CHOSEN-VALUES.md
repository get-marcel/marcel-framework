# Picked values after framework 0.0.1

This migration ships in the first framework release after 0.0.1.

A command form now tells the server which values the person chose and which the
page only showed, so that a save does not undo what someone else changed
meanwhile. `setValue` and `setDraft` say that the page shows a stored value. They
still compile where a page used them for a person's pick, but such a pick then
counts as a value nobody chose: it hides an earlier change, or a newer value takes
its place.

1. Search `js/` for `setValue` and `setDraft` on a command form.
2. Where the value comes from what a person did, such as a radio button, a checkbox,
   a switch, a calendar day, a combobox option or a button, call
   `chooseValue` with the same arguments:

   <!-- compile-check-skip: a sketch over the app's own form -->
   ```scala
   case Msg.PublicToggled =>
     m.copy(form = m.form.chooseValue(_.isPublic, !m.isPublic)) -> PageEffect.None
   ```

   For a `setDraft` of raw text, pass `chooseValue` the typed value instead.
3. Keep `setValue` and `setDraft` where the page fills the form itself, as when it opens
   with a stored row or a suggested value.

Done when no `setValue` or `setDraft` of a command form runs because a person picked a
value.
