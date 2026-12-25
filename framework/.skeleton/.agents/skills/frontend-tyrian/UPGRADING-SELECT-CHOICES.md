# Select choices in framework 103.0.0

A command-form select's value is now one of its choices, or blank.
`FormUi.select` takes a `NonEmptyList` of choices typed as the field's value,
and the compiler points at each call. These steps are not compile errors:

1. Move a `""`-valued placeholder choice to `placeholder = Some(...)`. On a
   `String` field, `SelectOption("", ...)` still compiles and throws when the
   page renders. A disabled blank choice on an optional field becomes
   `canClear = false`.
2. A draft value missing from the choices no longer shows as a hidden selected
   option labelled `unavailableLabel` or "Current option unavailable". It
   shows the placeholder as a rejected selection. Where an edit form keeps
   such a current value, such as an inactive member, add it to the choices
   under its own label. Where the form replaces the value, such as
   reassigning, leave it out of the choices and stop prefilling it.
3. Plain `form.submit` still compiles and still sends a value missing from the
   choices. In each update that submits a form with a select, compute the
   choices with the function the view uses, and call
   `form.submit(_.field, choices)`. For several selects, pass
   `NonEmptyList.of(form.choicesFor(_.a, aChoices), form.choicesFor(_.b, bChoices))`.
   Branch on loading (`Live.Pending`) and on an empty list before both calls,
   as "Selects in command forms" in this skill shows.
4. Replace `FormUi.enumOptions(field)` with `FormUi.enumChoices(form, _.field)`.

Verify that a prefilled value missing from the choices shows the placeholder,
and that saving it shows a field error and sends no command. Keep
`.studio/app-contract.json` unchanged.
