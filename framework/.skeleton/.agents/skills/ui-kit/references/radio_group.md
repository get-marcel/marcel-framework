# RadioGroup

Public API: `RadioGroup`, `RadioGroupItem`.

Source of truth: `framework/js/ui/RadioGroup.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Layout for native radios. Radios with the same name and form share one selection and one
translated error when the browser rejects the required group.

```scala
RadioGroup()(
  div(_class := "flex items-center space-x-2")(
    RadioGroupItem(groupName = "size", value = "s", elemId = "size-s"),
    Label(htmlFor = "size-s")(text("Small"))
  ),
  div(_class := "flex items-center space-x-2")(
    RadioGroupItem(groupName = "size", value = "m", elemId = "size-m"),
    Label(htmlFor = "size-m")(text("Medium"))
  )
)
```

In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
