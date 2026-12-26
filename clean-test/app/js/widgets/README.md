# Custom imperative widgets

One of the two escape hatches out of page code. A widget is a custom element that owns one browser
resource or JS library instance — a camera stream, a chart, a map — for exactly as long as it is on
the page. Everywhere else under `js/` sees only Scala values, and `marcel app verify`
enforces that.

Write the element as `final class <Name>Widget extends ImperativeWidget[Props, WidgetEvent]` with
`mount` / `propsChanged` / `unmount`, and its page side as
`object <Name>Widget extends Widget[<Name>Widget]`. A page renders it by applying the companion.
Anything the companion adds of its own must be `private` or `protected`.

Read the `js-integration` skill before adding one.
