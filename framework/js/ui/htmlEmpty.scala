package marcel.ui

import tyrian.{Html, Tag}

/** An empty node, correctly typed as `Html[M]`, that renders to nothing.
  *
  * Rendering "nothing" in a Tyrian tree is awkward: `tyrian.Empty` and `text("")` are both typed
  * `Elem[Nothing]`, NOT `Html[M]`, so they do not fit where an `Html[M]` is required — a branch of
  * an `if`/`match`, an `Option.getOrElse`, or a helper whose declared return type is `Html[M]`. And
  * they cannot be cast to `Html[M]` (Scala.js checks the cast at runtime — `Empty` is not an
  * `Html`, so `asInstanceOf[Html[M]]` throws a `ClassCastException`).
  *
  * `Html.empty` closes the gap with a real, sound `Html[M]`. `Html.empty[Msg]` (or bare
  * `Html.empty` when the expected type is known) is an empty `<template>` element: the browser
  * renders it as nothing (`template` is `display: none` in every UA stylesheet and its contents are
  * inert) and it takes no layout space anywhere — including flex/grid, since `display: none` nodes
  * are not items. `<template>` is also a *script-supporting element*, so it is valid as a child of
  * restrictive parents (`<ul>`, `<ol>`, `<table>`, `<tr>`, `<select>`) where a stray `<span>` would
  * not be.
  *
  * ```scala
  * def statusBadge(order: Order): Html[Msg] =
  *   if order.isPaid then Badge()(text("Paid")) else Html.empty
  *
  * order.note.map(n => p(text(n))).getOrElse(Html.empty)
  * ```
  */
extension (@scala.annotation.unused html: Html.type)
  def empty[M]: Html[M] = Tag("template", Nil, Nil, None)
