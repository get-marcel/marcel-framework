# AspectRatio

Public API: `AspectRatio`.

Source of truth: `framework/js/ui/AspectRatio.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

Wraps content in a div whose aspect ratio is locked. `ratio` is a CSS aspect-ratio string (e.g.
`"16/9"`, `"4/3"`, `"1/1"`).

Three ways to pass the ratio, from most-typed to least:

  1. Named constants (recommended for common ratios):
```scala
AspectRatio(ratio = AspectRatio.Sixteen9)(img(...))
```

  2. Compile-time-validated literal:
```scala
AspectRatio(ratio = AspectRatio.ratio("3/2"))(img(...))
AspectRatio(ratio = AspectRatio.ratio("3x2"))(img(...))  // <-- compile error, pointed
```

  3. Plain string (dynamic / unchecked):
```scala
AspectRatio(ratio = m.computedRatio)(img(...))
```
