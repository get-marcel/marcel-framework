# Chart

Public API: `ChartSeries`, `BarChart`, `LineChart`, `PieSlice`, `PieChart`, `DonutChart`.

Source of truth: `framework/js/ui/chart.scala`. For exact signatures, read `framework/api-cheatsheet/ui.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

Hand-rolled SVG charts. shadcn's `Chart` is a Recharts wrapper which we can't port to Scala.js
without re-implementing all of Recharts; instead this ships a minimal BarChart + LineChart
written as raw SVG. Color via `--primary`.

Scope deferrals (defer until a real dashboard pushes the need):
  - No tooltips, no hover highlights, no animations.
  - No legend (compose with labels manually if multi-series).
  - No axis tick customization beyond min=0 / max=auto.
  - No AreaChart, ScatterChart.
  - Single series in BarChart (LineChart accepts multiple).

```scala
BarChart(
  labels = List("Jan", "Feb", "Mar", "Apr"),
  values = List(120.0, 150.0, 180.0, 140.0),
  yAxisLabel = Some("Sales (R$)")
)

LineChart(
  labels = List("Mon", "Tue", "Wed", "Thu", "Fri"),
  series = List(
    ChartSeries("Revenue", List(1200.0, 1350.0, 1500.0, 1450.0, 1700.0))
  )
)
```

Hand-rolled SVG pie chart. Slices drawn as `<path>` arcs from the 12-o'clock position clockwise,
proportional to value share. Empty / zero-sum input renders an empty circle (no NaN math).

Like Bar/LineChart, this defers tooltips, legend, percent labels — pages compose those with the
surrounding markup.

```scala
PieChart(slices =
  List(
    PieSlice("Mobile", 450.0),
    PieSlice("Desktop", 320.0),
    PieSlice("Tablet", 140.0)
  )
)
```
