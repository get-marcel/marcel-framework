package marcel.ui

import marcel.i18n.{t, FrameworkCopy}
import tyrian.*
import tyrian.Html.*

final case class ChartSeries(name: String, values: List[Double])

/** Hand-rolled SVG charts. shadcn's `Chart` is a Recharts wrapper which we can't port to Scala.js
  * without re-implementing all of Recharts; instead this ships a minimal BarChart + LineChart
  * written as raw SVG. Color via `--primary`.
  *
  * Scope deferrals (defer until a real dashboard pushes the need):
  *   - No tooltips, no hover highlights, no animations.
  *   - No legend (compose with labels manually if multi-series).
  *   - No axis tick customization beyond min=0 / max=auto.
  *   - No AreaChart, ScatterChart.
  *   - Single series in BarChart (LineChart accepts multiple).
  *
  * ```scala
  * BarChart(
  *   labels = List("Jan", "Feb", "Mar", "Apr"),
  *   values = List(120.0, 150.0, 180.0, 140.0),
  *   yAxisLabel = Some("Sales (R$)")
  * )
  *
  * LineChart(
  *   labels = List("Mon", "Tue", "Wed", "Thu", "Fri"),
  *   series = List(
  *     ChartSeries("Revenue", List(1200.0, 1350.0, 1500.0, 1450.0, 1700.0))
  *   )
  * )
  * ```
  */
object BarChart:
  def apply[M](
      labels: List[String],
      values: List[Double],
      yAxisLabel: Option[String] = None,
      width: Int = 600,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val padding = 32
    val plotW = width - 2 * padding
    val plotH = height - 2 * padding
    val maxV = math.max(1.0, values.maxOption.getOrElse(0.0))
    val n = math.max(1, values.length)
    val barW = plotW.toDouble / n
    val viewBox = s"0 0 $width $height"

    val bars: List[Elem[M]] = values.zipWithIndex.map { (v, i) =>
      val bx = padding + i * barW + barW * 0.15
      val bw = barW * 0.7
      val bh = (v / maxV) * plotH
      val by = padding + plotH - bh
      tag("rect")(
        attribute("x", f"$bx%.2f"),
        attribute("y", f"$by%.2f"),
        attribute("width", f"$bw%.2f"),
        attribute("height", f"$bh%.2f"),
        attribute("rx", "3"),
        attribute("class", "fill-primary")
      )()
    }
    val xLabels: List[Elem[M]] = labels.zipWithIndex.map { (lbl, i) =>
      val tx = padding + i * barW + barW / 2.0
      val ty = padding + plotH + 16
      tag("text")(
        attribute("x", f"$tx%.2f"),
        attribute("y", f"$ty%.2f"),
        attribute("text-anchor", "middle"),
        attribute("class", "fill-muted-foreground text-caption")
      )(text(lbl))
    }
    val axisLine = tag("line")(
      attribute("x1", padding.toString),
      attribute("y1", (padding + plotH).toString),
      attribute("x2", (padding + plotW).toString),
      attribute("y2", (padding + plotH).toString),
      attribute("class", "stroke-border"),
      attribute("stroke-width", "1")
    )()
    val yLabelEl: List[Elem[M]] = yAxisLabel.toList.map { lbl =>
      val ty = padding / 2.0
      tag("text")(
        attribute("x", padding.toString),
        attribute("y", f"$ty%.2f"),
        attribute("class", "fill-muted-foreground text-caption")
      )(text(lbl))
    }

    val svgChildren: List[Elem[M]] = yLabelEl ++ bars ++ List(axisLine) ++ xLabels
    div(
      (List[Attr[M]](_class := ClassNames(cls), attribute("data-slot", "bar-chart")) ++ attrs)*
    )(
      tag("svg")(
        attribute("viewBox", viewBox),
        attribute("width", "100%"),
        attribute("height", height.toString),
        attribute("role", "img"),
        attribute("aria-label", yAxisLabel.getOrElse(t(FrameworkCopy.barChart)))
      )(svgChildren*)
    )

object LineChart:
  def apply[M](
      labels: List[String],
      series: List[ChartSeries],
      yAxisLabel: Option[String] = None,
      width: Int = 600,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val padding = 32
    val plotW = width - 2 * padding
    val plotH = height - 2 * padding
    val allValues = series.flatMap(_.values)
    val maxV = math.max(1.0, allValues.maxOption.getOrElse(0.0))
    val n = math.max(2, labels.length)
    val stepX = plotW.toDouble / (n - 1)
    val viewBox = s"0 0 $width $height"

    // shadcn-style chart palette via CSS vars (--chart-1..5) — we fall back to --primary +
    // hue rotations when the page hasn't overridden them. Single-series uses --primary.
    val palette = List(
      "stroke-[var(--chart-1,hsl(var(--primary)))]",
      "stroke-[var(--chart-2,hsl(217.2,91.2%,59.8%))]",
      "stroke-[var(--chart-3,hsl(142.1,76.2%,36.3%))]",
      "stroke-[var(--chart-4,hsl(38,92%,50%))]",
      "stroke-[var(--chart-5,hsl(280,72%,55%))]"
    )

    val lines: List[Elem[M]] = series.zipWithIndex.flatMap { (s, idx) =>
      val pts = s.values.zipWithIndex
        .map { (v, i) =>
          val px = padding + i * stepX
          val py = padding + plotH - (v / maxV) * plotH
          f"$px%.2f,$py%.2f"
        }
        .mkString(" ")
      val strokeCls = palette(idx % palette.length)
      List[Elem[M]](
        tag("polyline")(
          attribute("points", pts),
          attribute("fill", "none"),
          attribute("class", s"$strokeCls"),
          attribute("stroke-width", "2"),
          attribute("stroke-linejoin", "round"),
          attribute("stroke-linecap", "round")
        )()
      ) ++ s.values.zipWithIndex.map { (v, i) =>
        val cx = padding + i * stepX
        val cy = padding + plotH - (v / maxV) * plotH
        tag("circle")(
          attribute("cx", f"$cx%.2f"),
          attribute("cy", f"$cy%.2f"),
          attribute("r", "3"),
          attribute("class", s"${strokeCls.replace("stroke-", "fill-")}")
        )()
      }
    }
    val xLabels: List[Elem[M]] = labels.zipWithIndex.map { (lbl, i) =>
      val tx = padding + i * stepX
      val ty = padding + plotH + 16
      tag("text")(
        attribute("x", f"$tx%.2f"),
        attribute("y", f"$ty%.2f"),
        attribute("text-anchor", "middle"),
        attribute("class", "fill-muted-foreground text-caption")
      )(text(lbl))
    }
    val axisLine = tag("line")(
      attribute("x1", padding.toString),
      attribute("y1", (padding + plotH).toString),
      attribute("x2", (padding + plotW).toString),
      attribute("y2", (padding + plotH).toString),
      attribute("class", "stroke-border"),
      attribute("stroke-width", "1")
    )()
    val yLabelEl: List[Elem[M]] = yAxisLabel.toList.map { lbl =>
      val ty = padding / 2.0
      tag("text")(
        attribute("x", padding.toString),
        attribute("y", f"$ty%.2f"),
        attribute("class", "fill-muted-foreground text-caption")
      )(text(lbl))
    }
    val svgChildren: List[Elem[M]] = yLabelEl ++ List(axisLine) ++ lines ++ xLabels
    div(
      (List[Attr[M]](
        _class := ClassNames(cls),
        attribute("data-slot", "line-chart")
      ) ++ attrs)*
    )(
      tag("svg")(
        attribute("viewBox", viewBox),
        attribute("width", "100%"),
        attribute("height", height.toString),
        attribute("role", "img"),
        attribute("aria-label", yAxisLabel.getOrElse(t(FrameworkCopy.lineChart)))
      )(svgChildren*)
    )

/** A slice of a `PieChart` / `DonutChart`: label + numeric value. Color comes from the chart's
  * `--chart-1..5` palette in declared order (wraps at 5).
  */
final case class PieSlice(label: String, value: Double)

/** Hand-rolled SVG pie chart. Slices drawn as `<path>` arcs from the 12-o'clock position clockwise,
  * proportional to value share. Empty / zero-sum input renders an empty circle (no NaN math).
  *
  * Like Bar/LineChart, this defers tooltips, legend, percent labels — pages compose those with the
  * surrounding markup.
  *
  * ```scala
  * PieChart(slices =
  *   List(
  *     PieSlice("Mobile", 450.0),
  *     PieSlice("Desktop", 320.0),
  *     PieSlice("Tablet", 140.0)
  *   )
  * )
  * ```
  */
object PieChart:
  def apply[M](
      slices: List[PieSlice],
      width: Int = 300,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    renderPie(slices, width, height, innerRadiusRatio = 0.0, cls, attrs, "pie-chart")

/** Donut chart — same as `PieChart` with a hole. `innerRadiusRatio` is the hole's fraction of the
  * outer radius (default `0.5` = half-radius hole, the typical look).
  */
object DonutChart:
  def apply[M](
      slices: List[PieSlice],
      innerRadiusRatio: Double = 0.5,
      width: Int = 300,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val clamped = math.max(0.0, math.min(0.95, innerRadiusRatio))
    renderPie(slices, width, height, clamped, cls, attrs, "donut-chart")

private def renderPie[M](
    slices: List[PieSlice],
    width: Int,
    height: Int,
    innerRadiusRatio: Double,
    cls: String,
    attrs: List[Attr[M]],
    slot: String
): Html[M] =
  import tyrian.Html.{div, _class, attribute, tag}
  val cx = width / 2.0
  val cy = height / 2.0
  val outerR = math.min(cx, cy) - 8.0
  val innerR = outerR * innerRadiusRatio
  val viewBox = s"0 0 $width $height"
  val palette = List(
    "fill-[var(--chart-1,hsl(var(--primary)))]",
    "fill-[var(--chart-2,hsl(217.2,91.2%,59.8%))]",
    "fill-[var(--chart-3,hsl(142.1,76.2%,36.3%))]",
    "fill-[var(--chart-4,hsl(38,92%,50%))]",
    "fill-[var(--chart-5,hsl(280,72%,55%))]"
  )
  val total = slices.map(_.value).filter(_ > 0).sum
  val paths: List[Elem[M]] =
    if total <= 0.0 then
      List(
        tag("circle")(
          attribute("cx", f"$cx%.2f"),
          attribute("cy", f"$cy%.2f"),
          attribute("r", f"$outerR%.2f"),
          attribute("class", "fill-muted stroke-border"),
          attribute("stroke-width", "1")
        )()
      )
    else
      var startAngle = -math.Pi / 2.0
      slices.zipWithIndex.flatMap { case (s, idx) =>
        if s.value <= 0 then Nil
        else
          val frac = s.value / total
          val sweep = frac * 2.0 * math.Pi
          val endAngle = startAngle + sweep
          val largeArc = if sweep > math.Pi then 1 else 0
          val path = arcPath(cx, cy, outerR, innerR, startAngle, endAngle, largeArc)
          startAngle = endAngle
          List[Elem[M]](
            tag("path")(
              attribute("d", path),
              attribute("class", s"${palette(idx % palette.length)} stroke-background"),
              attribute("stroke-width", "1"),
              attribute("data-label", s.label)
            )()
          )
      }
  val ariaLabel =
    if slices.isEmpty then s"Empty $slot"
    else slices.map(s => s"${s.label}: ${s.value}").mkString(", ")
  div(
    (List[Attr[M]](_class := ClassNames(cls), attribute("data-slot", slot)) ++ attrs)*
  )(
    tag("svg")(
      attribute("viewBox", viewBox),
      attribute("width", "100%"),
      attribute("height", height.toString),
      attribute("role", "img"),
      attribute("aria-label", ariaLabel)
    )(paths*)
  )

private def arcPath(
    cx: Double,
    cy: Double,
    outerR: Double,
    innerR: Double,
    startAngle: Double,
    endAngle: Double,
    largeArc: Int
): String =
  val (sx, sy) = (cx + outerR * math.cos(startAngle), cy + outerR * math.sin(startAngle))
  val (ex, ey) = (cx + outerR * math.cos(endAngle), cy + outerR * math.sin(endAngle))
  if innerR <= 0.0 then
    // Pie wedge: from center, out to start, arc to end, back to center.
    f"M $cx%.2f $cy%.2f L $sx%.2f $sy%.2f A $outerR%.2f $outerR%.2f 0 $largeArc 1 $ex%.2f $ey%.2f Z"
  else
    val (isx, isy) = (cx + innerR * math.cos(endAngle), cy + innerR * math.sin(endAngle))
    val (iex, iey) = (cx + innerR * math.cos(startAngle), cy + innerR * math.sin(startAngle))
    f"M $sx%.2f $sy%.2f " +
      f"A $outerR%.2f $outerR%.2f 0 $largeArc 1 $ex%.2f $ey%.2f " +
      f"L $isx%.2f $isy%.2f " +
      f"A $innerR%.2f $innerR%.2f 0 $largeArc 0 $iex%.2f $iey%.2f Z"
