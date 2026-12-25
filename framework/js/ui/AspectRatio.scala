package marcel.ui

import tyrian.*
import tyrian.Html.*

/** Wraps content in a div whose aspect ratio is locked. `ratio` is a CSS aspect-ratio string (e.g.
  * `"16/9"`, `"4/3"`, `"1/1"`).
  *
  * Three ways to pass the ratio, from most-typed to least:
  *
  *   1. Named constants (recommended for common ratios):
  * ```scala
  * AspectRatio(ratio = AspectRatio.Sixteen9)(img(...))
  * ```
  *
  *   2. Compile-time-validated literal:
  * ```scala
  * AspectRatio(ratio = AspectRatio.ratio("3/2"))(img(...))
  * AspectRatio(ratio = AspectRatio.ratio("3x2"))(img(...))  // <-- compile error, pointed
  * ```
  *
  *   3. Plain string (dynamic / unchecked):
  * ```scala
  * AspectRatio(ratio = m.computedRatio)(img(...))
  * ```
  */
object AspectRatio:
  // Common ratios as constants.
  val Square: String = "1/1"
  val Sixteen9: String = "16/9"
  val Four3: String = "4/3"
  val ThreeFour: String = "3/4"
  val NineSixteen: String = "9/16"
  val TwentyOneNine: String = "21/9"

  /** Validates a literal aspect-ratio string at compile time. Non-literal expressions pass through
    * unchecked. See AspectRatioMacro for details.
    */
  inline def ratio(inline s: String): String = ${ AspectRatioMacro.validate('s) }

  def apply[M](
      ratio: String = Square,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"relative w-full $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "aspect-ratio"),
        attribute("style", s"aspect-ratio: $ratio")
      ) ++ attrs)*
    )(content*)
