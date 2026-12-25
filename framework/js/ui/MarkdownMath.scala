package marcel.ui

import io.circe.{Codec, Decoder, Encoder}
import marcel.interop.{ImperativeWidget, Widget}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal

private[ui] final case class MathFormula(latex: String, isDisplay: Boolean) derives Codec.AsObject

private[ui] final class MarkdownMathWidget extends ImperativeWidget[MathFormula, Nothing]:
  private val target: dom.Element =
    val element = dom.document.createElement("span")
    shadow.appendChild(element): Unit
    element

  def mount(formula: MathFormula): Unit = typeset(formula)

  def propsChanged(formula: MathFormula): Unit = typeset(formula)

  def unmount(): Unit = ()

  // MathML output needs neither KaTeX's stylesheet nor its fonts.
  private def typeset(formula: MathFormula): Unit =
    KatexGlobal.render(
      formula.latex,
      target,
      js.Dynamic.literal(output = "mathml", displayMode = formula.isDisplay, throwOnError = false)
    )

private given Codec[Nothing] =
  Codec.from(
    Decoder.failedWithMessage("a math formula emits no events"),
    Encoder.instance(identity)
  )

private[ui] object MarkdownMath extends Widget[MarkdownMathWidget]

@js.native
@JSGlobal("katex")
private object KatexGlobal extends js.Object:
  def render(latex: String, target: dom.Element, options: js.Object): Unit = js.native
