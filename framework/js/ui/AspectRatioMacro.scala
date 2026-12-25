package marcel.ui

import scala.quoted.*

/** Compile-time validation for `AspectRatio.ratio("W/H")` literal strings.
  *
  * The macro is invoked through `inline def AspectRatio.ratio(inline s: String): String`. If `s` is
  * a literal, it's parsed against the `W/H` shape (positive integers); a mismatch aborts the
  * compile with a pointing error. Non-literal expressions pass through unchecked (runtime values
  * can't be validated at compile time).
  */
private[ui] object AspectRatioMacro:

  /** Pattern: one-or-more digits, slash, one-or-more digits. No spaces, no decimals. */
  private val Pattern = """^(\d+)/(\d+)$""".r

  def validate(s: Expr[String])(using Quotes): Expr[String] =
    import quotes.reflect.*
    s.value match
      case Some(literal) =>
        literal match
          case Pattern(_, hStr) if hStr.toInt > 0 =>
            s
          case _ =>
            report.errorAndAbort(
              s"Invalid aspect ratio '$literal'. Expected 'W/H' with positive integer width and " +
                "height (e.g. '16/9', '4/3', '1/1', '21/9'). " +
                "For dynamic ratios use AspectRatio(ratio = expr) directly — only AspectRatio.ratio(...) " +
                "with a literal string is checked at compile time.",
              s
            )
      case None =>
        // Non-literal (variable or computed expression) — can't validate at compile time, pass through.
        s
