package marcel.codec

import marcel.values.UrlString

import scala.quoted.*

object UrlStringLiteral:
  def applyImpl(literal: Expr[String])(using q: Quotes): Expr[UrlString] =
    import q.reflect.report
    literal.value match
      case None =>
        report.errorAndAbort(
          "UrlString(...) takes a string literal; parse runtime values with UrlString.parse",
          literal
        )
      case Some(text) =>
        UrlString.parseWith(JdkUrlOriginParser)(text) match
          case Right(_) => '{ UrlString.trusted(${ Expr(text) }) }
          case Left(_) =>
            report.errorAndAbort(
              s"\"$text\" is not an absolute http(s) URL. " +
                "For a page of this app use AppRoutes.table.urlFor[Page.X]",
              literal
            )
