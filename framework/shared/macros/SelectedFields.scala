package marcel.macros

import scala.annotation.publicInBinary
import scala.quoted.*

private[marcel] object SelectedFields:

  /** The names that `selectors` read directly off `A`. Anything else does not compile. */
  @publicInBinary private[marcel] inline def of[A](inline selectors: (A => Any)*): List[String] =
    ${ ofImpl[A]('selectors) }

  private def ofImpl[A: Type](selectors: Expr[Seq[A => Any]])(using Quotes): Expr[List[String]] =
    import quotes.reflect.*
    val fields = TypeRepr.of[A].dealias.typeSymbol.caseFields.map(_.name)
    val names = selectors match
      case Varargs(items) =>
        items.toList.map { item =>
          SelectedField
            .selectedBy(item)
            .filter(fields.contains)
            .getOrElse(
              report.errorAndAbort(
                s"Select a field of ${TypeRepr.of[A].typeSymbol.name} directly, e.g. _.email. " +
                  "For a field of a Patch argument use FormPath.within.",
                item
              )
            )
        }
      case _ => report.errorAndAbort("Select each field directly, e.g. _.email.")
    if names.isEmpty then report.errorAndAbort("Name at least one field to mark, e.g. _.email.")
    Expr(names)
