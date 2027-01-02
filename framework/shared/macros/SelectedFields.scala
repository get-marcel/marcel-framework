package marcel.macros

import marcel.entity.Patch

import scala.annotation.publicInBinary
import scala.quoted.*

private[marcel] object SelectedFields:

  @publicInBinary private[marcel] inline def of[A](inline selectors: (A => Any)*): List[String] =
    ${ ofImpl[A]('selectors) }

  private def ofImpl[A: Type](selectors: Expr[Seq[A => Any]])(using Quotes): Expr[List[String]] =
    import quotes.reflect.*
    val args = TypeRepr.of[A].dealias
    val fields = args.typeSymbol.caseFields
    val names = selectors match
      case Varargs(items) =>
        items.toList.map { item =>
          val field = SelectedField
            .selectedBy(item)
            .flatMap(name => fields.find(_.name == name))
            .getOrElse(
              report.errorAndAbort(
                s"Select a field of ${args.typeSymbol.name} directly, e.g. _.email. " +
                  "For a field of a Patch argument use FormPath.within.",
                item
              )
            )
          if args.memberType(field) <:< TypeRepr.of[Patch[?]] then
            report.errorAndAbort(
              s"${field.name} is a Patch, which no input shows. Name one of its fields: " +
                s"FormPath.within[${args.typeSymbol.name}](_.${field.name})(_.title).",
              item
            )
          field.name
        }
      case _ => report.errorAndAbort("Select each field directly, e.g. _.email.")
    if names.isEmpty then report.errorAndAbort("Name at least one field to mark, e.g. _.email.")
    Expr(names)
