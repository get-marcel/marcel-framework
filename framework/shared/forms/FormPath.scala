package marcel.forms

import marcel.entity.Patch

import scala.annotation.publicInBinary
import scala.quoted.*

final case class FormPath[-A, +B](name: String)

object FormPath:
  inline def select[A, B](inline selector: A => B): FormPath[A, B] =
    ${ selectImpl[A, B]('selector) }

  /** A field of a `Patch` argument's shape, named `<argument>/<field>`.
    *
    * {{{
    * val title = FormPath.within[EditTaskCommand](_.task)(_.title)
    * }}}
    */
  def within[A]: Within[A] = Within[A]()

  final class Within[A] private[FormPath] ():
    inline def apply[S](inline patch: A => Patch[S])[B](inline shapeField: S => B): FormPath[A, B] =
      FormPath(patchField(field(patch).name, field(shapeField).name))

  @publicInBinary private[marcel] def patchField(argument: String, shapeField: String): String =
    s"$argument/$shapeField"

  /** Like [[select]], but the selection must be a case field of `A` declared exactly as `B`, so a
    * method, a body `val` or a widened `B` is a compile error.
    */
  inline def field[A, B](inline selector: A => B): FormPath[A, B] =
    ${ fieldImpl[A, B]('selector) }

  private def selectImpl[A: Type, B: Type](selector: Expr[A => B])(using
      Quotes
  ): Expr[FormPath[A, B]] =
    '{ FormPath[A, B](${ Expr(selectedName(selector)) }) }

  private def fieldImpl[A: Type, B: Type](selector: Expr[A => B])(using
      Quotes
  ): Expr[FormPath[A, B]] =
    import quotes.reflect.*
    val name = selectedName(selector)
    val owner = TypeRepr.of[A].dealias
    val field = owner.typeSymbol.caseFields
      .find(_.name == name)
      .getOrElse(report.errorAndAbort(s"'$name' is not a field of ${owner.typeSymbol.name}."))
    val declared = owner.memberType(field)
    if !(declared =:= TypeRepr.of[B]) then
      report.errorAndAbort(
        s"'$name' is ${declared.show(using Printer.TypeReprShortCode)}, " +
          s"not ${TypeRepr.of[B].show(using Printer.TypeReprShortCode)}."
      )
    '{ FormPath[A, B](${ Expr(name) }) }

  private def selectedName[A: Type, B: Type](selector: Expr[A => B])(using Quotes): String =
    import quotes.reflect.*

    def directField(term: Term): Option[String] =
      term match
        case Inlined(_, _, inner) =>
          directField(inner)
        case Block(
              List(
                DefDef(_, List(TermParamClause(List(param))), _, Some(Select(qualifier, field)))
              ),
              Closure(_, _)
            ) if qualifier.symbol == param.symbol =>
          Some(field)
        case Block(_, inner) =>
          directField(inner)
        case Lambda(List(param), Select(qualifier, field)) if qualifier.symbol == param.symbol =>
          Some(field)
        case _ =>
          None

    directField(selector.asTerm).getOrElse(
      report.errorAndAbort("Marcel form fields must be selected directly, e.g. _.email")
    )
