package marcel.page

import scala.quoted.*
import scala.deriving.Mirror

object PageModelMacro:

  def derivedImpl[Page[+_]: Type](
      mirror: Expr[Mirror.SumOf[Page[Any]]]
  )(using quotes: Quotes): Expr[PageModel[Page]] =
    import quotes.reflect.*

    val pageType = TypeRepr.of[Page[Any]].dealias
    val pageSymbol = pageType.typeSymbol
    val children = pageSymbol.children

    def caseType(child: Symbol): TypeRepr =
      if child.isClassDef then child.typeRef else child.termRef

    def declaredModel(childType: TypeRepr): TypeRepr =
      childType.baseType(pageSymbol).dealias match
        case AppliedType(_, modelType :: Nil) => modelType.dealias
        case other =>
          report.errorAndAbort(
            s"PageModel.derived[${pageType.show}] could not read the model type from ${other.show}."
          )

    val problems = children.flatMap: child =>
      val childType = caseType(child)
      val modelType = declaredModel(childType)
      child.caseFields.find(_.name == "model") match
        case Some(modelField) =>
          val fieldType = childType.memberType(modelField).dealias
          Option.when(!(fieldType =:= modelType))(
            s"`${child.name}` declares Page[${modelType.show}] but its `model` field has type ${fieldType.show}."
          )
        case None =>
          Option.when(!(modelType =:= TypeRepr.of[Nothing]))(
            s"`${child.name}` is stateful but has no `model` field."
          )

    if problems.nonEmpty then
      report.errorAndAbort(
        (s"PageModel.derived[${pageType.show}]: every Page case must bind its exact model type." ::
          problems).mkString("\n- ")
      )

    '{ PageModel.uncheckedDerived[Page](using $mirror) }
