package marcel.macros

import scala.quoted.*

private[marcel] object SelectedField:

  /** `Some("tableId")` for `_.tableId`, and None for a computed value or an alias in the body. */
  inline def nameOf[A, B](inline selector: A => B): Option[String] = ${ nameImpl[A, B]('selector) }

  private def nameImpl[A: Type, B: Type](selector: Expr[A => B])(using
      Quotes
  ): Expr[Option[String]] =
    import quotes.reflect.*
    val persisted = TypeRepr.of[A].typeSymbol.caseFields.map(_.name)
    Expr(selectedBy(selector).filter(persisted.contains))

  /** The member, persisted or not, that `selector` reads directly off its parameter. */
  def selectedBy(selector: Expr[Any])(using Quotes): Option[String] =
    import quotes.reflect.*

    def directField(term: Term): Option[String] =
      term match
        case Inlined(_, _, inner) => directField(inner)
        case Block(
              List(
                DefDef(_, List(TermParamClause(List(param))), _, Some(Select(qualifier, field)))
              ),
              Closure(_, _)
            ) if qualifier.symbol == param.symbol =>
          Some(field)
        case Block(_, inner) => directField(inner)
        case Lambda(List(param), Select(qualifier, field)) if qualifier.symbol == param.symbol =>
          Some(field)
        case _ => None

    directField(selector.asTerm)
