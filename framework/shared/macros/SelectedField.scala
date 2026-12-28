package marcel.macros

import scala.quoted.*

/** The field that a selector lambda reads directly, when it is no more than that. */
private[marcel] object SelectedField:

  /** `Some("tableId")` for `_.tableId`, and None for a computed value or an alias in the body. */
  inline def nameOf[A, B](inline selector: A => B): Option[String] = ${ nameImpl[A, B]('selector) }

  private def nameImpl[A: Type, B: Type](selector: Expr[A => B])(using
      Quotes
  ): Expr[Option[String]] =
    import quotes.reflect.*

    def selected(term: Term): Option[String] = term match
      case Inlined(_, _, inner) => selected(inner)
      case Lambda(List(parameter), body) =>
        body match
          case Select(source, field) if source.symbol == parameter.symbol => Some(field)
          case _ => None
      case Block(_, inner) => selected(inner)
      case _ => None

    val persisted = TypeRepr.of[A].typeSymbol.caseFields.map(_.name)
    Expr(selected(selector.asTerm).filter(persisted.contains))
