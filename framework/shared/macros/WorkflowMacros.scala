package marcel.macros

import scala.quoted.*

/** Compile-time helpers for `Transitions.apply`. Lives in its own file because Scala 3 macros must
  * be defined in a separate compilation unit from where they are invoked.
  */
object WorkflowMacros:

  /** Extract the field name from a direct selector lambda (`_.status`). Anything other than a
    * direct field access on the entity is a compile error — the writer needs a concrete field name
    * to enforce against.
    */
  inline def fieldNameOf[E, Status](inline selector: E => Status): String =
    ${ fieldNameImpl[E, Status]('selector) }

  private def fieldNameImpl[E: Type, Status: Type](selector: Expr[E => Status])(using
      Quotes
  ): Expr[String] =
    import quotes.reflect.*

    SelectedField.selectedBy(selector) match
      case Some(field) => Expr(field)
      case None =>
        report.errorAndAbort(
          "Transitions: the workflow field must be selected directly, e.g. `_.status`"
        )
