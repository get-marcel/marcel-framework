package marcel.macros

import scala.quoted.*

/** Compile-time helper for `EntityView.referencing`. Lives in its own file because Scala 3 macros
  * must be defined in a separate compilation unit from where they are invoked.
  *
  * Lifts a direct field-selector lambda (`_.chatId`) to the literal field name (`"chatId"`) so the
  * reverse-ref lookup has a concrete JSON key to index against. Only a single field access off the
  * lambda parameter is accepted; anything else (a method call, a nested path, a computed value) is
  * a compile error — the index keys on one field name, not an arbitrary expression.
  */
object ReverseRefMacro:

  inline def fieldNameOf[A, R](inline selector: A => R): String =
    ${ fieldNameImpl[A, R]('selector) }

  private def fieldNameImpl[A: Type, R: Type](selector: Expr[A => R])(using
      Quotes
  ): Expr[String] =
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

    directField(selector.asTerm) match
      case Some(field) =>
        // A body-defined alias (`def effectiveParentId = parentId`, a plain `val`) is also a direct
        // Select, but it is NOT a persisted field: the index only knows `EntityDef.fields` (the
        // constructor case fields), so accepting it would compile and then silently return Nil.
        val caseFields = TypeRepr.of[A].typeSymbol.caseFields.map(_.name).toSet
        if caseFields(field) then Expr(field)
        else
          report.errorAndAbort(
            s"referencing: '$field' is not a persisted field of ${Type.show[A]} — only " +
              "constructor case fields are indexed. Select the underlying ref field directly " +
              "instead of a body-defined alias."
          )
      case None =>
        report.errorAndAbort(
          "referencing: the ref field must be selected directly, e.g. " +
            "`db.chatMessages.referencing(_.chatId, thread.id)`. A method call or nested path is " +
            "not a field the reverse-ref index can key on."
        )
