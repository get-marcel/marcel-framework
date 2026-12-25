package marcel.handlers

import marcel.handlers.CommandHandler

import scala.quoted.*

/** Macro implementation for `HandlersConvention[S, H]`. Walks the tuple type `H` element-by-
  * element and validates the suffix convention against each handler's spec type. The naming rule
  * itself enforces uniqueness (two handlers for the same spec would have the same name, which Scala
  * disallows), so no separate duplicate check is needed.
  *
  * Lives in its own file because Scala 3 macros must be defined in a separate compilation unit from
  * the inline given that calls them.
  */
object HandlersConventionMacro:

  def deriveImpl[S: Type, Ports: Type, H: Type](using
      q: Quotes
  ): Expr[HandlersConvention[S, Ports, H]] =
    import q.reflect.*

    val tupleElems = readTupleElems[H]
    val commandHandlerSym = TypeRepr.of[CommandHandler[Any, Any, Any, Any, Any]].typeSymbol

    // Note: an explicit "duplicate spec in tuple" check would be dead code under the naming
    // rule below — every handler must be named `<SpecBase>Handler`, and two distinct handlers
    // with the same spec would have the same conventional name, which Scala wouldn't allow in
    // the first place. The naming rule alone enforces uniqueness statically.

    tupleElems.foreach { handlerType =>
      val handlerSym = handlerType.typeSymbol

      // Skip anonymous / pureHandler-style entries: when an app writes `pureHandler(SomeCommand)`
      // inside the tuple, the static type at that slot is `CommandHandler[S, Any, A]` itself
      // rather than a named subclass. The convention applies only to named handlers — anonymous
      // ones are exempt because there's no class identifier for the agent to misname.
      if handlerSym == commandHandlerSym then ()
      else
        val handlerName = handlerSym.name.stripSuffix("$")

        // Find the spec via the handler's CommandHandler[S, AuthContext, Ports, A, P] base type. Every
        // handler ultimately extends CommandHandler[?, ?, ?, A, ?]; we extract A (the fourth type
        // argument).
        val baseApplied = handlerType.baseType(commandHandlerSym)
        val argsType: TypeRepr = baseApplied match
          case AppliedType(_, List(_, _, _, a, _)) => a
          case _ =>
            report.errorAndAbort(
              s"HandlersConvention: $handlerName must extend CommandHandler[S, AuthContext, Ports, A, P] " +
                s"(could not resolve the args type)."
            )

        val specName = argsType.typeSymbol.name

        // (1) Spec name must end in `Command`.
        if !specName.endsWith("Command") then
          report.errorAndAbort(
            s"HandlersConvention: spec '$specName' must end in 'Command' (the suffix is part of " +
              s"the wire name; CommandSpec.name defaults to the spec class name). Rename the " +
              s"args/spec object to '${specName}Command' (and the matching handler to " +
              s"'${specName}Handler')."
          )

        // (2) Handler name must be `<specBase>Handler` where `specBase = specName - "Command"`.
        val expectedHandler = specName.stripSuffix("Command") + "Handler"
        if handlerName != expectedHandler then
          report.errorAndAbort(
            s"HandlersConvention: handler '$handlerName' must be named '$expectedHandler' to " +
              s"match spec '$specName'. Convention: '<X>Command' + '<X>Handler' (NOT " +
              s"'<X>CommandHandler'). Rename the handler to '$expectedHandler'."
          )
    }

    '{ new HandlersConvention[S, Ports, H] {} }

  /** Decompose a Tuple type into its element types via type pattern matching. Works uniformly for
    * both cons-form (`A *: B *: EmptyTuple`) and the desugared `Tuple2[A, B]` / `Tuple3[A, B, C]`
    * etc. literals — the type matcher peels via the `*:` extractor, which the typechecker
    * recognises for any `Tuple` subtype.
    */
  private def readTupleElems[T: Type](using q: Quotes): List[q.reflect.TypeRepr] =
    import q.reflect.*
    Type.of[T] match
      case '[h *: t] => TypeRepr.of[h] :: readTupleElems[t]
      case '[EmptyTuple] => Nil
      case _ =>
        report.errorAndAbort(
          s"HandlersConvention: expected a Tuple, got ${TypeRepr.of[T].show}."
        )
