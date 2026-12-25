package marcel.simulator

import marcel.core.CommandSpec

import scala.quoted.{Expr, Quotes, Type}

private[simulator] object CommandNameMacro:

  def deriveCommandName[P: Type](using quotes: Quotes): Expr[CommandNameOf[P]] =
    import quotes.reflect.*

    val argsSymbol = TypeRepr.of[P].typeSymbol
    val specSymbol = argsSymbol.companionModule

    if specSymbol.isNoSymbol then
      report.errorAndAbort(
        s"${argsSymbol.name} has no companion object, so the simulator cannot find the " +
          s"CommandSpec that gives it a wire name. A command is a `case class ${argsSymbol.name}` " +
          s"plus an `object ${argsSymbol.name} extends CommandSpec[...]` next to it."
      )

    val specReference = Ref(specSymbol)
    // Every `CommandSpec[Schema, AuthContext, P, Proof]` conforms to this one bound; nothing with
    // a different args type does.
    if !(specReference.tpe <:< TypeRepr.of[CommandSpec[Nothing, Nothing, P, Any]]) then
      report.errorAndAbort(
        s"object ${specSymbol.name} is not the CommandSpec for ${argsSymbol.name}, so the " +
          s"simulator cannot post it by name. Declare `object ${argsSymbol.name} extends " +
          s"CommandSpec[Schema, AuthContext, ${argsSymbol.name}, Proof]` (usually through the app's " +
          "`Authed` / `Public` alias)."
      )

    val spec = specReference.asExprOf[CommandSpec[Nothing, Nothing, P, Any]]
    '{ new CommandNameOf[P]($spec.name) }
