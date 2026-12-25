package marcel.i18n

import scala.quoted.*

/** The macro implementations behind the client's `t` / `tn` / `fmt`.
  *
  * They live here, in a Scala.js-only file, for one reason: their RESULT mentions `I18n.current`,
  * which exists only in the browser. Everything they check is shared — a definition consumed on the
  * client and one consumed on the server are checked the same way — plus the eager-field rule,
  * which is client-only because `I18n.current` is the only catalog that is swapped after boot.
  *
  * Separate from `i18n.scala` because a macro cannot be expanded in the file that implements it.
  */
object ClientI18nMacro:

  def textImpl[Names <: Tuple: Type](
      definition: Expr[CopyText[Names]],
      args: Expr[Seq[(String, ArgValue)]]
  )(using quotes: Quotes): Expr[Translated] =
    import quotes.reflect.*
    MessageMacro.requireLazyEvaluation()
    CopyMacro.checkArguments(
      "t(...)",
      CopyMacro.readNames(TypeRepr.of[Names]),
      args,
      isCountInjected = false
    )
    '{ I18n.current.render(Message.fromChecked($definition, Message.argMap($args))) }

  def pluralImpl[Names <: Tuple: Type](
      count: Expr[Long],
      definition: Expr[CopyPlural[Names]],
      args: Expr[Seq[(String, ArgValue)]]
  )(using quotes: Quotes): Expr[Translated] =
    import quotes.reflect.*
    MessageMacro.requireLazyEvaluation()
    CopyMacro.checkArguments(
      "tn(...)",
      CopyMacro.readNames(TypeRepr.of[Names]),
      args,
      isCountInjected = true
    )
    '{
      I18n.current.render(Message.pluralFromChecked($count, $definition, Message.argMap($args)))
    }

  def formatImpl(using Quotes): Expr[LocaleFormat] =
    MessageMacro.requireLazyEvaluation()
    '{ I18n.current.format }

  def messagesImpl(using Quotes): Expr[Messages] =
    MessageMacro.requireLazyEvaluation()
    '{ I18n.current }
