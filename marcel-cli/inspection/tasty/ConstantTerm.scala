package marcel.cli.inspection.tasty

import scala.quoted.Quotes

/** Resolve compile-time string constants from TASTy terms and literal types. */
private[cli] object ConstantTerm:
  def string(using quotes: Quotes)(term: quotes.reflect.Term): Option[String] =
    import quotes.reflect.*
    term.tpe.widenTermRefByName.dealias match
      case ConstantType(StringConstant(value)) => Some(value)
      case _ => None
