package marcel.cli.inspection.tasty

import marcel.cli.report.*
import scala.quoted.Quotes

/** Why a framework call's argument does not hold the value read from it. */
private[cli] enum CallDecodeError:
  case NotDeclared(parameter: FrameworkParameter)
  case NotSupplied(parameter: FrameworkParameter)
  case Omitted(parameter: FrameworkParameter)
  case Positional(parameter: FrameworkParameter)
  case NotStringLiteral(parameter: FrameworkParameter)
  case NotReference(parameter: FrameworkParameter)
  case UnknownCase(parameter: FrameworkParameter, symbol: String)

  def parameter: FrameworkParameter

/** A parameter the call gives no value the author wrote. */
private[cli] type MissingArgument =
  CallDecodeError.NotDeclared | CallDecodeError.NotSupplied | CallDecodeError.Omitted

/** An enum-case argument that is missing, not a reference, or no known case. */
private[cli] type EnumCaseError =
  MissingArgument | CallDecodeError.NotReference | CallDecodeError.UnknownCase

/** An undecodable call of the parameter's method: never the app's fault. */
private[cli] final case class InspectorFault(error: MissingArgument, source: SourceLocation)

/** Why a pass reads no value from a call: the app's issue or a fault. */
private[cli] enum CallFailure[+P]:
  case AppIssue(position: P, message: String)
  case Fault(fault: InspectorFault) extends CallFailure[Nothing]

/** A pass's outcomes split into values, app issues and faults, in order. */
private[cli] final case class CallOutcomes[+A, +I](
    values: List[A],
    issues: List[I],
    faults: List[InspectorFault]
)

private[cli] object CallOutcomes:
  def of[P, A, I](outcomes: List[Either[CallFailure[P], A]])(
      issue: (P, String) => I
  ): CallOutcomes[A, I] =
    CallOutcomes(
      outcomes.collect { case Right(value) => value },
      outcomes.collect { case Left(CallFailure.AppIssue(position, message)) =>
        issue(position, message)
      },
      outcomes.collect { case Left(CallFailure.Fault(fault)) => fault }
    )

/** A framework DSL call as written, its arguments read by parameter name. */
private[cli] final class FrameworkCall[Q <: Quotes & Singleton] private (using
    val quotes: Q
)(
    val term: quotes.reflect.Term,
    val callee: quotes.reflect.Symbol,
    val typeArguments: List[quotes.reflect.TypeRepr],
    writtenReceiver: Option[quotes.reflect.Term],
    writtenArguments: List[List[quotes.reflect.Term]],
    /** Inline bindings, lifted vals and imports read past to reach the call. */
    val bindings: List[quotes.reflect.Statement]
):
  import quotes.reflect.*

  def isOneOf(forms: Set[String]): Boolean = forms(callee.fullName)

  def isMemberOf(owners: Set[String]): Boolean = owners(callee.owner.fullName)

  def formIn[A](forms: Map[String, A]): Option[A] = forms.get(callee.fullName)

  lazy val method: FrameworkMethod = FrameworkMethod(callee.fullName)

  def position: Position = term.pos

  def arguments: List[Term] = writtenArguments.flatten.map(value)

  /** Each argument's call, read through that argument's own bindings. */
  def argumentCalls: List[Option[FrameworkCall[Q]]] = writtenArguments.flatten.map(nestedCall)

  def receiver: Option[Term] = writtenReceiver.map(value)

  def receiverCall: Option[FrameworkCall[Q]] =
    writtenReceiver.flatMap(nestedCall)

  private def nestedCall(term: Term): Option[FrameworkCall[Q]] =
    FrameworkCall.read[Q](term, bindings)

  /** The elements of a first argument that is a literal vararg list. */
  def literalElements: Option[List[Term]] =
    arguments.headOption.flatMap(FrameworkCall.varargElements(_))

  private def value(argument: Term): Term = FrameworkCall.peel(argument, bindings)._1

  /** The author's value for a parameter, given by name or by position. */
  def argument(parameter: FrameworkParameter): Either[MissingArgument, Term] =
    writtenArgument(parameter).map(value)

  /** Like [[argument]], read as a call through the argument's own bindings. */
  def argumentCall(
      parameter: FrameworkParameter
  ): Either[MissingArgument, Option[FrameworkCall[Q]]] =
    writtenArgument(parameter).map(nestedCall)

  private def writtenArgument(parameter: FrameworkParameter): Either[MissingArgument, Term] =
    supplied(parameter).flatMap { raw =>
      val omitted: MissingArgument = CallDecodeError.Omitted(parameter)
      Either.cond(!FrameworkCall.isDefaultGetter(value(raw)), raw, omitted)
    }

  /** Like [[argument]], but only when the author spelled the parameter name. */
  def namedArgument(
      parameter: FrameworkParameter
  ): Either[MissingArgument | CallDecodeError.Positional, Term] =
    argument(parameter).flatMap(found =>
      val positional: CallDecodeError.Positional = CallDecodeError.Positional(parameter)
      Either.cond(isNamed(parameter.name), found, positional)
    )

  /** Like [[argument]], with a parameter left to its default read as `None`. */
  def optionalArgument(
      parameter: FrameworkParameter
  ): Either[CallDecodeError.NotDeclared | CallDecodeError.NotSupplied, Option[Term]] =
    argument(parameter) match
      case Left(CallDecodeError.Omitted(_)) => Right(None)
      case Left(missing: (CallDecodeError.NotDeclared | CallDecodeError.NotSupplied)) =>
        Left(missing)
      case Right(found) => Right(Some(found))

  def stringLiteral(
      parameter: FrameworkParameter
  ): Either[MissingArgument | CallDecodeError.NotStringLiteral, String] =
    argument(parameter).flatMap(found =>
      val notLiteral: CallDecodeError.NotStringLiteral = CallDecodeError.NotStringLiteral(parameter)
      FrameworkCall.literalString(found).toRight(notLiteral)
    )

  /** The case an argument names, resolved by symbol through `cases`. */
  def enumCase[A](
      parameter: FrameworkParameter,
      cases: Map[String, A]
  ): Either[EnumCaseError, A] =
    for
      found <- argument(parameter): Either[EnumCaseError, Term]
      symbol <- FrameworkCall
        .referencedSymbol(found)
        .toRight[EnumCaseError](CallDecodeError.NotReference(parameter))
      value <- cases
        .get(symbol.fullName)
        .toRight[EnumCaseError](CallDecodeError.UnknownCase(parameter, symbol.fullName))
    yield value

  private def isNamed(name: String): Boolean =
    writtenArguments.flatten.exists {
      case NamedArg(`name`, _) => true
      case _ => false
    }

  private lazy val parameterLists: List[List[String]] =
    callee.paramSymss.filterNot(_.exists(_.isTypeParam)).map(_.map(_.name))

  def hasAllArgumentLists: Boolean = writtenArguments.size == parameterLists.size

  /** The value the call writes for one of its callee's value parameters. */
  def argumentFor(parameter: Symbol): Option[Term] =
    Option.when(parameter.owner == callee)(parameter.name).flatMap(written).map(value)

  private def supplied(
      parameter: FrameworkParameter
  ): Either[CallDecodeError.NotDeclared | CallDecodeError.NotSupplied, Term] =
    require(
      parameter.method == method,
      s"read ${parameter.name} of ${parameter.method.fullName} from a call of ${method.fullName}"
    )
    if !parameterLists.exists(_.contains(parameter.name)) then
      Left(CallDecodeError.NotDeclared(parameter))
    else written(parameter.name).toRight(CallDecodeError.NotSupplied(parameter))

  private def written(name: String): Option[Term] =
    val declaringList = parameterLists.indexWhere(_.contains(name))
    writtenArguments
      .lift(declaringList)
      .flatMap(values =>
        values
          .collectFirst { case NamedArg(`name`, raw) => raw }
          .orElse(values.lift(parameterLists(declaringList).indexOf(name)).filter {
            case _: NamedArg => false
            case _ => true
          })
      )

private[cli] object FrameworkCall:

  /** A call, or a bare reference read as a call without argument lists. */
  def of(using quotes: Quotes)(term: quotes.reflect.Term): Option[FrameworkCall[quotes.type]] =
    read[quotes.type](term, Nil)

  /** The call a body evaluates to, past statements its author writes first. */
  def resultOf(using
      quotes: Quotes
  )(term: quotes.reflect.Term): Option[FrameworkCall[quotes.type]] =
    import quotes.reflect.*
    of(term).orElse(term match
      case Block(_, expression) => resultOf(expression)
      case Inlined(_, _, expansion) => resultOf(expansion)
      case Typed(expression, _) => resultOf(expression)
      case _ => None)

  def value(using quotes: Quotes)(term: quotes.reflect.Term): quotes.reflect.Term =
    peel(term, Nil)._1

  /** The elements of a term that is a literal vararg list. */
  def varargElements(using
      quotes: Quotes
  )(term: quotes.reflect.Term): Option[List[quotes.reflect.Term]] =
    import quotes.reflect.*
    value(term) match
      case Repeated(elements, _) => Some(elements)
      case _ => None

  def lambda(using quotes: Quotes)(term: quotes.reflect.Term): Option[quotes.reflect.DefDef] =
    import quotes.reflect.*
    value(term) match
      case Block(List(definition: DefDef), _: Closure) => Some(definition)
      case Block(_, expression) => lambda(expression)
      case _ => None

  /** A whole string literal, never a computed or referenced string. */
  def stringLiteral(using quotes: Quotes)(term: quotes.reflect.Term): Option[String] =
    literalString(value(term))

  /** A string literal, or a reference whose type carries the constant. */
  def stringConstant(using quotes: Quotes)(term: quotes.reflect.Term): Option[String] =
    val found = value(term)
    literalString(found).orElse(ConstantTerm.string(using quotes)(found))

  def reference(using quotes: Quotes)(term: quotes.reflect.Term): Option[quotes.reflect.Symbol] =
    referencedSymbol(value(term))

  /** What a term's final expression names, past statements, never via a val. */
  def resultReference(using
      quotes: Quotes
  )(term: quotes.reflect.Term): Option[quotes.reflect.Symbol] =
    import quotes.reflect.*
    reference(term).orElse(value(term) match
      case Block(_, expression) => resultReference(expression)
      case _ => None)

  /** The name of the enum case a term refers to itself, never through a val. */
  def enumCaseName(using quotes: Quotes)(term: quotes.reflect.Term): Option[String] =
    Option.when(AppDefinitions.isEnumCase(term.symbol))(term.symbol.name)

  private def read[Q <: Quotes & Singleton](using
      quotes: Q
  )(
      term: quotes.reflect.Term,
      outer: List[quotes.reflect.Statement]
  ): Option[FrameworkCall[Q]] =
    import quotes.reflect.*
    val (call, bindings) = peel(term, outer)

    def lists(node: Term): List[List[Term]] = node match
      case Apply(function, values) => lists(function) :+ values
      case TypeApply(function, _) => lists(function)
      case _ => Nil

    def types(node: Term): List[TypeRepr] = node match
      case Apply(function, _) => types(function)
      case TypeApply(_, values) => values.map(_.tpe)
      case _ => Nil

    def receiverOf(node: Term): Option[Term] = node match
      case Apply(function, _) => receiverOf(function)
      case TypeApply(function, _) => receiverOf(function)
      case Select(qualifier, _) => Some(qualifier)
      case _ => None

    def isCallShape(node: Term): Boolean = node match
      case _: Apply | _: TypeApply | _: Select | _: Ident => true
      case _ => false

    Option.when(isCallShape(call) && call.symbol != Symbol.noSymbol)(
      new FrameworkCall[Q](call, call.symbol, types(call), receiverOf(call), lists(call), bindings)
    )

  private def peel(using
      quotes: Quotes
  )(
      term: quotes.reflect.Term,
      bindings: List[quotes.reflect.Statement]
  ): (quotes.reflect.Term, List[quotes.reflect.Statement]) =
    import quotes.reflect.*

    def isCompilerLiftedOrImport(statement: Statement): Boolean = statement match
      case _: Import => true
      case value: ValDef =>
        value.rhs.nonEmpty &&
        (value.symbol.flags.is(Flags.Synthetic) || value.symbol.flags.is(Flags.Artifact))
      case _ => false

    def boundValue(symbol: Symbol): Option[Term] =
      bindings.collectFirst { case value: ValDef if value.symbol == symbol => value.rhs }.flatten

    term match
      case Inlined(_, inlineBindings, expansion) => peel(expansion, bindings ++ inlineBindings)
      case Typed(expression, _) => peel(expression, bindings)
      case NamedArg(_, expression) => peel(expression, bindings)
      case Block(statements, expression) if statements.forall(isCompilerLiftedOrImport) =>
        peel(expression, bindings ++ statements)
      case ident: Ident =>
        boundValue(ident.symbol).fold((ident, bindings))(value => peel(value, bindings))
      case other => (other, bindings)

  private def literalString(using quotes: Quotes)(term: quotes.reflect.Term): Option[String] =
    import quotes.reflect.*
    term match
      case Literal(StringConstant(found)) => Some(found)
      case _ => None

  private def referencedSymbol(using
      quotes: Quotes
  )(term: quotes.reflect.Term): Option[quotes.reflect.Symbol] =
    import quotes.reflect.*
    term match
      case _: Ident | _: Select => Option.when(term.symbol != Symbol.noSymbol)(term.symbol)
      case _ => None

  /** Compiler default getters stand in for arguments the author omitted. */
  private def isDefaultGetter(using quotes: Quotes)(term: quotes.reflect.Term): Boolean =
    import quotes.reflect.*
    val symbol = term.symbol
    symbol != Symbol.noSymbol && symbol.name.contains("$default$")
