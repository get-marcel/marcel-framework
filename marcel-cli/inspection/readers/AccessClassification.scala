package marcel.cli.inspection.readers

import cats.data.{NonEmptyList, NonEmptySet}
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.naming.*

import scala.quoted.Quotes

/** Classifies access builders by resolved TASTy symbols. */
private[cli] object AccessClassification:

  /** Scopes named by scope builders; unreadable if any one cannot be read. */
  private enum ScopeSet:
    case Readable(scopes: NonEmptySet[String])
    case Unreadable

    def union(other: ScopeSet): ScopeSet = (this, other) match
      case (Readable(left), Readable(right)) => Readable(left | right)
      case _ => Unreadable

    def access(mode: ScopeMode): ActualAccess = this match
      case Readable(scopes) => ActualAccess.Scoped(scopes, mode)
      case Unreadable => ActualAccess.UnreadableScope

  /** A rule's access, or Custom when it cannot be modelled exactly. */
  private enum AccessShape:
    case Public, Authenticated, Custom
    case AnyOf(scopes: ScopeSet)
    case AllOf(scopes: ScopeSet)

    /** Only any-of scope rules stay exact under `.or`. */
    def or(other: AccessShape): AccessShape = (this, other) match
      case (AnyOf(left), AnyOf(right)) => AnyOf(left.union(right))
      case _ => Custom

    def access: ActualAccess = this match
      case Public => ActualAccess.Public
      case Authenticated => ActualAccess.Authenticated
      case Custom => ActualAccess.Custom
      case AnyOf(scopes) => scopes.access(ScopeMode.Any)
      case AllOf(scopes) => scopes.access(ScopeMode.All)

  /** A builder or any-of scope .or chain, without return; else custom. */
  def classify(using
      quotes: Quotes
  )(
      rule: Option[FrameworkCall[quotes.type]],
      framework: FrameworkSymbols[quotes.type]
  ): ActualAccess =
    import quotes.reflect.*

    def fullNameOf(term: Term): Option[String] =
      Option(term.symbol).filter(_ != Symbol.noSymbol).map(_.fullName)

    def scopeArguments(term: Term): List[Term] =
      FrameworkCall.value(term) match
        case Repeated(elements, _) => elements.flatMap(scopeArguments)
        case other => List(other)

    /** Only resolved MarcelScope enum cases count as scope declarations. */
    def scopeCase(term: Term): Option[String] =
      FrameworkCall
        .enumCaseName(term)
        .filter(_ =>
          framework.isTypeConformingToAny(term.tpe.widen, Set(FrameworkMarker.MarcelScope))
        )
        .map(CaseName.kebab)

    def readScope(term: Term): Option[String] =
      scopeCase(term).orElse(fullNameOf(term).flatMap(FrameworkTypes.FrameworkScopeForms.get))

    def scopeSetOf(arguments: List[Term]): Option[ScopeSet] =
      NonEmptyList
        .fromList(arguments.flatMap(scopeArguments))
        .map(
          _.traverse(readScope)
            .fold(ScopeSet.Unreadable)(scopes => ScopeSet.Readable(scopes.toNes))
        )

    def builderShape(builder: AccessBuilder, arguments: List[Term]): AccessShape =
      builder match
        case AccessBuilder.PublicWithOptionalActor | AccessBuilder.Public => AccessShape.Public
        case AccessBuilder.Authenticated => AccessShape.Authenticated
        case AccessBuilder.SameUser => AccessShape.Custom
        case AccessBuilder.RequireScope | AccessBuilder.RequireAnyScope =>
          scopeSetOf(arguments).fold(AccessShape.Custom)(AccessShape.AnyOf(_))
        case AccessBuilder.RequireAllScopes =>
          scopeSetOf(arguments).fold(AccessShape.Custom)(AccessShape.AllOf(_))

    def callShape(call: FrameworkCall[quotes.type]): AccessShape =
      (call.formIn(FrameworkTypes.AccessBuilderForms), call.receiverCall, call.argumentCalls) match
        case (Some(builder), _, _) => builderShape(builder, call.arguments)
        case (None, Some(receiver), List(other))
            if call.isOneOf(FrameworkTypes.AccessRuleOrForms) =>
          callShape(receiver).or(shapeOf(other))
        case _ => AccessShape.Custom

    def shapeOf(call: Option[FrameworkCall[quotes.type]]): AccessShape =
      call.fold(AccessShape.Custom)(callShape)

    def canReturnEarly(call: FrameworkCall[quotes.type]): Boolean =
      (call.term :: call.bindings).exists(tree =>
        TreeSearch.hasMatch(tree) {
          case _: Return => true
          case _ => false
        }
      )

    shapeOf(rule.filterNot(canReturnEarly)).access

  /** Returns the first selected field from a selector lambda. */
  def selectorField(using quotes: Quotes)(term: quotes.reflect.Term): Option[String] =
    import quotes.reflect.*

    def field(node: Tree): Option[String] =
      node match
        case Select(_: Ident, name) => Some(name)
        case Select(qualifier, _) => field(qualifier)
        case Apply(function, _) => field(function)
        case TypeApply(function, _) => field(function)
        case Typed(expression, _) => field(expression)
        case Inlined(_, _, expansion) => field(expansion)
        case Block(_, expression) => field(expression)
        case _ => None

    FrameworkCall.lambda(term).flatMap(_.rhs).flatMap(field)
