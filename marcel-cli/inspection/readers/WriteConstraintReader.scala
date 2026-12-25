package marcel.cli.inspection.readers

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import scala.quoted.Quotes

/** Extract literal constraints without inspecting predicate bodies. */
private[cli] object WriteConstraintReader:
  private val RequiresLiterals: String =
    "WriteConstraint.on requires literal named ruleId and code arguments"

  private val NotInline: String =
    "is non-normalizable: inline literal WriteConstraint.on declarations are required"

  /** Registration is stamped after `AppMain.writeConstraints` is resolved. */
  def read(using
      quotes: Quotes
  )(
      name: String,
      rhs: Option[quotes.reflect.Term],
      declaration: SourceLocation,
      locate: quotes.reflect.Position => Option[SourceLocation]
  ): CallOutcomes[ActualWriteConstraint, ActualWriteConstraintIssue] =
    import quotes.reflect.*

    type Call = FrameworkCall[quotes.type]
    type Failure = CallFailure[Position]

    val immutableSetClass: Symbol = TypeRepr.of[Set[Any]].dealias.typeSymbol

    def location(position: Position): SourceLocation = locate(position).getOrElse(declaration)

    def issue(position: Position, message: String): Failure =
      CallFailure.AppIssue(position, message)

    def fault(call: Call, error: MissingArgument): Failure =
      CallFailure.Fault(InspectorFault(error, location(call.position)))

    /** Accept only literal immutable `Set(...)` and `Set.empty` calls. */
    def literalSet(call: Call): Option[List[Term]] =
      if call.isOneOf(FrameworkTypes.SetEmptyForms) then Some(Nil)
      else if call.isOneOf(FrameworkTypes.SetApplyForms) &&
        call.term.tpe.widen.dealias.typeSymbol == immutableSetClass
      then call.literalElements
      else None

    /** Reject computed sets to avoid under-reporting runtime enforcement. */
    def setArgument(
        call: Call,
        parameter: FrameworkParameter
    ): Either[Failure, Option[(Term, List[Term])]] =
      call.optionalArgument(parameter) match
        case Left(error) => Left(fault(call, error))
        case Right(None) => Right(None)
        case Right(Some(value)) =>
          FrameworkCall.of(value).flatMap(literalSet) match
            case Some(elements) => Right(Some(value -> elements))
            case None if TreeSearch.hasCall(value)(literalSet(_).isDefined) =>
              Left(
                issue(
                  value.pos,
                  s"WriteConstraint.on ${parameter.name} must be a single literal Set(...) argument"
                )
              )
            case None =>
              Left(
                issue(
                  value.pos,
                  s"WriteConstraint.on ${parameter.name} requires one literal Set(...) or Set.empty argument"
                )
              )

    /** Deduplicate literal elements to match the runtime `Set`. */
    def elementsOf[Element](
        found: Option[(Term, List[Term])],
        message: String
    )(decode: Term => Option[Element]): Either[Failure, List[Element]] =
      found.toList.flatMap(_._2).foldLeft[Either[Failure, List[Element]]](Right(Nil)) {
        (acc, element) =>
          for
            values <- acc
            value <- decode(element).toRight(issue(element.pos, message))
          yield if values.contains(value) then values else values :+ value
      }

    def verbsOf(
        found: Option[(Term, List[Term])]
    ): Either[Failure, List[ContractMutationVerb]] =
      found match
        case None => Right(FrameworkTypes.DefaultMutationVerbs)
        case Some((value, Nil)) =>
          Left(
            issue(
              value.pos,
              "WriteConstraint.on verbs requires at least one literal MutationVerb value"
            )
          )
        case Some(_) =>
          elementsOf(
            found,
            "WriteConstraint.on verbs elements must each be a literal MutationVerb value"
          )(element =>
            FrameworkCall
              .reference(element)
              .flatMap(symbol => FrameworkTypes.MutationVerbForms.get(symbol.fullName))
          )

    def fieldsOf(found: Option[(Term, List[Term])]): Either[Failure, List[String]] =
      elementsOf(found, "WriteConstraint.on fields elements must each be a string literal")(
        FrameworkCall.stringConstant(_)
      )

    /** Constraint identity fields must be named to avoid transposition. */
    def identityField(call: Call, parameter: FrameworkParameter): Either[Failure, String] =
      call.namedArgument(parameter) match
        case Left(missing: MissingArgument) => Left(fault(call, missing))
        case Left(CallDecodeError.Positional(_)) => Left(issue(call.position, RequiresLiterals))
        case Right(value) =>
          FrameworkCall.stringConstant(value).toRight(issue(call.position, RequiresLiterals))

    def constraint(call: Call): Either[Failure, ActualWriteConstraint] =
      for
        entityRef <- call.typeArguments.headOption
          .map(_.dealias.typeSymbol.name)
          .toRight(issue(call.position, "WriteConstraint.on must name a literal entity type"))
        ruleId <- identityField(call, FrameworkTypes.WriteConstraintRuleId)
        code <- identityField(call, FrameworkTypes.WriteConstraintCode)
        verbArgument <- setArgument(call, FrameworkTypes.WriteConstraintVerbs)
        fieldArgument <- setArgument(call, FrameworkTypes.WriteConstraintFields)
        verbs <- verbsOf(verbArgument)
        fields <- fieldsOf(fieldArgument)
      yield ActualWriteConstraint(
        ruleId,
        code,
        entityRef,
        verbs,
        fields,
        registered = false,
        location(call.position)
      )

    def notLiteral(position: Option[Position]): ActualWriteConstraintIssue =
      ActualWriteConstraintIssue(
        s"write constraint set '$name' must be a literal WriteConstraintSet(...) value",
        position.map(location).getOrElse(declaration)
      )

    rhs match
      case None => CallOutcomes(Nil, List(notLiteral(None)), Nil)
      case Some(body) =>
        FrameworkCall.of(body).filter(_.isOneOf(FrameworkTypes.WriteConstraintSetApplyForms)) match
          case None => CallOutcomes(Nil, List(notLiteral(Some(FrameworkCall.value(body).pos))), Nil)
          case Some(set) =>
            set.literalElements match
              case None =>
                CallOutcomes(
                  Nil,
                  List(
                    ActualWriteConstraintIssue(
                      s"write constraint set '$name' has an uninspectable literal body",
                      location(set.position)
                    )
                  ),
                  Nil
                )
              case Some(elements) =>
                val declarations = elements.map(element =>
                  FrameworkCall.of(element).filter(_.isOneOf(FrameworkTypes.WriteConstraintOnForms))
                )
                val constraintOutcomes = declarations.flatten.map(constraint)
                val opaque = Option.when(declarations.exists(_.isEmpty))(
                  ActualWriteConstraintIssue(
                    s"write constraint set '$name' $NotInline",
                    declaration
                  )
                )
                val split = CallOutcomes.of(constraintOutcomes)((position, message) =>
                  ActualWriteConstraintIssue(message, location(position))
                )
                split.copy(issues = split.issues ++ opaque)
