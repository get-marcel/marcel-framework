package marcel.cli.inspection.readers

import marcel.forms.IntervalEndpoint
import marcel.values.DateTimeInterval
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import scala.quoted.Quotes

/** Match literal temporal rules by resolved TASTy symbols. */
private[cli] object TemporalRuleReader:
  private val NotARule: String = "temporal rule must start with TemporalRule.at[Entity](...)"
  private val NotTerminal: String = "temporal rule must end in literal .emit or .escalate"
  private val AlreadyPastNotLiteral: String =
    ".ifAlreadyPast must name AlreadyPast.Skip or AlreadyPast.FireNow literally"
  private val AlreadyPastMissing: String =
    "temporal rule must answer .ifAlreadyPast before its terminal call"

  private enum DurationSite:
    case Hop(direction: TemporalDirection)
    case Step(direction: TemporalDirection)

    def direction: TemporalDirection

    def call: String = this match
      case Hop(direction) => TemporalBuilderHop.Shift(direction).call
      case Step(direction) => TemporalStepKind.Shift(direction).call

    def opposite: DurationSite = this match
      case Hop(direction) => Hop(direction.opposite)
      case Step(direction) => Step(direction.opposite)

    def zeroRemedy: String = this match
      case Hop(_) => s"drop the $call hop"
      case Step(_) => s"use ${TemporalStepKind.AtDeadline.call}"

  /** True when the body is a literal `TemporalRules.of(...)` call. */
  def isLiteralRuleSet(using quotes: Quotes)(rhs: Option[quotes.reflect.Term]): Boolean =
    rhs.flatMap(FrameworkCall.of(_)).exists(_.isOneOf(FrameworkTypes.TemporalRulesOfForms))

  /** Registration is stamped after `AppMain.temporalRules` is resolved. */
  def read(using
      quotes: Quotes
  )(
      name: String,
      rhs: Option[quotes.reflect.Term],
      declaration: SourceLocation,
      locate: quotes.reflect.Position => Option[SourceLocation],
      framework: FrameworkSymbols[quotes.type]
  ): CallOutcomes[ActualTemporalRule, ActualTemporalRuleIssue] =
    import quotes.reflect.*

    type Call = FrameworkCall[quotes.type]

    /** Terminal rules must resolve the past-time policy before emission. */
    final case class Anchor(
        entityRef: String,
        key: String,
        anchor: TemporalAnchor,
        offsetMillis: Long,
        whenAlreadyPast: Option[AlreadyPast]
    )

    final case class ParsedStep(key: String, offsetMillis: Long, position: Position)

    type Failure = CallFailure[Position]

    def location(position: Position): SourceLocation = locate(position).getOrElse(declaration)

    def issue(position: Position, message: String): Failure =
      CallFailure.AppIssue(position, message)

    def fault(call: Call, error: MissingArgument): Failure =
      CallFailure.Fault(InspectorFault(error, location(call.position)))

    def argumentOf(call: Call, parameter: FrameworkParameter): Either[Failure, Term] =
      call.argument(parameter).left.map(fault(call, _))

    def literalAmount(term: Term): Option[Long] =
      FrameworkCall.value(term) match
        case Literal(IntConstant(amount)) => Some(amount.toLong)
        case Literal(LongConstant(amount)) => Some(amount)
        case _ => None

    /** Read literal finite durations in supported Scala spellings. */
    def signedOffsetMillis(term: Term, site: DurationSite): Either[Failure, Long] =
      val position = FrameworkCall.value(term).pos
      val parsed: Option[(Long, String)] = FrameworkCall.of(term).flatMap { call =>
        if call.isMemberOf(Set(FrameworkTypes.DurationConversions)) then
          call.receiverCall
            .map(_.arguments)
            .collect { case List(amount) => amount }
            .flatMap(literalAmount)
            .map(_ -> call.callee.name)
        else if call.isOneOf(FrameworkTypes.DurationApplyForms) then
          call.arguments match
            case List(amount, unit) =>
              for
                found <- literalAmount(amount)
                spelling <- FrameworkCall.stringLiteral(unit)
              yield found -> spelling
            case _ => None
        else None
      }

      parsed match
        case None =>
          Left(issue(position, "temporal offset must be a whole literal finite duration"))
        case Some((amount, rawUnit)) =>
          temporalUnit(rawUnit) match
            case None => Left(issue(position, s"unsupported temporal duration unit '$rawUnit'"))
            case Some(unit) =>
              TemporalSpan
                .of(amount, unit)
                .map(span => site.direction.signed(span.millis))
                .left
                .map(error => issue(position, coderMessage(error, site)))

    def root(call: Call): Either[Failure, Anchor] =
      for
        at <- call.receiverCall
          .filter(_.isOneOf(FrameworkTypes.TemporalRuleAtForms))
          .toRight(issue(call.position, NotARule))
        entityRef <- at.typeArguments.headOption
          .map(_.dealias.typeSymbol.name)
          .toRight(issue(at.position, "temporal rule must specify a literal entity type"))
        selector <- argumentOf(call, FrameworkTypes.AtBuilderField)
        anchor <- intervalAnchor(selector)
          .orElse(AccessClassification.selectorField(using quotes)(selector).map(TemporalAnchor(_)))
          .toRight(issue(call.position, "temporal anchor must be a direct entity field selector"))
        key <- call.stringLiteral(FrameworkTypes.AtBuilderKey).left.map {
          case CallDecodeError.NotStringLiteral(_) =>
            issue(call.position, "temporal rule key must be a whole string literal")
          case missing: MissingArgument => fault(call, missing)
        }
      yield Anchor(entityRef, key, anchor, 0L, None)

    def intervalAnchor(selector: Term): Option[TemporalAnchor] =
      def endpointOf(interval: Term, name: String): Option[IntervalEndpoint] =
        IntervalEndpoint.values
          .find(TemporalAnchor.endpointName(_) == name)
          .filter(_ => interval.tpe.widen.dealias =:= TypeRepr.of[DateTimeInterval])
      def lambdaBody(term: Term): Option[(Symbol, Term)] =
        FrameworkCall.lambda(term).flatMap { definition =>
          definition.termParamss.flatMap(_.params) match
            case List(parameter) =>
              definition.rhs.map(body => parameter.symbol -> FrameworkCall.value(body))
            case _ => None
        }
      def isOptionMap(map: Term): Boolean =
        map.symbol.owner == TypeRepr.of[Option[?]].typeSymbol
      def isParameter(receiver: Term, parameter: Symbol): Boolean = receiver match
        case ident: Ident => ident.symbol == parameter
        case _ => false
      def mappedEndpoint(field: String, endpointSelector: Term): Option[TemporalAnchor] =
        lambdaBody(endpointSelector)
          .flatMap {
            case (parameter, Select(receiver, name)) if isParameter(receiver, parameter) =>
              endpointOf(receiver, name)
            case _ => None
          }
          .map(endpoint => TemporalAnchor(field, Some(endpoint)))
      lambdaBody(selector).flatMap {
        case (row, Select(interval @ Select(receiver, field), name))
            if isParameter(receiver, row) =>
          endpointOf(interval, name).map(endpoint => TemporalAnchor(field, Some(endpoint)))
        case (
              row,
              Apply(TypeApply(map @ Select(Select(receiver, field), "map"), _), List(endpoint))
            ) if isParameter(receiver, row) && isOptionMap(map) =>
          mappedEndpoint(field, endpoint)
        case _ => None
      }

    def receiverAnchor(call: Call): Either[Failure, Anchor] =
      call.receiverCall match
        case Some(receiver) => anchor(receiver)
        case None =>
          Left(
            call.receiver.fold(issue(call.position, NotARule))(receiver =>
              issue(receiver.pos, unsupportedHop(receiver, None))
            )
          )

    def anchor(call: Call): Either[Failure, Anchor] =
      if call.isOneOf(FrameworkTypes.AtBuilderApplyForms) then root(call)
      else
        def parent: Either[Failure, Anchor] = receiverAnchor(call)

        def shift(site: DurationSite): Either[Failure, Anchor] =
          for
            base <- parent
            value <- argumentOf(call, FrameworkTypes.shiftDuration(site.direction))
            millis <- signedOffsetMillis(value, site)
            combined <- TemporalOffset
              .add(base.offsetMillis, millis)
              .left
              .map(error => issue(call.position, coderMessage(error)))
          yield base.copy(offsetMillis = combined)

        /** The contract reads only literal `AlreadyPast` policy values. */
        def policy: Either[Failure, Anchor] =
          for
            base <- parent
            value <- argumentOf(call, FrameworkTypes.AlreadyPastPolicy)
            chosen <- FrameworkCall
              .reference(value)
              .flatMap(symbol => FrameworkTypes.AlreadyPastForms.get(symbol.fullName))
              .toRight(issue(call.position, AlreadyPastNotLiteral))
          yield base.copy(whenAlreadyPast = Some(chosen))

        call.formIn(FrameworkTypes.TemporalBuilderForms) match
          case Some(TemporalBuilderHop.Shift(direction)) => shift(DurationSite.Hop(direction))
          // Neutral-hop presence matters; their values stay opaque.
          case Some(TemporalBuilderHop.OnlyWhile | TemporalBuilderHop.WithSystemWriteScope) =>
            parent
          case Some(TemporalBuilderHop.IfAlreadyPast) => policy
          case Some(terminal @ (TemporalBuilderHop.Emit | TemporalBuilderHop.Escalate)) =>
            Left(
              issue(call.position, s"${terminal.call} must be the terminal external builder call")
            )
          case None => Left(issue(call.position, unsupportedHop(call.term, Some(call))))

    def unsupportedHop(term: Term, call: Option[Call]): String =
      val builderMarkers =
        Set(FrameworkMarker.TemporalRuleBuilder, FrameworkMarker.TemporalRuleTerminal)
      val isBuilderMember =
        call.exists(found => framework.isAnyMarkerClass(found.callee.owner, builderMarkers))
      val isBuilderTyped = framework.isTypeOfAnyMarker(term.tpe.widen, builderMarkers)
      if isBuilderMember then s"unsupported external temporal builder call '.${term.symbol.name}'"
      else if isBuilderTyped then "temporal rule contains a non-builder expression"
      else NotARule

    /** Accept compiler pairs, not tuple-returning helpers. */
    def pairOperands(call: Call): Option[List[Term]] =
      Option.when(call.isOneOf(FrameworkTypes.LiteralPairForms))(
        call.receiverCall.toList.flatMap(_.arguments) ++ call.arguments
      )

    def stepOffset(term: Term): Either[Failure, Long] =
      val value = FrameworkCall.value(term)
      val call = FrameworkCall.of(term)
      def shifted(found: Call, site: DurationSite): Either[Failure, Long] =
        for
          duration <- argumentOf(found, FrameworkTypes.stepDuration(site.direction))
          millis <- signedOffsetMillis(duration, site)
        yield millis
      call.flatMap(found => found.formIn(FrameworkTypes.TemporalStepForms).map(found -> _)) match
        case Some((_, TemporalStepKind.AtDeadline)) => Right(0L)
        case Some((found, TemporalStepKind.Shift(direction))) =>
          shifted(found, DurationSite.Step(direction))
        case None =>
          // Distinguish a wrapped step from an expression with no step.
          val hasStepCall =
            TreeSearch.hasCall(value)(_.formIn(FrameworkTypes.TemporalStepForms).nonEmpty)
          if hasStepCall then
            Left(issue(value.pos, "temporal escalation step contains trailing external code"))
          else
            Left(
              issue(
                value.pos,
                "temporal escalation step must use a direct Step.before/atDeadline/after call"
              )
            )

    def step(term: Term): Either[Failure, ParsedStep] =
      val pair = FrameworkCall.value(term)
      FrameworkCall.of(term).flatMap(pairOperands) match
        case Some(List(keyTerm, stepTerm)) =>
          for
            key <- FrameworkCall
              .stringLiteral(keyTerm)
              .toRight(
                issue(pair.pos, "temporal escalation step key must be a whole string literal")
              )
            offset <- stepOffset(stepTerm)
          yield ParsedStep(key, offset, pair.pos)
        case _ =>
          Left(issue(pair.pos, "temporal escalation step must be a literal (key -> Step) pair"))

    def escalationSteps(call: Call): Either[Failure, List[ParsedStep]] =
      call.literalElements match
        case Some(Nil) => Left(issue(call.position, "temporal escalation has no steps"))
        case Some(elements) =>
          elements.foldLeft[Either[Failure, List[ParsedStep]]](Right(Nil)) { (acc, element) =>
            for
              found <- acc
              parsed <- step(element)
            yield found :+ parsed
          }
        case None => Left(issue(call.position, "temporal escalation must use a literal step list"))

    /** Descend only through known nonterminal hops; new hops need review. */
    def nestedTerminal(call: Call): Option[String] =
      def below: Option[String] = call.receiverCall.flatMap(nestedTerminal)
      call.formIn(FrameworkTypes.TemporalBuilderForms) match
        case Some(terminal @ (TemporalBuilderHop.Emit | TemporalBuilderHop.Escalate)) =>
          Some(terminal.member)
        case Some(
              TemporalBuilderHop.Shift(_) | TemporalBuilderHop.OnlyWhile |
              TemporalBuilderHop.WithSystemWriteScope | TemporalBuilderHop.IfAlreadyPast
            ) =>
          below
        case None => below

    /** Predicate and draft-factory bodies are never inspected. */
    def rule(term: Term): Either[Failure, List[ActualTemporalRule]] =
      def anchored(call: Call): Either[Failure, (Anchor, AlreadyPast)] =
        for
          found <- receiverAnchor(call)
          chosen <- found.whenAlreadyPast.toRight(issue(call.position, AlreadyPastMissing))
        yield found -> chosen

      def notTerminal(call: Option[Call]): Failure =
        val position = call.fold(FrameworkCall.value(term).pos)(_.position)
        val message = call
          .flatMap(_.receiverCall)
          .flatMap(nestedTerminal)
          .map(member => s".$member must be the terminal external builder call")
          .getOrElse(NotTerminal)
        issue(position, message)

      val call = FrameworkCall.of(term)
      call.flatMap(found => found.formIn(FrameworkTypes.TemporalBuilderForms).map(found -> _)) match
        case Some((emit, TemporalBuilderHop.Emit)) =>
          anchored(emit).map((found, chosen) =>
            List(
              ActualTemporalRule(
                found.entityRef,
                found.key,
                found.anchor,
                found.offsetMillis,
                chosen,
                registered = false,
                location(emit.position),
                emit.position.start
              )
            )
          )
        case Some((escalate, TemporalBuilderHop.Escalate)) =>
          for
            (found, chosen) <- anchored(escalate)
            steps <- escalationSteps(escalate)
            rules <- steps.foldLeft[Either[Failure, List[ActualTemporalRule]]](Right(Nil)) {
              (acc, parsed) =>
                for
                  values <- acc
                  combined <- TemporalOffset
                    .add(found.offsetMillis, parsed.offsetMillis)
                    .left
                    .map(error => issue(parsed.position, coderMessage(error)))
                yield values :+ ActualTemporalRule(
                  found.entityRef,
                  s"${found.key}/${parsed.key}",
                  found.anchor,
                  combined,
                  chosen,
                  registered = false,
                  location(parsed.position),
                  parsed.position.start
                )
            }
          yield rules
        case _ => Left(notTerminal(call))

    def ruleSet: Either[ActualTemporalRuleIssue, List[Either[Failure, List[ActualTemporalRule]]]] =
      rhs match
        case None =>
          Left(
            ActualTemporalRuleIssue(
              s"temporal rule set '$name' must have a direct literal RHS",
              declaration
            )
          )
        case Some(body) =>
          FrameworkCall.of(body).filter(_.isOneOf(FrameworkTypes.TemporalRulesOfForms)) match
            case None =>
              Left(
                ActualTemporalRuleIssue(
                  "temporal rule set must directly return TemporalRules.of(...)",
                  location(FrameworkCall.value(body).pos)
                )
              )
            case Some(call) =>
              call.literalElements
                .map(_.map(rule))
                .toRight(
                  ActualTemporalRuleIssue(
                    "TemporalRules.of must use a literal argument list",
                    location(call.position)
                  )
                )

    ruleSet match
      case Left(setIssue) => CallOutcomes(Nil, List(setIssue), Nil)
      case Right(ruleOutcomes) =>
        val split = CallOutcomes.of(ruleOutcomes)((position, message) =>
          ActualTemporalRuleIssue(message, location(position))
        )
        split.copy(values = split.values.flatten)

  private def coderMessage(error: TemporalSpanError, site: DurationSite): String = error match
    case TemporalSpanError.NotPositive(0L) =>
      s"temporal duration must be positive, not 0: ${site.zeroRemedy}"
    case TemporalSpanError.NotPositive(amount) =>
      s"temporal duration must be positive, not $amount: use ${site.opposite.call}"
    case TemporalSpanError.ExceedsFiniteDuration(_, _) =>
      "temporal duration exceeds scala.concurrent.duration.FiniteDuration"

  private def coderMessage(error: TemporalOffsetError): String = error match
    case TemporalOffsetError.Overflow => "combined temporal offset overflows milliseconds"

  /** Accept only duration units representable by `TemporalUnit`. */
  private def temporalUnit(value: String): Option[TemporalUnit] = value match
    case "millisecond" | "milliseconds" | "millis" => Some(TemporalUnit.Milliseconds)
    case "second" | "seconds" => Some(TemporalUnit.Seconds)
    case "minute" | "minutes" => Some(TemporalUnit.Minutes)
    case "hour" | "hours" => Some(TemporalUnit.Hours)
    case "day" | "days" => Some(TemporalUnit.Days)
    case _ => None
