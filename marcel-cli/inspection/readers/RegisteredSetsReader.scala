package marcel.cli.inspection.readers

import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import scala.quoted.Quotes

/** Temporal rule sets and write constraint sets, as declared and registered. */
private[cli] final case class RegisteredSetsSurface(
    temporalRuleSets: List[ActualTemporalRuleSet],
    temporalRules: List[ActualTemporalRule],
    temporalRuleIssues: List[ActualTemporalRuleIssue],
    writeConstraintSets: List[ActualWriteConstraintSet],
    writeConstraints: List[ActualWriteConstraint],
    writeConstraintIssues: List[ActualWriteConstraintIssue],
    faults: List[InspectorFault]
)

/** Set types the app declares as members and registers from `AppMain`. */
private[cli] object RegisteredSetsReader:

  private enum RegistrationIssue:
    case Conditional, NotASetReference, NoReturnedExpression
    case Unresolved(symbol: String)

  /** A registered set type: its declarations, readers and issue type. */
  private abstract class Kind[Entry, Issue <: DeclaredSetIssue](
      val marker: FrameworkMarker,
      val registrationMember: String,
      val emptyForms: Set[String],
      setNoun: String,
      declaredSetNoun: String
  ):
    def isDeclaration(using
        quotes: Quotes
    )(setMember: AppDefinition[quotes.reflect.ValOrDefDef]): Boolean

    def readEntries(using
        quotes: Quotes
    )(
        tasty: WorkspaceTasty[quotes.type],
        setMember: AppDefinition[quotes.reflect.ValOrDefDef]
    ): CallOutcomes[Entry, Issue]

    def issue(message: String, source: SourceLocation): Issue

    def registrationIssue(problem: RegistrationIssue, source: SourceLocation): Issue =
      val member = s"AppMain.$registrationMember"
      val message = problem match
        case RegistrationIssue.Conditional =>
          s"$member returns a conditional expression; registration cannot be normalized safely"
        case RegistrationIssue.NotASetReference =>
          s"$member must directly return one declared $setNoun"
        case RegistrationIssue.NoReturnedExpression =>
          s"$member has no inspectable returned expression"
        case RegistrationIssue.Unresolved(symbol) =>
          s"$member returns '$symbol', which is not a declared $declaredSetNoun"
      issue(message, source)

  private object TemporalRules
      extends Kind[ActualTemporalRule, ActualTemporalRuleIssue](
        FrameworkMarker.TemporalRuleSet,
        "temporalRules",
        FrameworkTypes.TemporalRulesEmptyForms,
        "temporal rule set",
        "temporal rule set"
      ):
    // Outside `shared/`, only a literal set is a temporal declaration.
    def isDeclaration(using
        quotes: Quotes
    )(setMember: AppDefinition[quotes.reflect.ValOrDefDef]): Boolean =
      setMember.root == SourceRoot.Shared ||
        TemporalRuleReader.isLiteralRuleSet(using quotes)(setMember.definition.rhs)

    def readEntries(using
        quotes: Quotes
    )(
        tasty: WorkspaceTasty[quotes.type],
        setMember: AppDefinition[quotes.reflect.ValOrDefDef]
    ): CallOutcomes[ActualTemporalRule, ActualTemporalRuleIssue] =
      TemporalRuleReader.read(using quotes)(
        setMember.definition.name,
        setMember.definition.rhs,
        setMember.location,
        tasty.sources.location(_),
        tasty.framework
      )

    def issue(message: String, source: SourceLocation): ActualTemporalRuleIssue =
      ActualTemporalRuleIssue(message, source)

  private object WriteConstraints
      extends Kind[ActualWriteConstraint, ActualWriteConstraintIssue](
        FrameworkMarker.WriteConstraintSet,
        "writeConstraints",
        FrameworkTypes.WriteConstraintSetEmptyForms,
        "write constraint set",
        "JVM write constraint set"
      ):
    def isDeclaration(using
        quotes: Quotes
    )(setMember: AppDefinition[quotes.reflect.ValOrDefDef]): Boolean =
      setMember.root == SourceRoot.Jvm

    def readEntries(using
        quotes: Quotes
    )(
        tasty: WorkspaceTasty[quotes.type],
        setMember: AppDefinition[quotes.reflect.ValOrDefDef]
    ): CallOutcomes[ActualWriteConstraint, ActualWriteConstraintIssue] =
      WriteConstraintReader.read(using quotes)(
        setMember.definition.name,
        setMember.definition.rhs,
        setMember.location,
        tasty.sources.location(_)
      )

    def issue(message: String, source: SourceLocation): ActualWriteConstraintIssue =
      ActualWriteConstraintIssue(message, source)

  private final case class DeclaredSet[Entry, Issue](
      name: String,
      symbol: String,
      source: SourceLocation,
      reading: CallOutcomes[Entry, Issue]
  )

  private final case class KindReading[Entry, Issue <: DeclaredSetIssue](
      kind: Kind[Entry, Issue],
      sets: List[DeclaredSet[Entry, Issue]],
      registeredSymbols: Set[String],
      registrationIssues: List[(RegistrationIssue, SourceLocation)]
  ):
    def isRegistered(symbol: String): Boolean = registeredSymbols(symbol)

    /** Literal issues follow registration ones, in source order. */
    def allIssues: List[Issue] =
      val literal = sets
        .flatMap(_.reading.issues)
        .distinct
        .sortBy(issue => (issue.source.file, issue.source.line, issue.message))
      (registrationIssues.map(kind.registrationIssue) ++ literal).distinct

    def declarations: List[DeclaredSet[Entry, Issue]] =
      sets
        .distinctBy(set => (set.symbol, set.source.file, set.source.line))
        .sortBy(set => (set.source.file, set.source.line, set.name))

  def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): RegisteredSetsSurface =
    val temporal = readKind(tasty, TemporalRules)
    val writes = readKind(tasty, WriteConstraints)

    RegisteredSetsSurface(
      temporalRuleSets = temporal.declarations.map(set =>
        ActualTemporalRuleSet(set.name, temporal.isRegistered(set.symbol), set.source, set.symbol)
      ),
      temporalRules = temporal.sets
        .flatMap(set => set.reading.values.map(set.symbol -> _))
        .distinct
        .map((symbol, rule) => rule.copy(registered = temporal.isRegistered(symbol)))
        .sortBy(rule => (rule.entityRef, rule.key, rule.source.file, rule.sourceOffset)),
      temporalRuleIssues = temporal.allIssues,
      writeConstraintSets = writes.declarations.map(set =>
        ActualWriteConstraintSet(set.name, writes.isRegistered(set.symbol), set.source, set.symbol)
      ),
      // Preserve set order, then each set's declaration order.
      writeConstraints = writes.sets
        .flatMap(set =>
          set.reading.values.zipWithIndex.map((constraint, index) => (set, index, constraint))
        )
        .sortBy((set, index, _) => (set.source.file, set.source.line, set.name, index))
        .map((set, _, constraint) => constraint.copy(registered = writes.isRegistered(set.symbol)))
        .distinctBy(constraint => (constraint.ruleId, constraint.source)),
      writeConstraintIssues = writes.allIssues,
      faults = temporal.sets.flatMap(_.reading.faults) ++ writes.sets.flatMap(_.reading.faults)
    )

  private def readKind[Entry, Issue <: DeclaredSetIssue](using
      quotes: Quotes
  )(tasty: WorkspaceTasty[quotes.type], kind: Kind[Entry, Issue]): KindReading[Entry, Issue] =
    import quotes.reflect.*

    // Parameters and locals of a set type are values, not declared sets.
    def isMember(symbol: Symbol): Boolean =
      symbol.owner.isClassDef && !symbol.flags.is(Flags.ParamAccessor)

    def returnedSymbol(body: Term): Either[RegistrationIssue, Option[String]] =
      FrameworkCall.resultOf(body) match
        case Some(call) if call.isOneOf(kind.emptyForms) => Right(None)
        case Some(call) if call.arguments.isEmpty => Right(Some(call.callee.fullName))
        case _ =>
          FrameworkCall.value(body) match
            case _: If | _: Match | _: Try => Left(RegistrationIssue.Conditional)
            case Block(_, result) => returnedSymbol(result)
            case _ => Left(RegistrationIssue.NotASetReference)

    val sets = tasty.members
      .filter(setMember =>
        tasty.framework.isTypeOfAnyMarker(setMember.definition.tpt.tpe, Set(kind.marker)) &&
          !AppDefinitions.isAppMainMember(setMember.definition.symbol) &&
          isMember(setMember.definition.symbol) && kind.isDeclaration(setMember)
      )
      .map(setMember =>
        DeclaredSet(
          setMember.definition.name,
          setMember.definition.symbol.fullName,
          setMember.location,
          kind.readEntries(tasty, setMember)
        )
      )
    val registrations = tasty.members
      .filter(appMainMember =>
        appMainMember.definition.name == kind.registrationMember &&
          AppDefinitions.isAppMainMember(appMainMember.definition.symbol)
      )
      .map(appMainMember =>
        appMainMember.definition.rhs
          .toRight(RegistrationIssue.NoReturnedExpression)
          .flatMap(returnedSymbol)
          .left
          .map(_ -> appMainMember.location)
      )
    val returnedSetSymbols = registrations.collect { case Right(Some(symbol)) => symbol }.distinct
    val declaredSymbols = sets.map(_.symbol).toSet
    val appMainSource = tasty.appMain.map(_.location)
    val unresolved = for
      symbol <- returnedSetSymbols.filterNot(declaredSymbols)
      source <- appMainSource.toList
    yield RegistrationIssue.Unresolved(symbol) -> source
    KindReading(
      kind,
      sets,
      returnedSetSymbols.toSet,
      registrations.collect { case Left(issue) => issue } ++ unresolved
    )
