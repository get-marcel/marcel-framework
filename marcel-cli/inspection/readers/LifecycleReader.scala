package marcel.cli.inspection.readers

import cats.data.{NonEmptyList, Validated}
import cats.syntax.all.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.naming.*
import marcel.cli.report.*

import scala.quoted.Quotes

/** The entity and enum a lifecycle call is typed with, its val and place. */
private[cli] final case class LifecycleSite(
    entityRef: String,
    enumRef: String,
    valName: String,
    source: SourceLocation
):
  def declarationFor(reason: UnreadableLifecycleReason): UnreadableLifecycleDeclaration =
    UnreadableLifecycleDeclaration(entityRef, enumRef, valName, reason, source)

private[cli] final case class ListedEdge(symbol: String, valName: String)

private[cli] final case class StateMachineContent(
    stateField: String,
    initialState: String,
    terminalStates: List[String]
)

private[cli] enum LifecycleDeclaration:

  case StateMachine(
      site: LifecycleSite,
      listedEdges: List[ListedEdge],
      isGiven: Boolean,
      offset: Int,
      content: Either[NonEmptyList[UnreadableLifecycleReason], StateMachineContent]
  )

  case Edge(
      symbol: String,
      name: String,
      from: List[String],
      to: String,
      access: ActualAccess,
      declaresAccess: Boolean,
      declaresGuard: Boolean,
      offset: Int,
      source: SourceLocation
  )

  case UnreadableEdge(
      symbol: String,
      declarations: NonEmptyList[UnreadableLifecycleDeclaration]
  )

private[cli] final case class LifecycleSurface(
    lifecycles: List[ActualLifecycle],
    issues: List[ActualLifecycleIssue],
    unreadableDeclarations: List[UnreadableLifecycleDeclaration]
)

/** The lifecycle surface and the faults of calls it could not decode. */
private[cli] final case class LifecycleInspection(
    surface: LifecycleSurface,
    faults: List[InspectorFault]
)

/** Reads TASTy calls before inlining, including named and omitted arguments. */
private[cli] object LifecycleReader:

  /** The transitions a state machine lists; complete when each names a val. */
  private final case class ListedEdges(edges: List[ListedEdge], isComplete: Boolean)

  def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): LifecycleInspection =
    import quotes.reflect.*
    val outcomes = tasty.members.flatMap(found =>
      val symbol = found.definition.symbol
      found.definition.rhs.flatMap(
        declaration(
          symbol,
          symbol.flags.is(Flags.Given) || symbol.flags.is(Flags.Implicit),
          _,
          tasty.sources.location(_),
          tasty.framework
        )
      )
    )
    LifecycleInspection(
      surface(outcomes.collect { case Right(declaration) => declaration }.distinct),
      outcomes.collect { case Left(fault) => fault }.distinct
    )

  private def declaration(using
      quotes: Quotes
  )(
      valSymbol: quotes.reflect.Symbol,
      isGiven: Boolean,
      rhs: quotes.reflect.Term,
      locate: quotes.reflect.Position => Option[SourceLocation],
      framework: FrameworkSymbols[quotes.type]
  ): Option[Either[InspectorFault, LifecycleDeclaration]] =
    import quotes.reflect.*

    val symbol = valSymbol.fullName
    type Call = FrameworkCall[quotes.type]
    type Read = Option[Either[InspectorFault, LifecycleDeclaration]]

    /** The case a term names itself, never through a val or expression. */
    def caseOf(term: Term): Option[String] = FrameworkCall.enumCaseName(FrameworkCall.value(term))

    /** One case, or a literal `List`/`Set` whose every element is one. */
    def casesOf(term: Term): Option[List[String]] =
      caseOf(term)
        .map(List(_))
        .orElse(FrameworkCall.of(term).flatMap { call =>
          if call.isOneOf(FrameworkTypes.SetEmptyForms) then Some(Nil)
          else if call.isOneOf(FrameworkTypes.ListApplyForms ++ FrameworkTypes.SetApplyForms) then
            call.literalElements.flatMap { elements =>
              val cases = elements.flatMap(caseOf)
              Option.when(cases.size == elements.size)(cases)
            }
          else None
        })

    def listedEdgesOf(term: Term): ListedEdges =
      FrameworkCall.varargElements(term) match
        case Some(elements) =>
          val edges = elements
            .flatMap(FrameworkCall.reference(_))
            .map(listed => ListedEdge(listed.fullName, listed.name))
          ListedEdges(edges, isComplete = edges.size == elements.size)
        case None => ListedEdges(Nil, isComplete = false)

    /** Undeclared on the short overload, a default on the single-source one. */
    def accessOrGuardIfWritten[A](
        argumentRead: Either[MissingArgument, A]
    ): Either[CallDecodeError.NotSupplied, Option[A]] =
      argumentRead match
        case Right(found) => Right(Some(found))
        case Left(CallDecodeError.NotDeclared(_) | CallDecodeError.Omitted(_)) => Right(None)
        case Left(notSupplied: CallDecodeError.NotSupplied) => Left(notSupplied)

    def siteOf(call: Call): Option[LifecycleSite] =
      for
        entityRef <- call.typeArguments.headOption.map(_.dealias.typeSymbol.name)
        enumRef <- call.typeArguments.lift(1).map(_.dealias.typeSymbol.name)
        source <- locate(call.position)
      yield LifecycleSite(entityRef, enumRef, valSymbol.name, source)

    def fault(call: Call, error: MissingArgument): Read =
      locate(call.position).map(source => Left(InspectorFault(error, source)))

    def readStateMachine(call: Call): Read =
      val arguments =
        for
          field <- call.argument(FrameworkTypes.TransitionsField)
          initial <- call.argument(FrameworkTypes.TransitionsInitial)
          transitions <- call.argument(FrameworkTypes.TransitionsTransitions)
          terminal <- call.optionalArgument(FrameworkTypes.TransitionsTerminal)
        yield (field, initial, transitions, terminal)
      arguments match
        case Left(error) => fault(call, error)
        case Right((fieldTerm, initialTerm, transitions, terminalTerm)) =>
          val listedEdges = listedEdgesOf(transitions)
          val content = (
            AccessClassification
              .selectorField(using quotes)(fieldTerm)
              .toValidNel(UnreadableLifecycleReason.StateFieldNotSelector),
            caseOf(initialTerm).toValidNel(UnreadableLifecycleReason.InitialNotCase),
            Validated.condNel(
              listedEdges.isComplete,
              (),
              UnreadableLifecycleReason.TransitionNotReference
            ),
            terminalTerm.fold(List.empty[String].validNel)(
              casesOf(_).toValidNel(UnreadableLifecycleReason.TerminalNotCase)
            )
          ).mapN((field, initial, _, terminal) => StateMachineContent(field, initial, terminal))
            .toEither
          siteOf(call).map(site =>
            Right(
              LifecycleDeclaration.StateMachine(
                site,
                listedEdges.edges,
                isGiven,
                call.position.start,
                content
              )
            )
          )

    def readEdge(call: Call): Read =
      def unreadableEdge(reasons: NonEmptyList[UnreadableLifecycleReason]): Read =
        siteOf(call).map(site =>
          Right(LifecycleDeclaration.UnreadableEdge(symbol, reasons.map(site.declarationFor)))
        )
      val arguments =
        for
          name <- call.stringLiteral(FrameworkTypes.TransitionName)
          from <- call.argument(FrameworkTypes.TransitionFrom)
          to <- call.argument(FrameworkTypes.TransitionTo)
          access <- accessOrGuardIfWritten(call.argumentCall(FrameworkTypes.TransitionAccess))
          guard <- accessOrGuardIfWritten(call.argument(FrameworkTypes.TransitionGuard))
        yield (name, from, to, access, guard)
      arguments match
        case Left(CallDecodeError.NotStringLiteral(_)) =>
          unreadableEdge(NonEmptyList.one(UnreadableLifecycleReason.NameNotLiteral))
        case Left(missing: MissingArgument) => fault(call, missing)
        case Right((name, fromTerm, toTerm, accessArgument, guardArgument)) =>
          // Omitted access is authenticated; unsupported access is custom.
          val access = accessArgument match
            case None => ActualAccess.Authenticated
            case Some(rule) => AccessClassification.classify(using quotes)(rule, framework)
          // Only guard presence matters; `noGuard` means none was declared.
          val declaresGuard = guardArgument.exists(expression =>
            !FrameworkCall.of(expression).exists(_.isOneOf(FrameworkTypes.TransitionsNoGuardForms))
          )
          val edgeStates = (
            Validated.condNel(name.nonEmpty, (), UnreadableLifecycleReason.NameEmpty),
            casesOf(fromTerm).filter(_.nonEmpty).toValidNel(UnreadableLifecycleReason.FromNotCase),
            caseOf(toTerm).toValidNel(UnreadableLifecycleReason.ToNotCase)
          ).mapN((_, from, to) => (from, to)).toEither
          edgeStates match
            case Left(reasons) => unreadableEdge(reasons)
            case Right((from, to)) =>
              locate(call.position).map(source =>
                Right(
                  LifecycleDeclaration.Edge(
                    symbol,
                    name,
                    from,
                    to,
                    access,
                    declaresAccess = accessArgument.isDefined,
                    declaresGuard = declaresGuard,
                    call.position.start,
                    source
                  )
                )
              )

    FrameworkCall.resultOf(rhs).flatMap { call =>
      if call.isOneOf(FrameworkTypes.TransitionsApplyForms) then readStateMachine(call)
      else if call.isOneOf(FrameworkTypes.TransitionForms) then readEdge(call)
      else None
    }

  /** Only the unique given workflow registers; keep edge declaration order. */
  def surface(declarations: List[LifecycleDeclaration]): LifecycleSurface =
    val edges = declarations.collect { case edge: LifecycleDeclaration.Edge =>
      edge.symbol -> edge
    }.toMap
    val stateMachines = declarations.collect {
      case stateMachine: LifecycleDeclaration.StateMachine => stateMachine
    }

    def lifecycleOf(
        stateMachine: LifecycleDeclaration.StateMachine,
        content: StateMachineContent
    ): ActualLifecycle =
      val entityRef = stateMachine.site.entityRef
      val transitions = stateMachine.listedEdges
        .flatMap(listed => edges.get(listed.symbol))
        .distinctBy(_.symbol)
        .sortBy(edge => (edge.source.file, edge.offset))
        .map(edge =>
          ActualTransition(
            CaseName.kebab(edge.name),
            edge.from,
            edge.to,
            s"$entityRef${pascal(edge.name)}Command",
            edge.access,
            declaresAccess = edge.declaresAccess,
            declaresGuard = edge.declaresGuard
          )
        )
      ActualLifecycle(
        entityRef,
        content.stateField,
        stateMachine.site.enumRef,
        content.initialState,
        transitions,
        content.terminalStates,
        stateMachine.site.source
      )

    def at(stateMachine: LifecycleDeclaration.StateMachine): String =
      s"${stateMachine.site.source.file}:${stateMachine.site.source.line}"

    val (lifecycles, issues) = stateMachines
      .groupBy(_.site.entityRef)
      .toList
      .sortBy(_._1)
      .map { (entityRef, found) =>
        val ordered =
          found.sortBy(stateMachine => (stateMachine.site.source.file, stateMachine.offset))
        val (registered, detached) = ordered.partition(_.isGiven)
        val lifecycle = registered match
          case single :: Nil => single.content.toOption.map(lifecycleOf(single, _))
          case _ => None
        val ambiguity = registered match
          case first :: (rest @ (_ :: _)) =>
            Some(
              ActualLifecycleIssue(
                entityRef,
                DriftCode.AmbiguousLifecycleDeclaration,
                s"$entityRef declares ${registered.size} given Transitions state machines " +
                  s"(also at ${rest.map(at).mkString(", ")}); the runtime registers exactly one " +
                  s"EntityWorkflow[$entityRef], so the inspected state machine would be a guess",
                first.site.source
              )
            )
          case _ => None
        val unregistered = detached.map(stateMachine =>
          ActualLifecycleIssue(
            entityRef,
            DriftCode.UnregisteredLifecycleDeclaration,
            s"$entityRef declares a Transitions state machine that is not a given, so the runtime " +
              "never registers it" +
              (if registered.isEmpty then
                 s" — no given Transitions[$entityRef, ?] exists, the entity has no lifecycle at runtime"
               else s" while the given state machine at ${at(registered.head)} is the real one"),
            stateMachine.site.source
          )
        )
        (lifecycle.toList, ambiguity.toList ++ unregistered)
      }
      .unzip
    val givenEdgeSymbols =
      stateMachines.filter(_.isGiven).flatMap(_.listedEdges).map(_.symbol).toSet
    val readEdgeSymbols = declarations.collect {
      case edge: LifecycleDeclaration.Edge => edge.symbol
      case edge: LifecycleDeclaration.UnreadableEdge => edge.symbol
    }.toSet
    // The runtime registers only a given state machine and the edges it lists.
    val unreadableDeclarations = declarations.flatMap {
      case stateMachine: LifecycleDeclaration.StateMachine if stateMachine.isGiven =>
        val site = stateMachine.site
        val notTransitions = stateMachine.listedEdges
          .filterNot(listed => readEdgeSymbols(listed.symbol))
          .map(listed =>
            site
              .copy(valName = listed.valName)
              .declarationFor(UnreadableLifecycleReason.ListedNotTransition)
          )
        val unreadContent = stateMachine.content.left.toOption.toList.flatMap(_.toList)
        unreadContent.map(site.declarationFor) ++ notTransitions
      case LifecycleDeclaration.UnreadableEdge(edgeSymbol, edgeDeclarations)
          if givenEdgeSymbols.contains(edgeSymbol) =>
        edgeDeclarations.toList
      case _ => Nil
    }
    LifecycleSurface(
      lifecycles.flatten,
      issues.flatten,
      unreadableDeclarations.sortBy(declaration =>
        (declaration.source.file, declaration.source.line)
      )
    )

  private def pascal(value: String): String =
    value.split('-').toList.filter(_.nonEmpty).map(_.capitalize).mkString
