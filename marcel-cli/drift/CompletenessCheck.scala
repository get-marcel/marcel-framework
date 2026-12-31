package marcel.cli.drift

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.scaffold.*
import marcel.cli.workspace.*
import scala.util.matching.Regex

/** Completeness checks run only for `marcel app verify`. */
object CompletenessCheck:

  def inspect(
      contract: Contract,
      actual: AppContractSnapshot,
      sources: WorkspaceSourceSnapshot
  ): List[Diagnostic] =
    triggerWiring(contract, actual) ++
      showsRendering(contract, actual) ++
      usesConsumption(contract, actual) ++
      handlerDurability(contract, actual) ++
      testCoverage(contract, sources)

  /** Missing pages are reported elsewhere; generated shells get one finding. */
  /** A handle built outside the page downgrades a missing edge to a warning. */
  private[cli] def triggerWiring(
      contract: Contract,
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val builtHandleRefs = actual.builtCommandHandleRefs.toSet
    val issues = List.newBuilder[Diagnostic]
    forEachWiredNavigation(contract, actual) { (navigation, wiring) =>
      val triggeredCommands = contract.triggeredCommands(navigation)
      val isScaffold =
        triggeredCommands.nonEmpty && wiring.commandHandleRefs.isEmpty &&
          wiring.msgCases.forall(_ == "NoOp")
      if isScaffold then
        issues += Diagnostic(
          CompletenessCode.PageStillScaffold,
          contract.document.useCasePath(navigation),
          s"completeness: ${navigation.ref} (route ${navigation.route}) is still a scaffold — " +
            s"it declares triggers [${navigation.triggers.mkString(", ")}] but instantiates no " +
            s"CommandFormHandle/ActionHandle and its Msg handles nothing but NoOp. " +
            "The screen must let the user perform these actions.",
          hint = Some(
            "Give the page a real Model (one handle field per triggered command, e.g. " +
              "`create: ActionHandle[Schema, AuthContext, XCommand] = XCommand.action` or " +
              "`XCommand.form`), real Msg cases, and dispatch from update(). " +
              "See js/pages and the ui-forms skill."
          ),
          source = Some(wiring.source)
        )
      else
        triggeredCommands.foreach { command =>
          if !wiring.commandHandleRefs.contains(command.ref) then
            if builtHandleRefs(command.ref) then
              issues += Diagnostic(
                CompletenessCode.TriggerWiredOutsidePage,
                s"${contract.document.useCasePath(navigation)}.triggers",
                s"completeness: ${navigation.ref} (route ${navigation.route}) declares trigger " +
                  s"'${command.id}' and a handle for ${command.ref} exists in js/, but not " +
                  s"inside ${navigation.ref} itself — the wiring cannot be attributed to the " +
                  "declaring page.",
                hint = Some(
                  "If a shared component owns the handle, this is fine; otherwise move the " +
                    s"handle onto ${navigation.ref}'s Model or fix the contract's triggers."
                ),
                source = Some(wiring.source)
              )
            else
              issues += Diagnostic(
                CompletenessCode.TriggerNotWired,
                s"${contract.document.useCasePath(navigation)}.triggers",
                s"completeness: ${navigation.ref} (route ${navigation.route}) declares trigger " +
                  s"'${command.id}' but instantiates no CommandFormHandle/ActionHandle for " +
                  s"${command.ref} — the screen must let the user perform this action.",
                hint = Some(
                  s"Add a handle to the page Model (`${command.ref}.form` for a form, " +
                    s"`${command.ref}.action` for a button) and dispatch it from update()."
                ),
                source = Some(wiring.source)
              )
        }
    }
    issues.result()

  /** Zero rendered entities blocks; a partial subset warns. */
  private[cli] def showsRendering(
      contract: Contract,
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val issues = List.newBuilder[Diagnostic]
    forEachWiredNavigation(contract, actual) { (navigation, wiring) =>
      val shownEntities = contract.shownEntities(navigation)
      val shownEntityRefs = shownEntities.map(_.ref)
      val renderedEntityRefs = shownEntityRefs.filter(wiring.referencedAppTypeRefs.contains)
      if shownEntityRefs.nonEmpty && renderedEntityRefs.isEmpty then
        val exampleRead = shownEntities.headOption
          .map { entity =>
            val label = ScalaIdentifier.render(ScalaIdentifier.schemaLabel(entity, actual))
            s"e.g. `db.$label.all` — "
          }
          .getOrElse("")
        issues += Diagnostic(
          CompletenessCode.PageShowsNoDeclaredEntity,
          s"${contract.document.useCasePath(navigation)}.shows",
          s"completeness: ${navigation.ref} (route ${navigation.route}) declares shows " +
            s"[${navigation.shows.mkString(", ")}] but renders none of these entities — " +
            "the page never reads them from the db.",
          hint = Some(
            s"Read the entities in view()/update() through the typed db (${exampleRead}" +
              "an empty list means zero rows, never loading) and render them."
          ),
          source = Some(wiring.source)
        )
      else
        (shownEntityRefs.toSet -- renderedEntityRefs).toList.sorted.foreach { missingRef =>
          issues += Diagnostic(
            CompletenessCode.PageShowsMissingEntity,
            s"${contract.document.useCasePath(navigation)}.shows",
            s"completeness: ${navigation.ref} (route ${navigation.route}) declares it shows " +
              s"$missingRef but never references it.",
            source = Some(wiring.source)
          )
        }
    }
    issues.result()

  /** A used query needs its page's QueryHandle or a `watch` its view runs. */
  private[cli] def usesConsumption(
      contract: Contract,
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val operationsByRef = actual.operations.map(operation => operation.ref -> operation).toMap
    val issues = List.newBuilder[Diagnostic]
    forEachWiredNavigation(contract, actual) { (navigation, wiring) =>
      val usesPath = s"${contract.document.useCasePath(navigation)}.uses"
      contract.usedQueries(navigation).foreach {
        case externalQuery: UseCase.ExternalQuery =>
          val consumedRefs = externalQuery.ref ::
            operationsByRef.get(externalQuery.ref).flatMap(_.argumentRef).toList
          if !consumedRefs.exists(wiring.queryHandleRefs.contains) then
            issues += Diagnostic(
              CompletenessCode.QueryNotConsumed,
              usesPath,
              s"completeness: ${navigation.ref} (route ${navigation.route}) declares it uses " +
                s"external-query '${externalQuery.id}' but never instantiates a QueryHandle for " +
                s"${externalQuery.ref} — the page cannot show what this query answers.",
              hint = Some(
                s"Add `${externalQuery.ref}.query` as a QueryHandle field on the page Model and run it " +
                  "from update()."
              ),
              source = Some(wiring.source)
            )
        case liveQuery: UseCase.LiveQuery if wiring.watchedLiveQueryRefs.contains(liveQuery.ref) =>
          ()
        case liveQuery: UseCase.LiveQuery =>
          issues += Diagnostic(
            CompletenessCode.QueryNotConsumed,
            usesPath,
            s"completeness: ${navigation.ref} (route ${navigation.route}) declares it uses " +
              s"live-query '${liveQuery.id}' but its view never calls ${liveQuery.ref}.watch — " +
              "the page cannot show what this query answers.",
            hint = Some(
              s"Call `${liveQuery.ref}.watch(args)` while view() runs, in view() or a method it " +
                "calls (not through an abstract member or a function value), and render its " +
                "Pending and Ready cases: a read in init, update() or an event handler keeps " +
                "nothing current."
            ),
            source = Some(wiring.source)
          )
      }
    }
    issues.result()

  /** Any effect kind is valid; only empty direct hints are detected. */
  private[cli] def handlerDurability(
      contract: Contract,
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val operationsByRef = actual.operations.map(operation => operation.ref -> operation).toMap
    val registeredHandlersByOperation = actual.handlers
      .filter(_.registered)
      .flatMap(handler => handler.operationRefs.map(_ -> handler))
      .toMap
    val issues = List.newBuilder[Diagnostic]
    contract.document.commands.foreach { command =>
      registeredHandlersByOperation.get(command.ref).filter(_.isPure).foreach { handler =>
        if operationsByRef.get(command.ref).exists(_.isOptimisticHintEmpty) then
          val effectKinds = command.effects.map(_.kind.wireName).toList.mkString(", ")
          issues += Diagnostic(
            CompletenessCode.PureHandlerPersistsNothing,
            s"${contract.document.useCasePath(command)}.effects",
            s"completeness: ${command.ref} declares effects " +
              s"[$effectKinds] but is registered as the " +
              s"PureHandler ${handler.ref} while its optimisticHint is literally empty — " +
              "the command persists nothing.",
            hint = Some(
              "A PureHandler's canonical events are exactly the spec's optimisticHint. " +
                "Either implement the hint's drafts or switch to a real Handler that emits them."
            ),
            source = Some(handler.source)
          )
      }
    }
    issues.result()

  /** Refs use a text scan; zero interactive coverage blocks, gaps warn. */
  private[cli] def testCoverage(
      contract: Contract,
      sources: WorkspaceSourceSnapshot
  ): List[Diagnostic] =
    val interactivePages = contract.document.navigations.filter(navigation =>
      navigation.triggers.nonEmpty || navigation.shows.nonEmpty || navigation.uses.nonEmpty
    )
    if interactivePages.isEmpty then Nil
    else
      val testTexts = sources.in(Set(SourceRoot.TestJs)).map(_.text)
      val testPattern: Regex = "\\btest\\s*\\(".r
      val textsWithTests = testTexts.filter(content =>
        testPattern.findFirstIn(content).isDefined &&
          !content.contains(StarterPlaceholderMarker)
      )
      def isTested(navigation: UseCase.Navigation): Boolean =
        val word = ("\\b" + Regex.quote(navigation.ref) + "\\b").r
        textsWithTests.exists(content => word.findFirstIn(content).isDefined)
      val (tested, untested) = interactivePages.partition(isTested)
      if tested.isEmpty then
        List(
          Diagnostic(
            CompletenessCode.TestjsPlaceholderOnly,
            "test-js",
            "completeness: test-js/ contains no test for any contract page — only the starter " +
              s"placeholder. Untested pages: ${untested.map(_.ref).mkString(", ")}.",
            hint = Some(
              "Write at least one real page test per interactive page in test-js/ " +
                "(update() in, (Model, PageEffect) out — see the skeleton HomePageSpec for the shape)."
            )
          )
        )
      else
        untested.map(navigation =>
          Diagnostic(
            CompletenessCode.PageUntested,
            contract.document.useCasePath(navigation),
            s"completeness: ${navigation.ref} (route ${navigation.route}) has no " +
              "test in test-js/."
          )
        )

  private def forEachWiredNavigation(contract: Contract, actual: AppContractSnapshot)(
      run: (UseCase.Navigation, ActualPageWiring) => Unit
  ): Unit =
    val wiringsByRef = actual.pageWirings.map(wiring => wiring.ref -> wiring).toMap
    contract.document.navigations.foreach(navigation =>
      wiringsByRef.get(navigation.ref).foreach(run(navigation, _))
    )

  /** Identifies the untouched skeleton test fixture. */
  private val StarterPlaceholderMarker = "starter placeholder"
