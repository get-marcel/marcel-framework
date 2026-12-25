package marcel.cli.scaffold

import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** Warns for each contract-test obligation no test in the workspace proves. */
object ContractTestChecklist:

  def diagnostics(sources: WorkspaceSourceSnapshot, contract: Contract): List[Diagnostic] =
    val testSources =
      WorkspaceSourceSnapshot(sources.in(Set(SourceRoot.Test, SourceRoot.TestJs)))
    val useCaseIssues = contract.document.operations
      .flatMap { useCase =>
        val obligations = SourceScaffolder.checklistFor(useCase, contract)
        checklistIssue(
          testSources,
          id = useCase.id,
          path = s"useCases.${useCase.id}",
          symbols = List(useCase.ref),
          obligations = obligations
        )
      }
    val transitionIssues = for
      entity <- contract.document.model.entities
      lifecycle <- entity.lifecycle.toList
      transition <- lifecycle.transitions
      issue <- checklistIssue(
        testSources,
        id = ObligationMarker.transitionObligationId(entity.id, transition.id),
        path = s"model.entities.${entity.id}.lifecycle.transitions.${transition.id}",
        symbols = contract.document.drivers(entity.id, transition.id) match
          case Nil => List(transition.ref)
          case owning => owning.map(_.ref),
        obligations = SourceScaffolder
          .transitionChecklistFor(contract, entity, lifecycle, transition)
      )
    yield issue

    useCaseIssues ++ transitionIssues

  private def checklistIssue(
      testSources: WorkspaceSourceSnapshot,
      id: String,
      path: String,
      symbols: List[String],
      obligations: List[String]
  ): Option[Diagnostic] =
    val marker = ObligationMarker.contractTest(id)
    val testTexts = testSources.files.map(_.text)
    val pendingStub = ScaffoldRendering.stringLiteral(ObligationMarker.pendingTestName(id))
    val hasPendingStub = testTexts.exists(_.contains(s"test($pendingStub)"))
    val referencesSymbol =
      symbols.exists(symbol => testTexts.exists(ScaffoldSourceEditor.containsIdentifier(_, symbol)))
    val problem =
      if !testSources.hasMarker(marker) then
        Some(s"no test claims it ('${marker.render}' not found)")
      else if hasPendingStub then Some("the scaffolded stub still fails as PENDING")
      else if !referencesSymbol then Some(s"the test never references ${symbols.mkString(" or ")}")
      else None
    problem.map { reason =>
      Diagnostic(
        DriftCode.ContractTestChecklist,
        path,
        s"${obligations.size} contract obligation(s) for '$id' are unproven — $reason",
        hint = Some(obligations.mkString("Checklist: ", "; ", "."))
      )
    }
