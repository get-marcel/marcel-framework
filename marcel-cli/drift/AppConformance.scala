package marcel.cli.drift

import cats.data.NonEmptyList
import cats.syntax.all.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.scaffold.*
import marcel.cli.workspace.*

/** The inspection rules a command surfaces next to the contract diff. */
enum SurfacedRuleSet:
  /** Scaffolding precedes the implementation, so boundary rules stay silent. */
  case DomainWrites

  /** The publish gate adds the effect, frontend boundary and public page rules. */
  case PublishGate

final case class SurfacedRules(domainWrites: List[Diagnostic], boundary: List[Diagnostic])

final case class InspectedForConformance(
    contract: AppContractSnapshot,
    surfaced: SurfacedRules
)

/** What the compiled app disagrees with, split by where it comes from. */
final case class ConformanceFindings(contract: List[Diagnostic], rules: List[Diagnostic])

/** The step `app scaffold` and `app verify` share: inspect the app, then diff. */
object AppConformance:

  def inspect(
      workspace: WorkspaceLayout,
      ruleSet: SurfacedRuleSet
  ): Either[ContractReport, InspectedForConformance] =
    AppInspection
      .inspect(workspace)
      .left
      .map(_.report(InspectingCommand.Contract))
      .flatMap(conform(_, ruleSet))

  def compare(
      sources: WorkspaceSourceSnapshot,
      contract: Contract,
      inspected: InspectedForConformance
  ): ConformanceFindings =
    ConformanceFindings(
      contract = ContractDiff.compare(contract, inspected.contract) ++
        TransitionDoorDrift.diagnostics(contract, inspected.contract) ++
        SourceScaffolder.missingObligationMarkers(sources, contract),
      rules = inspected.surfaced.domainWrites ++ inspected.surfaced.boundary
    )

  def diverged(mismatches: NonEmptyList[Diagnostic]): ContractReport =
    divergedReport(mismatches, Nil)

  private def divergedReport(
      mismatches: NonEmptyList[Diagnostic],
      boundary: List[Diagnostic]
  ): ContractReport =
    ContractReport.from(contractHash = None, issues = mismatches.toList ++ boundary)

  private[cli] def surfacedRules(
      rules: RuleFindings,
      ruleSet: SurfacedRuleSet
  ): Either[InspectionFailure, SurfacedRules] =
    val boundaryRules = ruleSet match
      case SurfacedRuleSet.DomainWrites => Nil
      case SurfacedRuleSet.PublishGate =>
        List(rules.effectBoundary, rules.frontendBoundary, rules.publicPages)
    for
      domainWrites <- rules.domainWrites
      boundary <- boundaryRules.sequence
    yield SurfacedRules(domainWrites, boundary.flatten)

  /** A crash in a surfaced rule outranks cross-platform divergence. */
  private[cli] def conform(
      app: InspectedApp,
      ruleSet: SurfacedRuleSet
  ): Either[ContractReport, InspectedForConformance] =
    surfacedRules(app.rules, ruleSet).left
      .map(_.report(InspectingCommand.Contract))
      .flatMap(surfaced =>
        app.contract
          .map(InspectedForConformance(_, surfaced))
          .left
          .map(divergedReport(_, surfaced.boundary))
      )
