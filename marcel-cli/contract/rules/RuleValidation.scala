package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object RuleValidation:
  import ContractCode.*

  private val UpperSnake = "^[A-Z][A-Z0-9_]*$".r

  def diagnostics(references: ContractReferences): List[Diagnostic] =
    references.document.positionedRules.flatMap((rule, path) =>
      ruleDiagnostics(rule, path, references)
    )

  private def ruleDiagnostics(
      rule: Rule,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val missingTargetFinding = Option.when(rule.appliesTo.isEmpty)(
      Diagnostic(RuleTargetRequired, s"$path.appliesTo", "rule must target at least one use case")
    )
    val isOnlyAdvisory = rule.enforcement.forall(_ == Enforcement.Advisory)
    val blockingAdvisoryFinding =
      Option.when(rule.severity == RuleSeverity.Blocking && isOnlyAdvisory)(
        Diagnostic(
          BlockingRuleNeedsEnforcement,
          s"$path.enforcement",
          "blocking rule cannot be advisory"
        )
      )
    missingTargetFinding.toList ++ publicTargetDiagnostics(rule, path, references) ++
      blockingAdvisoryFinding.toList ++
      rule.enforcement.toList.zipWithIndex.flatMap((enforcement, index) =>
        enforcementDiagnostics(
          enforcement,
          ContractDocument.enforcementPath(path, rule, index),
          references
        )
      )

  private def publicTargetDiagnostics(
      rule: Rule,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val hasAccessRule = rule.enforcement.exists(_.isInstanceOf[Enforcement.AccessRule])
    if rule.severity != RuleSeverity.Blocking || !hasAccessRule then Nil
    else
      references.governedUseCases(rule).filter(_.access == Access.Public).map { useCase =>
        Diagnostic(
          PublicAccessRuleNotEnforced,
          s"$path.appliesTo",
          s"blocking access rule '${rule.id}' targets public operation '${useCase.id}'",
          Some("Declare non-public access for an operation governed by an access rule.")
        )
      }

  private def enforcementDiagnostics(
      enforcement: Enforcement,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val errorCodeFinding = enforcement.rejectionCode.flatMap(errorCodeDiagnostic(_, path))
    val noticeWindowFindings = enforcement match
      case window: Enforcement.MinTimeBefore => windowDiagnostics(window, path, references)
      case _ => Nil
    errorCodeFinding.toList ++ noticeWindowFindings

  private def errorCodeDiagnostic(code: String, path: String): Option[Diagnostic] =
    Option.when(!UpperSnake.matches(code))(
      Diagnostic(InvalidErrorCode, s"$path.code", s"'$code' must be UPPER_SNAKE_CASE")
    )

  private def windowDiagnostics(
      window: Enforcement.MinTimeBefore,
      path: String,
      references: ContractReferences
  ): List[Diagnostic] =
    val anchorFinding = TemporalRuleValidation.anchorDiagnostic(
      window.anchor,
      references.anchorField(window),
      MinTimeBeforeAnchorTypeMismatch,
      path,
      "notice window anchor"
    )
    // No framework value carries the deadline for validation to compare.
    val unsupportedLeadTime = Diagnostic(
      UnsupportedFacet,
      s"$path.atLeast",
      s"a lead time of ${window.atLeast.unit.prose(window.atLeast.amount)} is declared but no " +
        "framework value carries it; nothing compares the handler's own comparison " +
        "against this number"
    )
    anchorFinding.toList :+ unsupportedLeadTime
