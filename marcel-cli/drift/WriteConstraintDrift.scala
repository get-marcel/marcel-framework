package marcel.cli.drift

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

private[cli] object WriteConstraintDrift:

  private final case class ExpectedWriteConstraint(
      ruleId: String,
      code: String,
      entityRef: String,
      verbs: List[ContractMutationVerb],
      fields: List[String],
      path: String
  )

  private val DeclarationsPath = "domains.rules.enforcement"

  def diagnostics(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val expected = expectedConstraints(contract)
    val declarationsByRuleId = actual.writeConstraints.groupBy(_.ruleId)
    uninspectable(actual) ++
      duplicates(declarationsByRuleId) ++
      expected.flatMap(wanted =>
        declarationDrift(wanted, declarationsByRuleId.get(wanted.ruleId).flatMap(_.headOption))
      ) ++
      unowned(expected, actual)

  private def expectedConstraints(contract: Contract): List[ExpectedWriteConstraint] =
    contract.document.positionedRules.flatMap { (rule, rulePath) =>
      rule.enforcement.zipWithIndex.collect {
        case (constraint: Enforcement.WriteConstraint, enforcementIndex) =>
          ExpectedWriteConstraint(
            rule.id,
            constraint.code,
            contract.entity(constraint).ref,
            constraint.verbs.toSortedSet.toList,
            constraint.fields.sorted,
            ContractDocument.enforcementPath(rulePath, rule, enforcementIndex)
          )
      }
    }

  private def uninspectable(actual: AppContractSnapshot): List[Diagnostic] =
    actual.writeConstraintIssues.map(problem =>
      Diagnostic(
        DriftCode.UninspectableWriteConstraintDeclaration,
        DeclarationsPath,
        problem.message,
        source = Some(problem.source),
        hint = Some(
          "Return one literal JVM WriteConstraintSet value from AppMain.writeConstraints; keep ruleId, code, entity, verbs and fields literal."
        )
      )
    )

  private def duplicates(
      declarationsByRuleId: Map[String, List[ActualWriteConstraint]]
  ): List[Diagnostic] =
    declarationsByRuleId.collect {
      case (ruleId, declarations) if declarations.sizeIs > 1 =>
        Diagnostic(
          DriftCode.DuplicateWriteConstraintDeclaration,
          DeclarationsPath,
          s"Scala declares write constraint '$ruleId' more than once",
          source = declarations.headOption.map(_.source)
        )
    }.toList

  private def declarationDrift(
      wanted: ExpectedWriteConstraint,
      declaration: Option[ActualWriteConstraint]
  ): List[Diagnostic] =
    declaration match
      case None =>
        List(
          Diagnostic(
            DriftCode.MissingWriteConstraintDeclaration,
            wanted.path,
            s"missing registered Scala write constraint '${wanted.ruleId}'",
            hint = Some(
              "Declare it in jvm/ with WriteConstraint.on and register its literal set from AppMain.writeConstraints."
            )
          )
        )
      case Some(found) =>
        val expectedMetadata = (wanted.code, wanted.entityRef, wanted.verbs, wanted.fields)
        val actualMetadata = (found.code, found.entityRef, found.verbs.sorted, found.fields.sorted)
        List(
          Option.when(expectedMetadata != actualMetadata)(
            DriftDiagnostic.mismatch(
              DriftCode.WriteConstraintMetadataMismatch,
              wanted.path,
              s"write constraint '${wanted.ruleId}' has different ownership metadata",
              Divergence.of(expected = expectedMetadata, actual = actualMetadata),
              found.source
            )
          ),
          Option.when(!found.registered)(
            Diagnostic(
              DriftCode.MissingWriteConstraintRegistration,
              wanted.path,
              s"write constraint '${wanted.ruleId}' is declared but AppMain.writeConstraints does not register its set",
              source = Some(found.source)
            )
          )
        ).flatten

  private def unowned(
      expected: List[ExpectedWriteConstraint],
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val ownedRuleIds = expected.map(_.ruleId).toSet
    actual.writeConstraints.filterNot(value => ownedRuleIds(value.ruleId)).map { value =>
      Diagnostic(
        if value.registered then DriftCode.UnownedExposedWriteConstraint
        else DriftCode.UnownedWriteConstraintDeclaration,
        DeclarationsPath,
        s"Scala write constraint '${value.ruleId}' has no contract declaration",
        source = Some(value.source)
      )
    }
