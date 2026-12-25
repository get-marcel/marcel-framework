package marcel.cli.drift

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

private[cli] object TemporalRuleDrift:
  import DriftDiagnostic.mismatch

  private final case class ExpectedTemporalRule(
      entityRef: String,
      key: String,
      anchor: TemporalAnchor,
      offsetMillis: Long,
      whenAlreadyPast: AlreadyPast,
      path: String
  )

  private val DeclarationsPath = "temporalRules"

  def diagnostics(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val expected = expectedRules(contract)
    val declarationsByKey = actual.temporalRules.groupBy(rule => (rule.entityRef, rule.key))
    uninspectable(actual) ++
      duplicates(declarationsByKey) ++
      expected.flatMap(wanted =>
        declarationDrift(
          wanted,
          declarationsByKey.get((wanted.entityRef, wanted.key)).flatMap(_.headOption)
        )
      ) ++
      unowned(expected, actual)

  private def expectedRules(contract: Contract): List[ExpectedTemporalRule] =
    contract.document.positionedTemporalRules.flatMap { (rule, path) =>
      val entityRef = contract.entity(rule).ref
      val baseOffset = TemporalOffset.millis(rule.offset)
      rule.action match
        case _: TemporalAction.Emit =>
          List(
            ExpectedTemporalRule(
              entityRef,
              rule.key,
              rule.anchor,
              baseOffset,
              rule.whenAlreadyPast,
              path
            )
          )
        case TemporalAction.Escalate(steps) =>
          steps.toList.zipWithIndex.map { (step, stepIndex) =>
            ExpectedTemporalRule(
              entityRef,
              s"${rule.key}/${step.key}",
              rule.anchor,
              baseOffset + TemporalOffset.millis(step.offset),
              rule.whenAlreadyPast,
              s"$path.action.steps[$stepIndex]"
            )
          }
    }

  private def uninspectable(actual: AppContractSnapshot): List[Diagnostic] =
    actual.temporalRuleIssues.map { problem =>
      Diagnostic(
        DriftCode.UninspectableTemporalRuleDeclaration,
        DeclarationsPath,
        problem.message,
        source = Some(problem.source),
        hint = Some(
          "Keep entity, key, anchor and offsets as literal TemporalRule DSL declarations. Conditions and emitted drafts remain unchecked."
        )
      )
    }

  private def duplicates(
      declarationsByKey: Map[(String, String), List[ActualTemporalRule]]
  ): List[Diagnostic] =
    declarationsByKey.collect {
      case ((entity, key), declarations) if declarations.sizeIs > 1 =>
        Diagnostic(
          DriftCode.DuplicateTemporalRuleDeclaration,
          DeclarationsPath,
          s"Scala declares temporal rule '$entity/$key' more than once",
          source = declarations.headOption.map(_.source)
        )
    }.toList

  private def declarationDrift(
      wanted: ExpectedTemporalRule,
      declaration: Option[ActualTemporalRule]
  ): List[Diagnostic] =
    declaration match
      case None =>
        List(
          Diagnostic(
            DriftCode.MissingTemporalRuleDeclaration,
            wanted.path,
            s"missing Scala temporal rule: ${wanted.entityRef}/${wanted.key}",
            hint = Some("Run marcel app scaffold to add an inactive temporal-rule scaffold.")
          )
        )
      case Some(found) => compiledFacts(wanted, found)

  private def compiledFacts(
      wanted: ExpectedTemporalRule,
      found: ActualTemporalRule
  ): List[Diagnostic] =
    val ruleIdentity = s"${wanted.entityRef}/${wanted.key}"
    List(
      Option.when(found.anchor != wanted.anchor)(
        mismatch(
          DriftCode.TemporalRuleAnchorMismatch,
          s"${wanted.path}.anchor",
          s"$ruleIdentity uses a different anchor",
          Divergence.of(expected = wanted.anchor.toString, actual = found.anchor.toString),
          found.source
        )
      ),
      Option.when(found.offsetMillis != wanted.offsetMillis)(
        mismatch(
          DriftCode.TemporalRuleOffsetMismatch,
          s"${wanted.path}.offset",
          s"$ruleIdentity uses a different offset",
          Divergence.of(expected = wanted.offsetMillis, actual = found.offsetMillis),
          found.source
        )
      ),
      Option.when(found.whenAlreadyPast != wanted.whenAlreadyPast)(
        mismatch(
          DriftCode.TemporalRuleWhenAlreadyPastMismatch,
          s"${wanted.path}.whenAlreadyPast",
          s"$ruleIdentity declares a different already-past policy",
          Divergence.of(expected = wanted.whenAlreadyPast, actual = found.whenAlreadyPast),
          found.source,
          hint = Some(
            "The contract and the .ifAlreadyPast hop answer the same question: what happens to " +
              "an instant that had already passed when the row was created."
          )
        )
      ),
      Option.when(!found.registered)(
        Diagnostic(
          DriftCode.MissingTemporalRuleRegistration,
          wanted.path,
          s"$ruleIdentity is declared but AppMain.temporalRules does not register its rule set",
          source = Some(found.source),
          hint = Some("Registration is implementation wiring and is never added automatically.")
        )
      )
    ).flatten

  private def unowned(
      expected: List[ExpectedTemporalRule],
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val ownedIdentities = expected.map(rule => (rule.entityRef, rule.key)).toSet
    actual.temporalRules
      .filterNot(rule => ownedIdentities((rule.entityRef, rule.key)))
      .map { rule =>
        Diagnostic(
          if rule.registered then DriftCode.UnownedExposedTemporalRule
          else DriftCode.UnownedTemporalRuleDeclaration,
          DeclarationsPath,
          s"Scala temporal rule ${rule.entityRef}/${rule.key} has no contract declaration",
          source = Some(rule.source)
        )
      }
