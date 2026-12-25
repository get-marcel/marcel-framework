package marcel.cli.scaffold

import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** Generates app.RuleErrors from blocking rule codes. */
object ManagedRuleErrors:
  private[cli] val file: ScaffolderOwnedFile = new ScaffolderOwnedFile(
    SourceRoot.Shared.path("RuleErrors.scala"),
    FileChangeKind.RuleErrors,
    DriftCode.RuleErrorsOutOfSync,
    "generated rule error codes are stale",
    renderBody,
    RuleErrorNames.blockingCodes,
    RefreshTiming.BeforeCompile
  )

  private[cli] def renderBody(contract: Contract): String =
    val declarations = RuleErrorNames
      .blockingCodes(contract)
      .map(code =>
        s"  inline val ${RuleErrorNames.name(code)} = ${ScaffoldRendering.stringLiteral(code)}"
      )
      .mkString("\n")
    val body =
      if declarations.isEmpty then "object RuleErrors"
      else s"object RuleErrors:\n$declarations"
    s"""package app

/** The error code of every blocking rule in the AppContract. Reject with `RuleErrors.<Name>`
  * instead of retyping the code the contract already declares.
  *
  * `inline` so the val's type is its literal: `marcel app describe` and the `WriteConstraint.on`
  * extractor read the code off that type.
  */
$body
"""
