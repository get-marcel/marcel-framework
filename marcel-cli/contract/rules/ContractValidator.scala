package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

object ContractValidator:
  import ContractCode.*

  def validate(references: ContractReferences): List[Diagnostic] =
    headerDiagnostics(references.document) ++
      AccessPolicyValidation.diagnostics(references.document) ++
      IdentityValidation.diagnostics(references.document) ++
      NamingValidation.diagnostics(references) ++
      EntityValidation.diagnostics(references) ++
      LifecycleValidation.diagnostics(references) ++
      TemporalRuleValidation.diagnostics(references) ++
      UseCaseValidation.diagnostics(references) ++
      RuleValidation.diagnostics(references) ++
      diagramDiagnostics(references.document)

  private def headerDiagnostics(document: ContractDocument): List[Diagnostic] =
    Option
      .when(document.isInitialized && document.header.isEmpty)(
        Diagnostic(
          AppHeaderRequired,
          "app",
          "initialized contract requires the app header: a non-blank 'app' title and " +
            "'description', and an 'identity' mode",
          Some(
            "Fill all three together. Choose public-only, logged-in or mixed identity; read " +
              "permissions-read-policy before choosing."
          )
        )
      )
      .toList

  private def diagramDiagnostics(document: ContractDocument): List[Diagnostic] =
    document.positionedDiagrams.flatMap((diagram, path) =>
      BlankProse.diagnostic(diagram.mermaid, MermaidRequired, s"$path.mermaid", "diagram source")
    )
