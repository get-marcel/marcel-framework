package marcel.cli.contract.load

import io.circe.DecodingFailure
import io.circe.parser.decode
import marcel.cli.contract.model.*
import marcel.cli.env.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Load requirements as input; do not compare them to the contract. */
object StructuredRequirementsSource:

  enum RequirementsLoad:
    case Absent
    case Loaded(requirements: StructuredRequirements)
    case Invalid(issues: List[Diagnostic])

  /** Shape diagnostics only; this file is never diffed against the contract. */
  def diagnostics(workspace: WorkspaceLayout): List[Diagnostic] =
    load(
      workspace.structuredRequirements,
      CliEnv.structuredRequirementsSchemaPath(workspace.appContract)
    ) match
      case RequirementsLoad.Absent | RequirementsLoad.Loaded(_) => Nil
      case RequirementsLoad.Invalid(issues) => issues

  def load(requirementsPath: Path, schemaPath: Option[Path]): RequirementsLoad =
    if !Files.isRegularFile(requirementsPath) then RequirementsLoad.Absent
    else
      val raw = Files.readString(requirementsPath, StandardCharsets.UTF_8)
      schemaIssues(raw, schemaPath) match
        case issues if issues.nonEmpty => RequirementsLoad.Invalid(issues)
        case _ => decodeRequirements(raw)

  /** Schema validation is optional when no schema file is available. */
  private def schemaIssues(raw: String, schemaPath: Option[Path]): List[Diagnostic] =
    schemaPath.filter(Files.isRegularFile(_)) match
      case None => Nil
      case Some(schema) =>
        JsonSchemaCheck.diagnostics(
          schema,
          raw,
          RequirementsCode.RequirementsSchemaError,
          JsonSchemaCheck.ReportedAt.ViolatingNode
        )

  private def decodeRequirements(raw: String): RequirementsLoad =
    decode[StructuredRequirements](raw) match
      case Left(failure) =>
        val where = failure match
          case decoding: DecodingFailure => ContractLoader.cursorPath(decoding.history)
          case _ => ""
        RequirementsLoad.Invalid(
          List(
            Diagnostic(
              RequirementsCode.RequirementsDecodeError,
              where,
              failure.getMessage,
              hint = Some(
                s"Use schemaVersion ${StructuredRequirements.CurrentSchemaVersion} and the structured requirement fields."
              )
            )
          )
        )
      case Right(requirements) =>
        val versionIssues =
          if requirements.schemaVersion == StructuredRequirements.CurrentSchemaVersion then Nil
          else
            List(
              Diagnostic(
                RequirementsCode.UnsupportedRequirementsVersion,
                "schemaVersion",
                s"expected schemaVersion ${StructuredRequirements.CurrentSchemaVersion}, got ${requirements.schemaVersion}"
              )
            )
        val duplicateIssues = duplicates(requirements)
        if versionIssues.isEmpty && duplicateIssues.isEmpty then
          RequirementsLoad.Loaded(requirements)
        else RequirementsLoad.Invalid(versionIssues ++ duplicateIssues)

  /** Duplicate ids make requirement references ambiguous. */
  private def duplicates(requirements: StructuredRequirements): List[Diagnostic] =
    requirements.requirements
      .groupBy(_.id)
      .filter(_._2.sizeIs > 1)
      .keys
      .toList
      .sorted
      .map(id =>
        Diagnostic(
          RequirementsCode.DuplicateRequirementId,
          "requirements",
          s"requirement id '${id.value}' is declared more than once"
        )
      )
