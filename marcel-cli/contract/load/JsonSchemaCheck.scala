package marcel.cli.contract.load

import com.fasterxml.jackson.databind.JsonNode
import com.fasterxml.jackson.databind.node.MissingNode
import com.networknt.schema.{Error as SchemaError, InputFormat, SchemaRegistry}
import com.networknt.schema.dialect.Dialects
import marcel.cli.report.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** Central schema validation distinguishes input from checker errors. */
object JsonSchemaCheck:

  final case class Violation(instanceLocation: String, message: String, hint: Option[String])

  enum Outcome:
    case Checked(violations: List[Violation])
    case ToolFailed(message: String)

  enum ReportedAt:
    case ViolatingNode
    case File(relativePath: String)

  def run(schemaPath: Path, raw: String): Outcome =
    try
      val registry = SchemaRegistry.withDialect(Dialects.getDraft202012())
      val schema =
        registry.getSchema(Files.readString(schemaPath, StandardCharsets.UTF_8), InputFormat.JSON)
      Outcome.Checked(
        schema
          .validate(raw, InputFormat.JSON)
          .asScala
          .toList
          .map(error =>
            Violation(
              error.getInstanceLocation.toString.stripPrefix("/"),
              error.getMessage,
              hint(schema.getSchemaNode, error)
            )
          )
      )
    catch case error: Exception => Outcome.ToolFailed(error.getMessage)

  def diagnostics(
      schemaPath: Path,
      raw: String,
      code: DiagnosticCode,
      reportedAt: ReportedAt
  ): List[Diagnostic] =
    run(schemaPath, raw) match
      case Outcome.Checked(violations) =>
        violations.zipWithIndex.map { (violation, index) =>
          val isFirstWithHint = !violations.take(index).exists(_.hint == violation.hint)
          val hint = violation.hint.filter(_ => isFirstWithHint)
          reportedAt match
            case ReportedAt.ViolatingNode =>
              Diagnostic(code, violation.instanceLocation, violation.message, hint = hint)
            case ReportedAt.File(relativePath) =>
              Diagnostic(
                code,
                relativePath,
                s"${violation.instanceLocation}: ${violation.message}",
                hint = hint
              )
        }
      case Outcome.ToolFailed(message) =>
        List(Diagnostic(ToolCode.ContractSchemaToolError, schemaPath.toString, message))

  // A failed oneOf/anyOf branch may not be the one the author meant.
  private def hint(root: JsonNode, error: SchemaError): Option[String] =
    val evaluationPath = error.getEvaluationPath
    if evaluationPath.contains("oneOf") || evaluationPath.contains("anyOf") then None
    else
      (0 until evaluationPath.getNameCount)
        .scanLeft(root)((schemaNode, index) =>
          evaluatedChild(root, schemaNode, evaluationPath.getElement(index))
        )
        .drop(1)
        .map(_.path("description"))
        .findLast(_.isTextual)
        .map(_.asText)

  private def evaluatedChild(root: JsonNode, schemaNode: JsonNode, segment: Any): JsonNode =
    segment match
      case index: Integer => schemaNode.path(index.intValue)
      case "$ref" =>
        schemaNode.path("$ref").asText match
          case localReference if localReference.startsWith("#") =>
            root.at(localReference.stripPrefix("#"))
          case _ => MissingNode.getInstance
      case keyword => schemaNode.path(keyword.toString)
