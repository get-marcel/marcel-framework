package marcel.test

import com.fasterxml.jackson.databind.ObjectMapper
import com.networknt.schema.{JsonSchemaFactory, SpecVersion}
import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

/** A committed OpenAPI document, read for contract tests. */
final class OpenApiDocument(documentPath: Path):

  private val jsonMapper = new ObjectMapper()
  private val schemaFactory = JsonSchemaFactory.getInstance(SpecVersion.VersionFlag.V202012)
  private val ComponentRefPrefix = "#/components/schemas/"

  lazy val document: JsonObject =
    parse(Files.readString(documentPath)).toOption
      .flatMap(_.asObject)
      .getOrElse(missing(s"$documentPath is not a JSON object"))

  def paths: Set[String] =
    document("paths").flatMap(_.asObject).map(_.keys.toSet).getOrElse(Set.empty)

  def operation(path: String, method: String): Json =
    document("paths")
      .flatMap(_.hcursor.downField(path).downField(method).focus)
      .getOrElse(missing(s"$method $path is not documented"))

  def operationId(path: String, method: String): Option[String] =
    operation(path, method).hcursor.get[String]("operationId").toOption

  /** The path and lowercase method of the operation with this id. */
  def operationWithId(operationId: String): (String, String) =
    val operations = for
      (path, pathItem) <- document("paths").flatMap(_.asObject).toList.flatMap(_.toList)
      (method, operation) <- pathItem.asObject.toList.flatMap(_.toList)
      if operation.hcursor.get[String]("operationId").contains(operationId)
    yield (path, method)
    operations.headOption.getOrElse(missing(s"no operation has the id $operationId"))

  def responseSchema(path: String, method: String, status: String): Json =
    operation(path, method).hcursor
      .downField("responses")
      .downField(status)
      .focus
      .map(jsonContentSchema(_, s"$method $path $status"))
      .getOrElse(missing(s"$method $path does not document status $status"))

  def requestSchema(path: String, method: String): Json =
    operation(path, method).hcursor
      .downField("requestBody")
      .focus
      .map(jsonContentSchema(_, s"$method $path request"))
      .getOrElse(missing(s"$method $path documents no request body"))

  def statusesOf(path: String, method: String): Set[String] =
    operation(path, method).hcursor
      .downField("responses")
      .focus
      .flatMap(_.asObject)
      .map(_.keys.toSet)
      .getOrElse(Set.empty)

  def jsonStatusesOf(path: String, method: String): Set[String] =
    operation(path, method).hcursor
      .downField("responses")
      .focus
      .flatMap(_.asObject)
      .map(
        _.toList
          .collect {
            case (status, response)
                if response.hcursor.downField("content").downField("application/json").succeeded =>
              status
          }
          .toSet
      )
      .getOrElse(Set.empty)

  def variantSchemas(schema: Json): List[Json] =
    val unionMembers = List("anyOf", "oneOf").flatMap(unionKeyword =>
      resolved(schema).hcursor.downField(unionKeyword).focus.flatMap(_.asArray).toList.flatten
    )
    if unionMembers.isEmpty then List(schema) else unionMembers.flatMap(variantSchemas)

  def violations(schema: Json, payload: Json): List[String] =
    val standaloneSchema = schema.deepMerge(
      Json.obj(
        "$schema" -> "https://json-schema.org/draft/2020-12/schema".asJson,
        "components" -> document("components").getOrElse(Json.obj())
      )
    )
    schemaFactory
      .getSchema(jsonMapper.readTree(standaloneSchema.noSpaces))
      .validate(jsonMapper.readTree(payload.noSpaces))
      .asScala
      .toList
      .map(_.getMessage)

  private def resolved(schema: Json): Json =
    schema.hcursor
      .get[String]("$ref")
      .toOption
      .map(componentRef =>
        document("components")
          .flatMap(
            _.hcursor
              .downField("schemas")
              .downField(componentRef.stripPrefix(ComponentRefPrefix))
              .focus
          )
          .getOrElse(missing(s"$componentRef is not a component"))
      )
      .fold(schema)(resolved)

  private def jsonContentSchema(content: Json, location: String): Json =
    content.hcursor
      .downField("content")
      .downField("application/json")
      .downField("schema")
      .focus
      .getOrElse(missing(s"$location has no application/json schema"))

  private def missing(problem: String): Nothing = throw new AssertionError(problem)
