package marcel.contracts

import io.circe.Printer
import io.circe.syntax.*
import sttp.apispec.{Schema as DocumentSchema, SchemaLike}
import sttp.apispec.openapi.{OpenAPI, Operation, PathItem}
import sttp.apispec.openapi.circe.*
import sttp.tapir.docs.openapi.{OpenAPIDocsInterpreter, OpenAPIDocsOptions}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object GenerateAppServedContract:

  private val DocumentVersion = "1"

  // A clash fails generation instead of renaming an existing component.
  private val docsOptions: OpenAPIDocsOptions =
    OpenAPIDocsOptions.default.copy(
      failOnDuplicateSchemaName = true,
      defaultDecodeFailureOutput = AppServedContract.decodeFailureOutput
    )

  def main(args: Array[String]): Unit =
    args.toList match
      case outputFile :: Nil =>
        val _ = Files.writeString(Path.of(outputFile), document, StandardCharsets.UTF_8)
      case _ =>
        System.err.println("usage: GenerateAppServedContract <output-file>")
        sys.exit(2)

  private def document: String =
    val openApi = OpenAPIDocsInterpreter(docsOptions)
      .toOpenAPI(AppServedContract.documentedEndpoints, AppServedContract.Title, DocumentVersion)
    Printer.spaces2.print(withSortedResponseBodies(openApi).asJson) + "\n"

  // Tapir merges a status's bodies through a Set, so their order is unstable.
  private def withSortedResponseBodies(openApi: OpenAPI): OpenAPI =
    def sorted(operation: Operation): Operation =
      operation.copy(responses =
        operation.responses.copy(responses = operation.responses.responses.map {
          case (statusKey, Right(response)) =>
            statusKey -> Right(
              response.copy(content =
                response.content.map((contentType, mediaType) =>
                  contentType -> mediaType.copy(schema = mediaType.schema.map(sortedAnyOf))
                )
              )
            )
          case unchanged => unchanged
        })
      )
    def sortedItem(item: PathItem): PathItem =
      item.copy(
        get = item.get.map(sorted),
        put = item.put.map(sorted),
        post = item.post.map(sorted),
        delete = item.delete.map(sorted),
        patch = item.patch.map(sorted)
      )
    openApi.copy(paths =
      openApi.paths.copy(pathItems =
        openApi.paths.pathItems.map((path, item) => path -> sortedItem(item))
      )
    )

  private def sortedAnyOf(schema: SchemaLike): SchemaLike =
    schema match
      case documentSchema: DocumentSchema if documentSchema.anyOf.nonEmpty =>
        documentSchema.copy(anyOf = documentSchema.anyOf.sortBy(referencedComponent))
      case otherSchema => otherSchema

  private def referencedComponent(schema: SchemaLike): String =
    schema match
      case documentSchema: DocumentSchema => documentSchema.$ref.getOrElse("")
      case _ => ""
