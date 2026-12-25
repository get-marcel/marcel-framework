package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class FilePlacementValidationSpec extends FunSuite:

  private def placementIssues(document: ContractDocument): List[(String, String)] =
    ContractFixtures
      .issuesOf(document)
      .filter(_.code == ContractCode.FilePlacementForbidden)
      .map(issue => issue.path -> issue.message)

  private val pageShape =
    ValueShape.ObjectOf(List(Field("image", "Imagem", ValueShape.File)))

  test("an entity holds a file only as a top-level field") {
    val report = Entity(
      "report",
      "Relatório",
      "Report",
      "Um relatório com anexos.",
      List(
        Field("scan", "Digitalização", ValueShape.File),
        Field("preview", "Prévia", ValueShape.File, required = false),
        Field("attachments", "Anexos", ValueShape.ListOf(ValueShape.File)),
        Field("pages", "Páginas", ValueShape.ListOf(pageShape))
      ),
      visibility = Visibility.Authenticated
    )
    val document =
      ContractFixtures.initializedDocument.copy(model = ContractModel(List(report)))

    assertEquals(
      placementIssues(document),
      List(
        "model.entities[0].fields[2].type" ->
          ("'attachments' is a file inside a list or object shape on entity 'report', which " +
            "the framework stores as opaque JSON"),
        "model.entities[0].fields[3].type" ->
          ("'pages.image' is a file inside a list or object shape on entity 'report', which " +
            "the framework stores as opaque JSON")
      )
    )
  }

  test("no operation argument carries a file, and a query result may hold one anywhere") {
    val attach = UseCase.Command(
      "attach",
      "Anexar",
      "AttachCommand",
      description = Some("Anexa um arquivo."),
      args = List(Field("document", "Documento", ValueShape.File)),
      effects = NonEmptyList.of(Effect.EmitEvent("Attached"))
    )
    val search = UseCase.ExternalQuery(
      "search-pages",
      "Buscar páginas",
      "SearchPagesQuery",
      description = Some("Busca páginas."),
      args = List(Field("example", "Exemplo", pageShape)),
      result = ValueShape.ListOf(pageShape)
    )
    val listScans = UseCase.LiveQuery(
      "list-scans",
      "Listar digitalizações",
      "ListScansQuery",
      description = Some("Lista digitalizações."),
      result = ValueShape.File
    )
    val document = ContractFixtures.initializedDocument.copy(domains =
      List(Domain("main", None, None, List(attach, search, listScans), Nil, Nil))
    )

    assertEquals(
      placementIssues(document),
      List(
        "domains[0].cases[0].args[0].type" ->
          "'document' is a file in an operation argument, which would let the caller name a stored file",
        "domains[0].cases[1].args[0].type" ->
          "'example.image' is a file in an operation argument, which would let the caller name a stored file"
      )
    )
  }

  test("an uploaded file is allowed only as the direct type of a command argument") {
    val upload = ValueShape.FileContent
    val report = Entity(
      "report",
      "Relatório",
      "Report",
      "Um relatório com anexo.",
      List(Field("scan", "Digitalização", upload)),
      visibility = Visibility.Authenticated
    )
    val attach = UseCase.Command(
      "attach",
      "Anexar",
      "AttachCommand",
      description = Some("Anexa arquivos."),
      args = List(
        Field("document", "Documento", upload),
        Field("photo", "Foto", upload, required = false),
        Field("pages", "Páginas", ValueShape.ListOf(upload))
      ),
      effects = NonEmptyList.of(Effect.EmitEvent("Attached"))
    )
    val search = UseCase.ExternalQuery(
      "search-image",
      "Buscar por imagem",
      "SearchImageQuery",
      description = Some("Busca por imagem."),
      args = List(Field("example", "Exemplo", upload)),
      result = ValueShape.ObjectOf(List(Field("image", "Imagem", upload)))
    )
    val document = ContractFixtures.initializedDocument.copy(
      model = ContractModel(List(report)),
      domains = List(Domain("main", None, None, List(attach, search), Nil, Nil))
    )

    assertEquals(
      placementIssues(document).toSet,
      Set(
        "model.entities[0].fields[0].type" -> "scan",
        "domains[0].cases[0].args[2].type" -> "pages",
        "domains[0].cases[1].args[0].type" -> "example",
        "domains[0].cases[1].result" -> "result.image"
      ).map((path, name) =>
        path -> s"'$name' is an uploaded file's content outside a command argument"
      )
    )
  }
