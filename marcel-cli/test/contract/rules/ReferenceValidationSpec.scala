package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.{FunSuite, Location}

final class ReferenceValidationSpec extends FunSuite:

  private val service = Entity(
    "service",
    "Serviço",
    "Service",
    "Definição atual do serviço.",
    List(Field("name", "Nome", ValueShape.Text())),
    visibility = Visibility.Authenticated
  )

  private def booking(serviceField: Field, others: Field*): Entity =
    Entity(
      "booking",
      "Agendamento",
      "Booking",
      "Compromisso aceito.",
      serviceField :: others.toList,
      recordKind = RecordKind.ImmutableRecord,
      visibility = Visibility.Authenticated
    )

  private def serviceReference(semantics: ReferenceSemantics): Field =
    Field(
      "serviceId",
      "Serviço",
      ValueShape.Reference("service"),
      referenceSemantics = Some(semantics)
    )

  private def findings(entities: Entity*)(using Location): List[(DiagnosticCode, String)] =
    ContractFixtures.findingsOf(
      ContractFixtures.initializedDocument.copy(model = ContractModel(entities.toList))
    )

  private val semanticsPath = "model.entities[1].fields[0].referenceSemantics"

  test("a captured field must match its source in type and requiredness") {
    def capturing(serviceNameCopy: Field): Entity =
      booking(
        serviceReference(
          ReferenceSemantics.Capture(NonEmptyList.of(CapturedField("name", "serviceName")))
        ),
        serviceNameCopy
      )
    assertEquals(
      findings(service, capturing(Field("serviceName", "Nome", ValueShape.Integer()))),
      List(ContractCode.CaptureFieldTypeMismatch -> s"$semanticsPath.capturedFields[0]")
    )
    assertEquals(
      findings(
        service,
        capturing(Field("serviceName", "Nome", ValueShape.Text(), required = false))
      ),
      List(ContractCode.CaptureFieldTypeMismatch -> s"$semanticsPath.capturedFields[0]")
    )
    assertEquals(findings(service, capturing(Field("serviceName", "Nome", ValueShape.Text()))), Nil)
  }

  test("a durable record cannot cascade-delete with its target; an ephemeral one can") {
    val cascading = booking(serviceReference(ReferenceSemantics.Identity(ContractOnDelete.Cascade)))
    assertEquals(
      findings(service, cascading),
      List(ContractCode.DurableRecordCascadeForbidden -> s"$semanticsPath.onDelete")
    )
    assertEquals(findings(service, cascading.copy(durability = Durability.Ephemeral)), Nil)
  }

  test("a historical record cannot nullify its reference; current state can") {
    val nullifying =
      booking(serviceReference(ReferenceSemantics.Identity(ContractOnDelete.Nullify)))
    assertEquals(
      findings(service, nullifying),
      List(ContractCode.RecordReferenceNullifyForbidden -> s"$semanticsPath.onDelete")
    )
    assertEquals(findings(service, nullifying.copy(recordKind = RecordKind.CurrentState)), Nil)
  }

  test("reference semantics belong only on a reference field") {
    val semanticText =
      Field(
        "note",
        "Nota",
        ValueShape.Text(),
        referenceSemantics = Some(ReferenceSemantics.Identity())
      )
    assertEquals(
      findings(service.copy(fields = service.fields :+ semanticText)),
      List(
        ContractCode.ReferenceSemanticsOnNonReference -> "model.entities[0].fields[1].referenceSemantics"
      )
    )
    assertEquals(findings(service, booking(serviceReference(ReferenceSemantics.Identity()))), Nil)
  }

  test("record references require explicit, type-safe capture semantics") {
    val unsemantic = booking(
      Field("serviceId", "Serviço", ValueShape.Reference("service")),
      Field("serviceName", "Nome contratado", ValueShape.Text())
    )
    assertEquals(
      findings(service, unsemantic),
      List(ContractCode.ReferenceSemanticsRequired -> semanticsPath)
    )

    val capturingName =
      ReferenceSemantics.Capture(NonEmptyList.of(CapturedField("name", "serviceName")))
    val captured = booking(
      serviceReference(capturingName),
      Field("serviceName", "Nome contratado", ValueShape.Text())
    )
    assertEquals(findings(service, captured), Nil)

    val currentStateCapture = service.copy(fields =
      service.fields ++ List(
        Field(
          "parentId",
          "Pai",
          ValueShape.Reference("service"),
          referenceSemantics = Some(
            ReferenceSemantics.Capture(NonEmptyList.of(CapturedField("name", "parentName")))
          )
        ),
        Field("parentName", "Nome do pai", ValueShape.Text())
      )
    )
    assertEquals(
      findings(currentStateCapture, captured),
      List(
        ContractCode.CurrentStateCaptureForbidden ->
          "model.entities[0].fields[1].referenceSemantics.kind"
      )
    )

    val duplicateTarget = captured.copy(fields =
      captured.fields :+ Field(
        "alternateServiceId",
        "Serviço alternativo",
        ValueShape.Reference("service"),
        referenceSemantics = Some(capturingName)
      )
    )
    assertEquals(
      findings(service, duplicateTarget),
      List(
        ContractCode.DuplicateCaptureTarget ->
          "model.entities[1].fields[2].referenceSemantics.capturedFields"
      )
    )
  }

  test("a reference inside an entity's object shape is a contract error") {
    val product =
      Entity("product", "Produto", "Product", "Um produto.", visibility = Visibility.Authenticated)
    val order = Entity(
      "order",
      "Pedido",
      "Order",
      "Um pedido com linhas.",
      List(
        Field(
          "lines",
          "Linhas",
          ValueShape.ListOf(
            ValueShape.ObjectOf(
              List(
                Field("productId", "Produto", ValueShape.Reference("product")),
                Field("quantity", "Quantidade", ValueShape.Integer())
              )
            )
          )
        )
      ),
      visibility = Visibility.Authenticated
    )
    val issues = ContractFixtures.issuesOf(
      ContractFixtures.initializedDocument.copy(model = ContractModel(List(product, order)))
    )
    assertEquals(
      issues.map(issue => issue.code -> issue.path),
      List(ContractCode.ReferenceInsideObjectShape -> "model.entities[1].fields[0].type")
    )
    assert(issues.forall(_.message.contains("lines.productId")), issues)
    val query = UseCase.ExternalQuery(
      "list-lines",
      "Linhas",
      "ListLinesQuery",
      description = Some("Lista as linhas."),
      result = ValueShape.ListOf(
        ValueShape.ObjectOf(List(Field("productId", "Produto", ValueShape.Reference("product"))))
      )
    )
    val page = UseCase.Navigation(
      "lines-page",
      "Linhas",
      "LinesPage",
      route = "/linhas",
      description = Some("Mostra as linhas."),
      uses = List(query.id)
    )
    val withQuery = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(product)),
      domains = List(Domain("main", None, None, List(query, page), Nil, Nil))
    )
    assertEquals(ContractFixtures.findingsOf(withQuery), Nil)
  }

  private def receipt(payer: Field, others: Field*): Entity =
    Entity(
      "receipt",
      "Receipt",
      "Receipt",
      "Who paid.",
      payer :: others.toList,
      recordKind = RecordKind.ImmutableRecord,
      visibility = Visibility.Authenticated
    )

  private def payer(semantics: ReferenceSemantics): Field =
    Field("payerId", "Payer", ValueShape.Reference("user"), referenceSemantics = Some(semantics))

  test("a user reference held by a record cannot cascade-delete off the User row") {
    val cascading = receipt(payer(ReferenceSemantics.Identity(ContractOnDelete.Cascade)))
    val onDelete = "model.entities[0].fields[0].referenceSemantics.onDelete"
    assertEquals(
      findings(cascading),
      List(ContractCode.SystemReferenceCascadeForbidden -> onDelete)
    )
    assertEquals(
      findings(cascading.copy(durability = Durability.Ephemeral)),
      List(ContractCode.SystemReferenceCascadeForbidden -> onDelete)
    )
    assertEquals(
      findings(receipt(payer(ReferenceSemantics.Identity(ContractOnDelete.Restrict)))),
      Nil
    )
  }

  test("a user reference cannot capture User fields, and says so instead of blaming the field") {
    val capturingEmail = receipt(
      payer(
        ReferenceSemantics.Capture(
          NonEmptyList.of(CapturedField("email", "payerEmail")),
          ContractOnDelete.Restrict
        )
      ),
      Field("payerEmail", "Payer email", ValueShape.Text(format = TextFormatKind.Email))
    )
    assertEquals(
      findings(capturingEmail),
      List(
        ContractCode.SystemReferenceCaptureForbidden ->
          "model.entities[0].fields[0].referenceSemantics.kind"
      )
    )
  }
