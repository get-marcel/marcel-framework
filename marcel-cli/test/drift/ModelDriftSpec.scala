package marcel.cli.drift

import cats.data.NonEmptyList
import io.circe.syntax.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

final class ModelDriftSpec extends FunSuite:

  test("semantic diff checks entity metadata") {
    val source = SourceLocation("shared/App.scala", 1)
    val entity = Entity(
      "order",
      "Pedido",
      "Order",
      "Compra feita pelo cliente.",
      List(Field("number", "Número", ValueShape.Text())),
      unique = List(UniqueConstraint(NonEmptyList.of("number"))),
      visibility = Visibility.Authenticated
    )
    val contract =
      ContractFixtures.initializedDocument.copy(model = ContractModel(entities = List(entity)))
    val actual = AppContractSnapshot(
      entities = List(
        ActualEntity(
          "Order",
          List(ActualField("number", "String", "String")),
          source,
          unique = List(ActualUnique(List("number"), normalized = false))
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Order", "orders"))
    )
    assertEquals(ContractDiff.compare(ContractFixtures.loadedContract(contract), actual), Nil)
    val drifted = actual.copy(entities = actual.entities.map(_.copy(unique = Nil)))
    assertEquals(
      ContractDiff.compare(ContractFixtures.loadedContract(contract), drifted).map(_.code),
      List(DriftCode.EntityUniqueMismatch)
    )

    val redeclared = actual.copy(entities =
      actual.entities.map(
        _.copy(boundedness = Boundedness.Unbounded, visibility = ActualVisibility.Uninspectable)
      )
    )
    assertEquals(
      ContractDiff
        .compare(ContractFixtures.loadedContract(contract), redeclared)
        .map(issue => (issue.code, issue.expected, issue.actual)),
      List(
        (
          DriftCode.EntityBoundednessMismatch,
          Some("bounded".asJson),
          Some("unbounded".asJson)
        ),
        (
          DriftCode.EntityVisibilityMismatch,
          Some("authenticated".asJson),
          Some("uninspectable".asJson)
        )
      )
    )
  }

  test("field order drift does not cascade into false type mismatches") {
    val source = SourceLocation("shared/App.scala", 1)
    val entity = Entity(
      "item",
      "Item",
      "Item",
      "Um item.",
      List(
        Field("name", "Nome", ValueShape.Text()),
        Field("quantity", "Quantidade", ValueShape.Integer())
      ),
      visibility = Visibility.Authenticated
    )
    val contract =
      ContractFixtures.initializedDocument.copy(model = ContractModel(entities = List(entity)))
    val actual = AppContractSnapshot(
      entities = List(
        ActualEntity(
          "Item",
          List(ActualField("quantity", "String", "String"), ActualField("name", "Long", "Long")),
          source
        )
      ),
      schemaLabels = List(ActualSchemaLabel("Item", "items"))
    )
    val codes =
      ContractDiff.compare(ContractFixtures.loadedContract(contract), actual).map(_.code)
    assertEquals(codes.count(_ == DriftCode.ParameterOrderMismatch), 1)
    assert(!codes.contains(DriftCode.ParameterTypeMismatch))
  }
