package marcel.cli.inspection.readers

import cats.data.NonEmptyList
import marcel.cli.compile.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.drift.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

class TypeSurfaceSpec extends FunSuite:

  private val specStub =
    """package marcel

package read {
trait QuerySpec[S, AuthContext, A, P, R]
}
"""

  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.read.*
import marcel.values.*

enum Priority:
  case Low, High

case class Line(sku: NonEmptyString, quantity: PositiveInt)

trait Alpha
trait Beta
trait Gamma

// Composite types: unusual in a real app's fields, but two DIFFERENT groupings must never render
// to the same string — that would make an incompatible type compare as conformant.
case class Shapes(
    intersectionOfUnion: Alpha & (Beta | Gamma),
    unionOfIntersection: (Alpha & Beta) | Gamma,
    chainedIntersection: Alpha & Beta & Gamma
)

case class Customer(id: RefTo[Customer], createdAt: Instant, updatedAt: Instant, name: NonEmptyString)
    extends Entity[Customer]

case class Order(
    id: RefTo[Order],
    createdAt: Instant,
    updatedAt: Instant,
    title: NonEmptyString,
    total: MoneyCents["BRL"],
    rating: BoundedInt[1, 5],
    nickname: LengthString[2, 8],
    note: Option[String],
    tags: List[NonEmptyString],
    installments: Option[List[MoneyCents["BRL"]]],
    customer: RefTo[Customer],
    priority: Priority,
    label: Label,
    dueAt: java.time.Instant,
    // Outside the contract's dialect. `java.util.List` shares a simple name with the collection the
    // contract means, and a foreign `NonEmptyString` shares one with a domain primitive.
    foreignList: java.util.List[String],
    foreignMoment: java.util.Date,
    foreignText: foreign.NonEmptyString
) extends Entity[Order]

case class Schema(orders: Order, customers: Customer)

case class ListLinesQuery(orderId: RefTo[Order])
object ListLinesQuery extends QuerySpec[Schema, Any, ListLinesQuery, Any, List[Line]]

case class OrderTotalQuery(orderId: RefTo[Order])
object OrderTotalQuery
    extends QuerySpec[Schema, Any, OrderTotalQuery, Any, Option[MoneyCents["BRL"]]]
"""

  private val foreignSource =
    """package foreign

class NonEmptyString
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-type-surface", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/domainPrimitives.scala" -> AppWorkspace.primitivesStub,
      "shared/QuerySpec.scala" -> specStub,
      "shared/foreign.scala" -> foreignSource,
      "shared/App.scala" -> appSource
    )

  private def fieldTypes(ref: String): Map[String, String] =
    actual.entities
      .find(_.ref == ref)
      .getOrElse(fail(s"entity $ref missing"))
      .fields
      .map(field => field.name -> field.scalaType)
      .toMap

  test("entity field types render structurally, with no package noise") {
    assertEquals(
      fieldTypes("Order"),
      Map(
        "title" -> "NonEmptyString",
        "total" -> "MoneyCents[\"BRL\"]",
        "rating" -> "BoundedInt[1,5]",
        "nickname" -> "LengthString[2,8]",
        "note" -> "Option[String]",
        "tags" -> "List[NonEmptyString]",
        "installments" -> "Option[List[MoneyCents[\"BRL\"]]]",
        "customer" -> "RefTo[Customer]",
        "priority" -> "Priority",
        "label" -> "String",
        "dueAt" -> "Instant",
        "foreignList" -> "java.util.List[String]",
        "foreignMoment" -> "java.util.Date",
        "foreignText" -> "foreign.NonEmptyString"
      )
    )
  }

  test("a constructor outside the dialect keeps its qualification and conforms to nothing") {
    val order = fieldTypes("Order")
    val declaredList = ValueShape.ListOf(ValueShape.Text())

    def conformsToList(scalaType: String): Boolean =
      ShapeConformance.isConformant(
        declaredList,
        scalaType,
        ShapeLookup(ContractFixtures.emptyContract, Map.empty)
      )

    assertEquals(order("foreignList"), "java.util.List[String]")
    assert(!conformsToList(order("foreignList")), "java.util.List must not pass as a declared list")
    assert(conformsToList("List[String]"))

    assertEquals(order("foreignText"), "foreign.NonEmptyString")

    assertEquals(order("tags"), "List[NonEmptyString]")
    assertEquals(order("note"), "Option[String]")
    assertEquals(order("dueAt"), "Instant")
    assertEquals(order("total"), "MoneyCents[\"BRL\"]")
    assertEquals(order("customer"), "RefTo[Customer]")
    assertEquals(order("priority"), "Priority")
    assertEquals(actual.products.find(_.ref == "Line").map(_.ref), Some("Line"))
  }

  test("product fields and query result types use the same rendering") {
    assertEquals(
      actual.products.find(_.ref == "Line").map(_.fields),
      Some(
        List(
          ActualField("sku", "NonEmptyString", "marcel.values.NonEmptyString"),
          ActualField("quantity", "PositiveInt", "marcel.values.PositiveInt")
        )
      )
    )
    assertEquals(
      actual.operations.map(value => value.ref -> value.resultType).toMap,
      Map(
        "ListLinesQuery" -> Some(ActualResultType("List[Line]", "List[Line]")),
        "OrderTotalQuery" -> Some(
          ActualResultType(
            "Option[MoneyCents[\"BRL\"]]",
            "Option[marcel.values.MoneyCents[\"BRL\"]]"
          )
        )
      )
    )
  }

  test("intersection and union grouping survives the rendering") {
    val shapes = actual.products
      .find(_.ref == "Shapes")
      .getOrElse(fail("Shapes missing"))
      .fields
      .map(field => field.name -> field.scalaType)
      .toMap
    assertEquals(
      shapes,
      Map(
        "intersectionOfUnion" -> "Alpha&(Beta|Gamma)",
        "unionOfIntersection" -> "Alpha&Beta|Gamma",
        "chainedIntersection" -> "Alpha&Beta&Gamma"
      )
    )
    assertNotEquals(shapes("intersectionOfUnion"), shapes("unionOfIntersection"))
    assert(
      !ShapeConformance.isConformant(shapes("intersectionOfUnion"), shapes("unionOfIntersection")),
      "A & (B | C) must not conform to (A & B) | C"
    )
  }

  private lazy val customerAndPriority: Contract =
    ContractFixtures.resolvedOnlyContract(
      ContractFixtures.initializedDocument.copy(model =
        ContractModel(
          entities = List(
            Entity("customer", "Customer", "Customer", "A buyer.", visibility = Visibility.Public)
          ),
          enums = List(
            ContractEnum(
              "priority",
              "Priority",
              "Priority",
              "How urgent.",
              NonEmptyList.of(EnumValue("high", "High", "High", "Urgent."))
            )
          )
        )
      )
    )

  test("the compiled surface conforms to the declared contract with no prefix stripping") {
    val references = customerAndPriority
    val products = actual.products.map(value => value.ref -> value).toMap
    val order = fieldTypes("Order")

    def isConformant(shape: ValueShape, field: String): Boolean =
      ShapeConformance.isConformant(shape, order(field), ShapeLookup(references, products))

    assert(isConformant(ValueShape.Text(minLength = Some(1)), "title"))
    assert(isConformant(ValueShape.Money(ContractFixtures.currency("BRL")), "total"))
    assert(isConformant(ValueShape.Integer(NumericDomain.Range(Some(1), Some(5))), "rating"))
    assert(isConformant(ValueShape.Text(minLength = Some(2), maxLength = Some(8)), "nickname"))
    assert(isConformant(ValueShape.ListOf(ValueShape.Text(minLength = Some(1))), "tags"))
    assert(isConformant(ValueShape.Reference("customer"), "customer"))
    assert(isConformant(ValueShape.EnumRef("priority"), "priority"))
    assert(isConformant(ValueShape.Text(), "label"))
    assert(isConformant(ValueShape.DateTime, "dueAt"))
    assert(isConformant(ValueShape.Integer(NumericDomain.Range(Some(1), None)), "rating"))
    val line = ValueShape.ObjectOf(
      List(
        Field("sku", "SKU", ValueShape.Text(minLength = Some(1))),
        Field("quantity", "Quantidade", ValueShape.Integer(NumericDomain.Range(Some(1), None)))
      )
    )
    assert(
      ShapeConformance.isConformant(
        ValueShape.ListOf(line),
        actual.operations
          .find(_.ref == "ListLinesQuery")
          .flatMap(_.resultType)
          .map(_.contractSpelling)
          .getOrElse(fail("ListLinesQuery result missing")),
        ShapeLookup(references, products)
      )
    )
    assert(!isConformant(ValueShape.Money(ContractFixtures.currency("USD")), "total"))
    assert(!isConformant(ValueShape.Bool, "title"))
  }
