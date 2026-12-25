package marcel.cli.drift

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

class ShapeConformanceSpec extends FunSuite:
  private val shapes = ShapeLookup(ContractFixtures.emptyContract, Map.empty)

  private def title(required: Boolean): Field =
    Field("title", "Título", ValueShape.Text(), required = required)

  test("a field conforms when its Scala type is Option exactly when the field is optional") {
    assertEquals(
      List(
        ShapeConformance.isFieldConformant(title(required = true), "String", shapes),
        ShapeConformance.isFieldConformant(title(required = true), "Option[String]", shapes),
        ShapeConformance.isFieldConformant(title(required = false), "Option[String]", shapes),
        ShapeConformance.isFieldConformant(title(required = false), "String", shapes),
        ShapeConformance.isFieldConformant(title(required = false), "Option[Long]", shapes)
      ),
      List(true, false, true, false, false)
    )
  }

  test("a field mismatch names the missing Option, or the inner type that differs") {
    assertEquals(
      List(
        ShapeConformance.explainFieldMismatch(title(required = false), "String", shapes),
        ShapeConformance.explainFieldMismatch(title(required = false), "Option[Long]", shapes),
        ShapeConformance.explainFieldMismatch(title(required = true), "Option[String]", shapes),
        ShapeConformance.explainFieldMismatch(title(required = false), "Option[String]", shapes)
      ),
      List(
        Some("optional in the contract, required in Scala"),
        Some("expected String, found Long"),
        Some("expected String, found Option[String]"),
        None
      )
    )
  }

  test("a patch argument conforms only as the framework Patch of its shape, extending PatchShape") {
    val patch = PatchOf("appointment", "Rescheduling", NonEmptyList.of("startsAt"))
    val shapes = ShapeLookup(ContractFixtures.loadedContract(ContractFixtures.valid), Map.empty)
    val shape = ActualPatchShape("Rescheduling", Some("Appointment"), List("startsAt"))
    def explain(scalaType: String, resolved: Option[ActualPatchShape]): Option[String] =
      ShapeConformance.patchMismatch(
        patch,
        ActualField("edit", scalaType, scalaType, resolved),
        shapes
      )
    val framework = "marcel.Patch[Rescheduling]"
    assertEquals(
      List(
        explain(framework, Some(shape)),
        explain("Patch[Rescheduling]", None),
        explain("marcel.Patch[Other]", Some(shape.copy(ref = "Other"))),
        explain(framework, Some(shape.copy(entity = Some("Invoice")))),
        explain(framework, Some(shape.copy(entity = None))),
        explain(framework, Some(shape.copy(fields = Nil)))
      ),
      List(
        None,
        Some("expected marcel.Patch[Rescheduling], found Patch[Rescheduling]"),
        Some("expected marcel.Patch[Rescheduling], found marcel.Patch[Other]"),
        Some("'Rescheduling' does not extend PatchShape[Appointment]"),
        Some("'Rescheduling' does not extend PatchShape[Appointment]"),
        Some("'Rescheduling' declares (), the contract patches (startsAt)")
      )
    )
  }
