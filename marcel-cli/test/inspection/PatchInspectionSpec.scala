package marcel.cli.inspection

import cats.data.NonEmptyList
import java.nio.file.Files
import scala.concurrent.duration.*
import marcel.cli.contract.ContractFixtures
import marcel.cli.contract.model.*
import marcel.cli.drift.{ShapeConformance, ShapeLookup}
import marcel.cli.inspection.inventory.*
import marcel.cli.scaffold.FrameworkJars
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

class PatchInspectionSpec extends FunSuite:
  override val munitTimeout = 5.minutes

  private lazy val snapshot: AppContractSnapshot =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-patch-inspection"))
    FrameworkJars.renderDevProject(workspace.root)
    AppWorkspace.write(
      workspace,
      "shared/Task.scala",
      """package app
        |import io.circe.JsonObject
        |import marcel.entity.PatchShape
        |import marcel.values.HexColor
        |final case class Patch[S](fields: Map[String, String])
        |object TaskMetadata:
        |  final case class Details(note: String)
        |final case class Task(title: String, color: Option[HexColor], details: TaskMetadata.Details, extra: JsonObject)
        |final case class Project(title: String)
        |object TaskEdits:
        |  final case class Details(title: String) extends PatchShape[Task]
        |object ProjectEdits:
        |  final case class Details(title: String, owner: String) extends PatchShape[Project]
        |final case class EditProbe(
        |    real: marcel.entity.Patch[TaskEdits.Details],
        |    other: marcel.entity.Patch[ProjectEdits.Details],
        |    fake: Patch[TaskEdits.Details]
        |)
        |""".stripMargin
    )
    AppWorkspace.inspectedJvmAt(workspace).contract

  private def fieldsOf(product: String): Map[String, ActualField] =
    snapshot.products
      .find(_.ref == product)
      .getOrElse(fail(s"Missing $product"))
      .fields
      .map(field => field.name -> field)
      .toMap

  test("a framework Patch records the exact shape it names; an app namesake records none") {
    val probe = fieldsOf("EditProbe")
    assertEquals(
      List("real", "other", "fake").map(name => probe(name).scalaType -> probe(name).patch),
      List(
        "marcel.Patch[Details]" -> Some(ActualPatchShape("Details", Some("Task"), List("title"))),
        "marcel.Patch[Details]" ->
          Some(ActualPatchShape("Details", Some("Project"), List("title", "owner"))),
        "Patch[Details]" -> None
      )
    )
  }

  test("patch conformance compares the shape a command argument resolves to, not its name") {
    val probe = fieldsOf("EditProbe")
    val contract = ContractFixtures.loadedContract(
      ContractFixtures.initializedDocument.copy(model =
        ContractModel(entities =
          List(
            Entity(
              "task",
              "Tarefa",
              "Task",
              "Uma tarefa.",
              List(Field("title", "Título", ValueShape.Text())),
              visibility = Visibility.Authenticated
            )
          )
        )
      )
    )
    val shapes = ShapeLookup(contract, snapshot.productsByRef)
    val patch = PatchOf("task", "Details", NonEmptyList.one("title"))
    assertEquals(
      List("real", "other", "fake").map(name =>
        ShapeConformance.patchMismatch(patch, probe(name), shapes)
      ),
      List(
        None,
        Some("'Details' does not extend PatchShape[Task]"),
        Some("expected marcel.Patch[Details], found Patch[Details]")
      )
    )
  }

  test("a field's source type compiles in package app without imports") {
    assertEquals(
      fieldsOf("Task").view.mapValues(_.sourceType).toMap,
      Map(
        "title" -> "String",
        "color" -> "Option[marcel.values.HexColor]",
        "details" -> "TaskMetadata.Details",
        "extra" -> "io.circe.JsonObject"
      )
    )
  }
