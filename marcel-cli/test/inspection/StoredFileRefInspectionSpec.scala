package marcel.cli.inspection

import java.nio.file.Files
import scala.concurrent.duration.*
import marcel.cli.contract.model.*
import marcel.cli.drift.{ShapeConformance, ShapeLookup}
import marcel.cli.scaffold.FrameworkJars
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

class StoredFileRefInspectionSpec extends FunSuite:
  override val munitTimeout = 3.minutes

  test("a compiled StoredFileRef field satisfies the file shape and an app namesake does not"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-stored-file-ref"))
    FrameworkJars.renderDevProject(workspace.root)
    AppWorkspace.write(
      workspace,
      "shared/Receipt.scala",
      """package app
        |import marcel.codec.*
        |import marcel.core.*
        |import marcel.entity.*
        |import java.time.Instant
        |final case class StoredFileRef(key: String) derives MarcelCodec
        |final case class Receipt(
        |  id: RefTo[Receipt],
        |  createdAt: Instant,
        |  updatedAt: Instant,
        |  scan: marcel.entity.StoredFileRef,
        |  photo: Option[marcel.entity.StoredFileRef],
        |  fakeScan: StoredFileRef
        |) extends Entity[Receipt] derives MarcelCodec, MarcelEntity
        |""".stripMargin
    )
    val scalaTypes =
      AppWorkspace
        .inspectedJvmAt(workspace)
        .contract
        .entities
        .find(_.ref == "Receipt")
        .getOrElse(fail("Missing Receipt"))
        .fields
        .map(field => field.name -> field.scalaType)
        .toMap
    val references = new ShapeReferences:
      def targetRef(reference: ValueShape.Reference): String = fail("Unexpected reference")
      def enumeration(enumRef: ValueShape.EnumRef): ContractEnum = fail("Unexpected enum")
    val shapes = ShapeLookup(references, Map.empty)

    assertEquals(
      List("scan", "photo").map(scalaTypes),
      List("marcel.StoredFileRef", "Option[marcel.StoredFileRef]")
    )
    assert(
      ShapeConformance.isFieldConformant(
        Field("scan", "Scan", ValueShape.File),
        scalaTypes("scan"),
        shapes
      )
    )
    assert(
      ShapeConformance.isFieldConformant(
        Field("photo", "Photo", ValueShape.File, required = false),
        scalaTypes("photo"),
        shapes
      )
    )
    assertEquals(
      ShapeConformance.explainMismatch(ValueShape.File, scalaTypes("fakeScan"), shapes),
      Some("expected marcel.StoredFileRef, found StoredFileRef")
    )
