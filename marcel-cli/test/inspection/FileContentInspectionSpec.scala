package marcel.cli.inspection

import java.nio.file.Files
import scala.concurrent.duration.*
import marcel.cli.contract.model.*
import marcel.cli.drift.{ShapeConformance, ShapeLookup}
import marcel.cli.scaffold.FrameworkJars
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

class FileContentInspectionSpec extends FunSuite:
  override val munitTimeout = 5.minutes

  test("a compiled FileContent argument satisfies file-content and an app namesake does not"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-file-content"))
    FrameworkJars.renderDevProject(workspace.root)
    AppWorkspace.write(
      workspace,
      "shared/AttachScan.scala",
      """package app
        |import marcel.codec.*
        |final case class FileContent(key: String) derives MarcelCodec
        |final case class AttachScan(
        |  scan: marcel.forms.FileContent,
        |  photo: Option[marcel.forms.FileContent],
        |  fakeScan: FileContent
        |) derives MarcelCodec
        |""".stripMargin
    )
    val scalaTypes =
      AppWorkspace
        .inspectedJvmAt(workspace)
        .contract
        .products
        .find(_.ref == "AttachScan")
        .getOrElse(fail("Missing AttachScan"))
        .fields
        .map(field => field.name -> field.scalaType)
        .toMap
    val references = new ShapeReferences:
      def targetRef(reference: ValueShape.Reference): String = fail("Unexpected reference")
      def enumeration(enumRef: ValueShape.EnumRef): ContractEnum = fail("Unexpected enum")
    val shapes = ShapeLookup(references, Map.empty)
    def isConformant(name: String, required: Boolean): Boolean =
      ShapeConformance.isFieldConformant(
        Field(name, name, ValueShape.FileContent, required = required),
        scalaTypes(name),
        shapes
      )

    assert(isConformant("scan", required = true), scalaTypes)
    assert(isConformant("photo", required = false), scalaTypes)
    assertEquals(
      ShapeConformance.explainMismatch(ValueShape.FileContent, scalaTypes("fakeScan"), shapes),
      Some("expected marcel.FileContent, found FileContent")
    )
    assert(!ShapeConformance.isConformant(ValueShape.File, scalaTypes("scan"), shapes))
