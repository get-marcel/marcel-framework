package marcel.cli.inspection

import java.nio.file.Files
import scala.concurrent.duration.*
import cats.data.NonEmptyList
import marcel.cli.contract.model.*
import marcel.cli.drift.{ShapeConformance, ShapeLookup}
import marcel.cli.inspection.inventory.ActualResultType
import marcel.cli.scaffold.FrameworkJars
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

class HexColorInspectionSpec extends FunSuite:
  override val munitTimeout = 5.minutes
  test("compiled application fields retain nominal required and optional HexColor identities"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-hex-color-inspection"))
    FrameworkJars.renderDevProject(workspace.root)
    val shared = workspace.resolve("shared")
    val _ = Files.createDirectories(shared)
    val _ = Files.writeString(
      shared.resolve("ColorPreset.scala"),
      """package app
        |import marcel.codec.*
        |import marcel.core.*
        |import marcel.entity.*
        |import marcel.values.*
        |import java.time.Instant
        |final case class ColorPreset(
        |  id: RefTo[ColorPreset],
        |  createdAt: Instant,
        |  updatedAt: Instant,
        |  color: HexColor,
        |  accent: Option[HexColor]
        |) extends Entity[ColorPreset] derives MarcelCodec, MarcelEntity
        |""".stripMargin
    )
    val snapshot = AppWorkspace.inspectedJvmAt(workspace).contract
    val colors =
      snapshot.entities.find(_.ref == "ColorPreset").getOrElse(fail("Missing ColorPreset"))
    assertEquals(
      colors.fields
        .filter(field => Set("color", "accent")(field.name))
        .map(field => field.name -> field.scalaType),
      List("color" -> "marcel.HexColor", "accent" -> "Option[marcel.HexColor]")
    )

  test("a compiled app enum named HexColor cannot satisfy the framework color format"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-color-lookalike"))
    FrameworkJars.renderDevProject(workspace.root)
    AppWorkspace.write(
      workspace,
      "shared/ColorPreset.scala",
      """package app
        |import marcel.codec.*
        |import marcel.core.*
        |import marcel.entity.*
        |import java.time.Instant
        |enum HexColor derives MarcelCodec:
        |  case Red, Blue
        |final case class ColorPreset(
        |  id: RefTo[ColorPreset],
        |  createdAt: Instant,
        |  updatedAt: Instant,
        |  color: HexColor,
        |  actual: marcel.values.HexColor,
        |  accent: Option[marcel.values.HexColor]
        |) extends Entity[ColorPreset] derives MarcelCodec, MarcelEntity
        |""".stripMargin
    )
    val snapshot = AppWorkspace.inspectedJvmAt(workspace).contract
    val fields =
      snapshot.entities.find(_.ref == "ColorPreset").getOrElse(fail("Missing preset")).fields
    val palette = ContractEnum(
      "palette",
      "Palette",
      "HexColor",
      "Named choices",
      NonEmptyList.of(
        EnumValue("red", "Red", "Red", "Red"),
        EnumValue("blue", "Blue", "Blue", "Blue")
      )
    )
    val references = new ShapeReferences:
      def targetRef(reference: ValueShape.Reference): String = fail("Unexpected reference")
      def enumeration(enumRef: ValueShape.EnumRef): ContractEnum = palette
    val shapes = ShapeLookup(references, Map.empty)
    val color = ValueShape.Text(format = TextFormatKind.HexColor)
    val lookalike = fields.find(_.name == "color").getOrElse(fail("Missing color")).scalaType
    assert(!ShapeConformance.isConformant(color, lookalike, shapes), lookalike)
    assert(ShapeConformance.isConformant(ValueShape.EnumRef("palette"), lookalike, shapes))
    assertEquals(
      fields
        .filter(field => Set("actual", "accent")(field.name))
        .map(field => field.name -> field.scalaType),
      List("actual" -> "marcel.HexColor", "accent" -> "Option[marcel.HexColor]")
    )
    val actual = fields.find(_.name == "actual").getOrElse(fail("Missing actual")).scalaType
    assert(ShapeConformance.isConformant(color, actual, shapes))

  test("a compiled query's HexColor result reads in both the contract and the source spelling"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-hex-color-query"))
    FrameworkJars.renderDevProject(workspace.root)
    AppWorkspace.write(
      workspace,
      "shared/Palette.scala",
      """package app
        |import marcel.codec.*
        |import marcel.policy.*
        |import marcel.read.*
        |import marcel.values.*
        |case class Schema()
        |case class ListColorsQuery() derives MarcelCodec
        |object ListColorsQuery extends QuerySpec[Schema, Any, ListColorsQuery, Unit, List[HexColor]]:
        |  def access = AccessRule.public[Schema, ListColorsQuery]
        |""".stripMargin
    )
    val snapshot = AppWorkspace.inspectedJvmAt(workspace).contract
    assertEquals(
      snapshot.operations.find(_.ref == "ListColorsQuery").flatMap(_.resultType),
      Some(ActualResultType("List[marcel.HexColor]", "List[marcel.values.HexColor]"))
    )
