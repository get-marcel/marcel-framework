package marcel.cli.inspection

import io.circe.Json
import java.io.File
import java.nio.file.Files
import marcel.cli.contract.model.*
import marcel.cli.drift.{ShapeConformance, ShapeLookup}
import marcel.cli.scaffold.FrameworkJars
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class YearWeekInspectionSpec extends FunSuite:
  override val munitTimeout = 3.minutes

  test("compiled framework weeks retain their identity and an app lookalike cannot satisfy week"):
    val workspace = Files.createTempDirectory("marcel-year-week-inspection")
    try
      val framework = FrameworkJars.jvmJar
      val dependencies = sys
        .env("MARCEL_FRAMEWORK_CLASSPATH")
        .split(File.pathSeparator)
        .filter(_.endsWith(".jar"))
        .toList
      val jars = (framework.toString :: dependencies).distinct
      val project = "//> using scala 3.9.0\n//> using jvm 25\n" +
        jars.map(path => s"//> using jar ${Json.fromString(path).noSpaces}\n").mkString
      val _ = Files.writeString(workspace.resolve("project.scala"), project)
      val shared = Files.createDirectory(workspace.resolve("shared"))
      val _ = Files.writeString(
        shared.resolve("WeekPreset.scala"),
        """package app
          |import marcel.codec.*
          |import marcel.core.*
          |import marcel.entity.*
          |import java.time.Instant
          |enum YearWeek derives EnumCodec:
          |  case First, Second
          |final case class WeekPreset(
          |  id: RefTo[WeekPreset], createdAt: Instant, updatedAt: Instant,
          |  lookalike: YearWeek, actual: marcel.values.YearWeek, optional: Option[marcel.values.YearWeek]
          |) extends Entity[WeekPreset] derives MarcelCodec, MarcelEntity
          |""".stripMargin
      )
      val inspected = AppInspection
        .inspectJvm(WorkspaceLayout(workspace))
        .fold(failure => fail(failure.toString), identity)
      val fields = inspected.contract.entities
        .find(_.ref == "WeekPreset")
        .getOrElse(fail("Missing WeekPreset"))
        .fields
        .map(field => field.name -> field.scalaType)
        .toMap
      assertEquals(fields("lookalike"), "YearWeek")
      assertEquals(fields("actual"), "marcel.YearWeek")
      assertEquals(fields("optional"), "Option[marcel.YearWeek]")
      val references = new ShapeReferences:
        def targetRef(reference: ValueShape.Reference): String = fail("Unexpected reference")
        def enumeration(reference: ValueShape.EnumRef): ContractEnum = fail("Unexpected enum")
      val shapes = ShapeLookup(references, Map.empty)
      assert(!ShapeConformance.isConformant(ValueShape.Week, fields("lookalike"), shapes))
      assert(ShapeConformance.isConformant(ValueShape.Week, fields("actual"), shapes))
      assert(
        ShapeConformance.isFieldConformant(
          Field("optional", "Optional", ValueShape.Week, required = false),
          fields("optional"),
          shapes
        )
      )
    finally
      val stream = Files.walk(workspace)
      val paths =
        try stream.iterator().asScala.toList.sortBy(_.getNameCount).reverse
        finally stream.close()
      paths.foreach(path =>
        val _ = Files.deleteIfExists(path)
      )
