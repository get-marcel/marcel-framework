package marcel.cli.inspection

import java.nio.file.Files
import scala.concurrent.duration.*
import marcel.values.IntervalEnd
import marcel.cli.contract.model.*
import marcel.cli.drift.{ShapeConformance, ShapeLookup}
import marcel.cli.scaffold.FrameworkJars
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

class IntervalInspectionSpec extends FunSuite:
  override val munitTimeout = 5.minutes

  test("compiled interval and duration types satisfy only their own contract shape"):
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-interval-lookalike"))
    FrameworkJars.renderDevProject(workspace.root)
    AppWorkspace.write(
      workspace,
      "shared/Booking.scala",
      """package app
        |import marcel.codec.*
        |import marcel.core.*
        |import marcel.entity.*
        |import java.time.{Instant, LocalDate, LocalTime, YearMonth}
        |final case class DateTimeInterval(start: Instant, end: Instant) derives MarcelCodec
        |final case class DateInterval(start: LocalDate, end: LocalDate) derives MarcelCodec
        |final case class MonthInterval(start: YearMonth, end: YearMonth) derives MarcelCodec
        |final case class TimeOfDayInterval(start: LocalTime, end: LocalTime) derives MarcelCodec
        |final case class Booking(
        |  id: RefTo[Booking],
        |  createdAt: Instant,
        |  updatedAt: Instant,
        |  fakeSession: DateTimeInterval,
        |  fakeStay: DateInterval,
        |  fakeSeason: MonthInterval,
        |  fakeHours: TimeOfDayInterval,
        |  session: marcel.values.DateTimeInterval,
        |  stay: marcel.values.DateInterval.Inclusive,
        |  season: marcel.values.MonthInterval.Exclusive,
        |  hours: Option[marcel.values.TimeOfDayInterval],
        |  length: marcel.values.PositiveDuration,
        |  pause: marcel.values.NonNegativeDuration
        |) extends Entity[Booking] derives MarcelCodec, MarcelEntity
        |""".stripMargin
    )
    val snapshot = AppWorkspace.inspectedJvmAt(workspace).contract
    val scalaTypes =
      snapshot.entities
        .find(_.ref == "Booking")
        .getOrElse(fail("Missing Booking"))
        .fields
        .map(field => field.name -> field.scalaType)
        .toMap
    val references = new ShapeReferences:
      def targetRef(reference: ValueShape.Reference): String = fail("Unexpected reference")
      def enumeration(enumRef: ValueShape.EnumRef): ContractEnum = fail("Unexpected enum")
    val shapes = ShapeLookup(references, Map.empty)
    val kinds = List(
      ("fakeSession", "session", ValueShape.DateTimeInterval),
      ("fakeStay", "stay", ValueShape.DateInterval(IntervalEnd.Inclusive)),
      ("fakeSeason", "season", ValueShape.MonthInterval(IntervalEnd.Exclusive)),
      ("fakeHours", "hours", ValueShape.TimeOfDayInterval)
    )
    kinds.foreach { (lookalike, actual, shape) =>
      val lookalikeType = scalaTypes(lookalike)
      assert(!ShapeConformance.isConformant(shape, lookalikeType, shapes), lookalikeType)
      val field = Field(actual, actual, shape, required = actual != "hours")
      assert(ShapeConformance.isFieldConformant(field, scalaTypes(actual), shapes), actual)
    }
    assertEquals(
      List("session", "stay", "season", "hours", "length").map(scalaTypes),
      List(
        "marcel.DateTimeInterval",
        "marcel.DateInterval.Inclusive",
        "marcel.MonthInterval.Exclusive",
        "Option[marcel.TimeOfDayInterval]",
        "marcel.PositiveDuration"
      )
    )
    assertEquals(
      ShapeConformance.explainMismatch(
        ValueShape.DateInterval(IntervalEnd.Exclusive),
        scalaTypes("stay"),
        shapes
      ),
      Some("expected marcel.DateInterval.Exclusive, found marcel.DateInterval.Inclusive")
    )
    assert(
      !ShapeConformance.isConformant(
        ValueShape.MonthInterval(IntervalEnd.Inclusive),
        scalaTypes("season"),
        shapes
      )
    )
    val positive = ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Range(Some(1), None))
    assert(ShapeConformance.isConformant(positive, scalaTypes("length"), shapes))
    assert(!ShapeConformance.isConformant(positive, "Long", shapes))
    val unbounded = ValueShape.Duration(TimeUnit.Hours)
    assert(ShapeConformance.isConformant(unbounded, scalaTypes("pause"), shapes))
    assert(!ShapeConformance.isConformant(unbounded, scalaTypes("length"), shapes))
