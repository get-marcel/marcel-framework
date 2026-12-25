package marcel.test

import io.circe.Json
import io.circe.syntax.*
import java.time.Instant
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import marcel.i18n.Locale
import munit.FunSuite
import scala.concurrent.duration.{DurationInt, DurationLong}

class DurationPrimitivesSpec extends FunSuite:

  final case class Service(
      id: RefTo[Service],
      createdAt: Instant,
      updatedAt: Instant,
      duration: PositiveDuration,
      pause: Option[NonNegativeDuration]
  ) extends Entity[Service] derives MarcelCodec, MarcelEntity

  final case class ScheduleArgs(length: PositiveDuration, pause: NonNegativeDuration)
      derives MarcelCodec

  private val maximumMillis = 9_223_372_036_854L

  private def positive(
      built: Either[DomainPrimitiveFailure, PositiveDuration]
  ): PositiveDuration =
    built.fold(error => fail(error.code), identity)

  private def nonNegative(
      built: Either[DomainPrimitiveFailure, NonNegativeDuration]
  ): NonNegativeDuration =
    built.fold(error => fail(error.code), identity)

  test(
    "PositiveDuration builds from each unit, from one millisecond to what a FiniteDuration holds"
  ):
    assertEquals(PositiveDuration.ofMillis(1).map(_.value), Right(1.milli))
    assertEquals(PositiveDuration.ofMinutes(90).map(_.value), Right(90.minutes))
    assertEquals(PositiveDuration.ofHours(2).map(_.millis), Right(7_200_000L))
    assertEquals(PositiveDuration.ofDays(7).map(_.value), Right(7.days))
    assertEquals(PositiveDuration.from(1500.micros).map(_.millis), Right(1L))
    assertEquals(PositiveDuration.ofMillis(maximumMillis).map(_.millis), Right(maximumMillis))
    assertEquals(PositiveDuration.ofMillis(0), Left(DomainPrimitiveFailure.MustBePositive))
    assertEquals(PositiveDuration.ofMinutes(-30), Left(DomainPrimitiveFailure.MustBePositive))
    assertEquals(PositiveDuration.from(999.micros), Left(DomainPrimitiveFailure.MustBePositive))
    assertEquals(
      PositiveDuration.ofMillis(maximumMillis + 1),
      Left(DomainPrimitiveFailure.MustBeBetween)
    )
    assertEquals(PositiveDuration.ofDays(Long.MaxValue), Left(DomainPrimitiveFailure.MustBeBetween))

  test("NonNegativeDuration keeps zero and refuses negatives and overflow"):
    assertEquals(NonNegativeDuration.ofMillis(0).map(_.value), Right(0.millis))
    assertEquals(NonNegativeDuration.ofMinutes(15).map(_.millis), Right(900_000L))
    assertEquals(NonNegativeDuration.ofHours(1).map(_.value), Right(1.hour))
    assertEquals(NonNegativeDuration.ofDays(0).map(_.millis), Right(0L))
    List((-1L).minutes, (-1L).micros, (-1L).nanos).foreach(negative =>
      assertEquals(
        NonNegativeDuration.from(negative),
        Left(DomainPrimitiveFailure.MustBeNonNegative),
        negative.toString
      )
    )
    assertEquals(NonNegativeDuration.from(999.micros).map(_.millis), Right(0L))
    assertEquals(
      NonNegativeDuration.ofHours(Long.MaxValue / 1000),
      Left(DomainPrimitiveFailure.MustBeBetween)
    )

  test("the wire is an integer count of milliseconds"):
    assertEquals(positive(PositiveDuration.ofMinutes(90)).asJson, Json.fromLong(5_400_000L))
    assertEquals(nonNegative(NonNegativeDuration.ofMillis(0)).asJson, Json.fromLong(0L))
    assertEquals(Json.fromLong(45).as[PositiveDuration].map(_.millis), Right(45L))
    assertEquals(Json.fromLong(0).as[NonNegativeDuration].map(_.millis), Right(0L))
    assertEquals(
      Json.fromLong(0).as[PositiveDuration].left.map(_.message),
      Left("MUST_BE_POSITIVE")
    )
    assertEquals(
      Json.fromLong(-1).as[NonNegativeDuration].left.map(_.message),
      Left("MUST_BE_NON_NEGATIVE")
    )
    assert(Json.fromDoubleOrNull(1.5).as[PositiveDuration].isLeft)

  test("durations order by length"):
    val lengths = List(90L, 5L, 30L).map(minutes => positive(PositiveDuration.ofMinutes(minutes)))
    assertEquals(lengths.sorted.map(_.value), List(5.minutes, 30.minutes, 90.minutes))
    val pauses = List(2L, 0L).map(hours => nonNegative(NonNegativeDuration.ofHours(hours)))
    assertEquals(pauses.max.value, 2.hours)

  test("an entity field is a duration with its sign constraint"):
    val service = MarcelEntity.of[Service]
    assertEquals(service.fields("duration"), FieldDef.Duration(required = true))
    assertEquals(service.fields("pause"), FieldDef.Duration(required = false))
    assertEquals(service.fieldConstraints("duration"), List(FieldConstraint.Positive))
    assertEquals(service.fieldConstraints("pause"), List(FieldConstraint.NonNegative))

  test("a command argument is a duration input that reads the unit it was typed in"):
    val form = FormSchema[ScheduleArgs]
    assertEquals(form.field("length").map(_.inputKind), Some(FormInputKind.Duration))
    assertEquals(
      summon[FormSchema[ScheduleArgs]]
        .parse(Map("length" -> "1,5 hours", "pause" -> "0 minutes"), Locale.PtBr),
      Right(
        ScheduleArgs(
          positive(PositiveDuration.ofMinutes(90)),
          nonNegative(NonNegativeDuration.ofMillis(0))
        )
      )
    )
    assertEquals(
      summon[FormSchema[ScheduleArgs]]
        .parse(Map("length" -> "0 days", "pause" -> "abc minutes"), Locale.En)
        .left
        .map(_.map(_.code.value)),
      Left(List("MUST_BE_POSITIVE", "INVALID_DURATION"))
    )

  test("a typed value drafts in the largest unit that holds it whole"):
    val draft = FormField
      .fromPrimitive[PositiveDuration]
      .draft(
        positive(PositiveDuration.ofHours(3)),
        Locale.PtBr
      )
    assertEquals(draft, FieldDraft.Text("3 hours"))
