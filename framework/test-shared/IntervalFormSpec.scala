package marcel.test

import io.circe.Decoder
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import marcel.i18n.Locale
import munit.FunSuite
import IntervalTestSupport.built

class IntervalFormSpec extends FunSuite:

  final case class Booking(
      period: DateTimeInterval,
      stay: Option[DateInterval.Inclusive],
      season: Option[MonthInterval.Exclusive],
      hours: Option[TimeOfDayInterval]
  ) derives MarcelCodec

  private val period = built(
    DateTimeInterval.exclusive(
      Instant.parse("2026-06-18T17:00:00Z"),
      Instant.parse("2026-06-18T18:00:00Z")
    )
  )
  private val periodDrafts =
    Map("period.start" -> "2026-06-18T14:00", "period.end" -> "2026-06-18T15:00")
  private val stay =
    built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))

  private def parsed(values: (String, String)*): Either[List[ValidationError], Booking] =
    summon[FormSchema[Booking]].parse(periodDrafts ++ values, Locale.En)

  private def codes(values: (String, String)*): List[(String, String)] =
    parsed(values*).left.toOption.toList.flatten.collect {
      case ValidationError.Field(field, code, _) => field -> code.value
    }

  test("each kind shows a stored value and a default as the same drafts"):
    def drafts(fieldDef: FieldDef): (Map[String, String], Map[String, String]) =
      val field = SchemaFormField("when", fieldDef, Nil)
      (field.defaultDrafts(Locale.En), field.draftsOf(fieldDef.defaultValue.get, Locale.En))
    val months = (YearMonth.of(2026, 1), YearMonth.of(2026, 3))
    val days = (LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3))
    val hours = built(TimeOfDayInterval.exclusive(LocalTime.of(22, 0), LocalTime.of(2, 0)))
    List(
      FieldDef.DateTimeInterval(true, Some(period)) ->
        Map("when.start" -> "2026-06-18T14:00", "when.end" -> "2026-06-18T15:00"),
      FieldDef.DateInterval(true, IntervalEnd.Inclusive, Some(stay)) ->
        Map("when.start" -> "2026-11-01", "when.last" -> "2026-11-03"),
      FieldDef.DateInterval(
        true,
        IntervalEnd.Exclusive,
        Some(built(DateInterval.Exclusive.of.tupled(days)))
      ) -> Map("when.start" -> "2026-11-01", "when.end" -> "2026-11-03"),
      FieldDef.MonthInterval(
        true,
        IntervalEnd.Inclusive,
        Some(built(MonthInterval.Inclusive.of.tupled(months)))
      ) -> Map("when.start" -> "2026-01", "when.last" -> "2026-03"),
      FieldDef.MonthInterval(
        true,
        IntervalEnd.Exclusive,
        Some(built(MonthInterval.Exclusive.of.tupled(months)))
      ) -> Map("when.start" -> "2026-01", "when.end" -> "2026-03"),
      FieldDef.TimeOfDayInterval(true, Some(hours)) ->
        Map("when.start" -> "22:00", "when.end" -> "02:00")
    ).foreach((fieldDef, expected) => assertEquals(drafts(fieldDef), (expected, expected)))

  test("endpoints build each interval; an Inclusive field takes .last and an Exclusive one .end"):
    assertEquals(
      parsed(
        "stay.start" -> "2026-11-01",
        "stay.last" -> "2026-11-03",
        "season.start" -> "2026-01",
        "season.end" -> "2026-02",
        "hours.start" -> "22:00",
        "hours.end" -> "02:00"
      ),
      Right(
        Booking(
          period,
          Some(stay),
          Some(built(MonthInterval.Exclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 2)))),
          Some(built(TimeOfDayInterval.exclusive(LocalTime.of(22, 0), LocalTime.of(2, 0))))
        )
      )
    )
    assertEquals(
      codes("stay.start" -> "2026-11-01", "stay.end" -> "2026-11-04"),
      List("stay.end" -> "UNKNOWN_FIELD", "stay" -> "INVALID_INTERVAL")
    )
    assertEquals(
      codes("season.start" -> "2026-01", "season.last" -> "2026-01"),
      List("season.last" -> "UNKNOWN_FIELD", "season" -> "INVALID_INTERVAL")
    )

  test("both endpoints empty is a missing value: required fails once, optional is absent"):
    assertEquals(
      summon[FormSchema[Booking]]
        .parse(
          Map("period.start" -> " ", "period.end" -> "", "stay.start" -> "", "stay.last" -> ""),
          Locale.En
        )
        .left
        .map(_.map(error => error.code.value)),
      Left(List("REQUIRED_FIELD_MISSING"))
    )
    assertEquals(
      summon[FormSchema[Booking]].parse(Map.empty, Locale.En).left.map(_.map(_.code.value)),
      Left(List("REQUIRED_FIELD_MISSING"))
    )
    assertEquals(
      parsed("stay.start" -> "", "stay.last" -> ""),
      Right(Booking(period, None, None, None))
    )

  test("exactly one empty endpoint is one invalid-interval error"):
    assertEquals(codes("stay.start" -> "2026-11-01"), List("stay" -> "INVALID_INTERVAL"))
    assertEquals(codes("season.end" -> "2026-03"), List("season" -> "INVALID_INTERVAL"))
    assertEquals(
      codes("hours.start" -> "", "hours.end" -> "18:00"),
      List("hours" -> "INVALID_INTERVAL")
    )
    assertEquals(
      summon[FormSchema[Booking]]
        .parse(Map("period.end" -> "2026-06-18T15:00"), Locale.En)
        .left
        .map(_.map(_.code.value)),
      Left(List("INVALID_INTERVAL"))
    )

  test("an unreadable endpoint wins over a lone endpoint and over the order rule"):
    assertEquals(
      codes("stay.start" -> "2026-11-31", "stay.last" -> "2026-10-01"),
      List("stay" -> "INVALID_DATE")
    )
    assertEquals(
      codes("season.start" -> "2026-13", "season.end" -> ""),
      List("season" -> "INVALID_MONTH")
    )
    assertEquals(
      codes("hours.start" -> "25:00", "hours.end" -> "99:00"),
      List("hours" -> "INVALID_TIME")
    )
    assertEquals(
      summon[FormSchema[Booking]]
        .parse(
          Map("period.start" -> "2026-06-18T15:00", "period.end" -> "1781803800000"),
          Locale.En
        )
        .left
        .map(_.map(_.code.value)),
      Left(List("INVALID_DATE_TIME"))
    )

  test("an inverted or empty interval is one order error per field"):
    assertEquals(
      summon[FormSchema[Booking]]
        .parse(
          Map("period.start" -> "2026-06-18T15:00", "period.end" -> "2026-06-18T15:00"),
          Locale.En
        )
        .left
        .map(_.map(_.code.value)),
      Left(List("INTERVAL_END_NOT_AFTER_START"))
    )
    assertEquals(
      codes("stay.start" -> "2026-11-03", "stay.last" -> "2026-11-02"),
      List("stay" -> "DATE_INTERVAL_LAST_BEFORE_FIRST")
    )
    assertEquals(
      codes("season.start" -> "2026-03", "season.end" -> "2026-01"),
      List("season" -> "INTERVAL_END_NOT_AFTER_START")
    )
    assertEquals(
      codes("season.start" -> "2026-03", "season.end" -> "2026-03"),
      List("season" -> "INTERVAL_END_NOT_AFTER_START")
    )
    assertEquals(
      parsed(
        "stay.start" -> "2026-11-03",
        "stay.last" -> "2026-11-03",
        "season.start" -> "2026-03",
        "season.end" -> "2026-04"
      ).map(booking => (booking.stay.map(_.count), booking.season.map(_.count))),
      Right((Some(1L), Some(1L)))
    )
    assertEquals(
      codes("hours.start" -> "09:00", "hours.end" -> "09:00"),
      List("hours" -> "TIME_OF_DAY_INTERVAL_EMPTY")
    )

  test("setValue drafts the end each field's type names, and an absent value clears it"):
    val form = FormHandle[Booking](Locale.En)
      .setValue(_.period, period)
      .setValue(_.stay, Some(stay))
      .setValue(
        _.season,
        Some(built(MonthInterval.Exclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 4))))
      )
      .setValue(
        _.hours,
        Some(built(TimeOfDayInterval.exclusive(LocalTime.of(8, 0), LocalTime.of(18, 0))))
      )
    assertEquals(
      form.edits,
      periodDrafts ++ Map(
        "stay.start" -> "2026-11-01",
        "stay.last" -> "2026-11-03",
        "season.start" -> "2026-01",
        "season.end" -> "2026-04",
        "hours.start" -> "08:00",
        "hours.end" -> "18:00"
      )
    )
    assertEquals(form.parse.map(_.stay), Right(Some(stay)))
    val cleared = form.setDraft("stay.last", "2026-11-05").setValue(_.stay, None)
    assertEquals(
      cleared.edits.filter((key, _) => key.startsWith("stay")),
      Map("stay.start" -> "", "stay.last" -> "")
    )
    assertEquals(cleared.parse.map(_.stay), Right(None))
    val longer = form.setDraft("stay.last", "2026-11-05")
    assertEquals(longer.parse.map(_.stay.map(_.end)), Right(Some(LocalDate.of(2026, 11, 6))))

  test("an endpoint draft key edits its end and keeps feedback under the field"):
    val rejected = FormHandle[Booking](Locale.En)
      .setDraft("period.start", "2026-06-18T15:00")
      .setDraft("period.end", "2026-06-18T14:00")
      .validate
    assertEquals(
      rejected.errorsOf("period").map(_.code.value),
      List("INTERVAL_END_NOT_AFTER_START")
    )
    val edited = rejected.setDraft("period.end", "2026-06-18T16:00")
    assertEquals(edited.errorsOf("period"), Nil)
    assertEquals(edited.parse.map(_.period.duration.toMinutes), Right(60L))

  test("text-draft selectors reject interval fields at compile time"):
    val form = FormHandle[Booking](Locale.En)
    val setDraftErrors = compileErrors("form.setDraft(_.stay, \"2026-11-01\")")
    assert(setDraftErrors.contains("one draft per end"), setDraftErrors)
    val valueOfErrors = compileErrors("form.valueOf(_.period)")
    assert(valueOfErrors.contains("one draft per end"), valueOfErrors)
    assertEquals(form.valueOf("period.start"), "")

  test("a plain value under an interval field's name is an unknown draft"):
    assertEquals(codes("stay" -> "2026-11-01"), List("stay" -> "UNKNOWN_FIELD"))
    assertEquals(codes("hours.last" -> "18:00"), List("hours.last" -> "UNKNOWN_FIELD"))

  test("an entity interval default is seeded as endpoint drafts"):
    val derived = FormSchema.fromProduct[Booking]
    given FormSchema[Booking] = new FormSchema.Impl[Booking](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields
            .updated("period", FieldDef.DateTimeInterval(required = true, default = Some(period)))
            .updated(
              "stay",
              FieldDef.DateInterval(required = false, IntervalEnd.Inclusive, default = Some(stay))
            )
        )
      ),
      summon[Decoder[Booking]],
      MarcelValidator.none[Booking]
    )
    val form = FormHandle[Booking](Locale.En)
    assertEquals(
      form.defaultDrafts,
      periodDrafts ++ Map("stay.start" -> "2026-11-01", "stay.last" -> "2026-11-03")
    )
    assertEquals(form.parse, Right(Booking(period, Some(stay), None, None)))
    assertEquals(form.setValue(_.stay, None).parse.map(_.stay), Right(None))
