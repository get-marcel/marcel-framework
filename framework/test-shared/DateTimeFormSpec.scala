package marcel.test

import io.circe.{Decoder, Json}
import java.time.Instant
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.i18n.Locale
import munit.FunSuite

class DateTimeFormSpec extends FunSuite:
  final case class Slot(startsAt: Instant, endsAt: Option[Instant]) derives MarcelCodec

  private val afternoon = Instant.parse("2026-06-18T17:30:00Z")

  private def parsed(values: (String, String)*): Either[List[ValidationError], Slot] =
    summon[FormSchema[Slot]].parse(values.toMap, Locale.En)

  private def codes(result: Either[List[ValidationError], Slot]): List[(String, String)] =
    result.left.toOption.toList.flatten.collect { case ValidationError.Field(field, code, _) =>
      field -> code.value
    }

  test("a local date and time is read in the app zone"):
    assertEquals(FormSchema[Slot].field("startsAt").map(_.inputKind), Some(FormInputKind.DateTime))
    assertEquals(
      parsed("startsAt" -> "2026-06-18T14:30", "endsAt" -> "2026-06-18T22:30:15.250"),
      Right(Slot(afternoon, Some(Instant.parse("2026-06-19T01:30:15.250Z"))))
    )

  test("epoch numbers, impossible days, sub-millisecond and out-of-range text are invalid"):
    List(
      "1781803800000",
      "2026-02-30T10:00",
      "18/06/2026 14:30",
      "2026-06-18T14:30:15.2501",
      "2300-01-01T10:00",
      "+999999999-12-31T23:59"
    ).foreach { raw =>
      assertEquals(codes(parsed("startsAt" -> raw)), List("startsAt" -> "INVALID_DATE_TIME"))
    }

  test("an empty required date-time is missing and an empty optional one is absent"):
    assertEquals(codes(parsed("startsAt" -> " ")), List("startsAt" -> "REQUIRED_FIELD_MISSING"))
    assertEquals(
      parsed("startsAt" -> "2026-06-18T14:30", "endsAt" -> ""),
      Right(Slot(afternoon, None))
    )

  test("setValue shows an instant as app-zone local text that parses back"):
    val precise = Instant.parse("2026-06-19T01:30:15.250Z")
    val form = FormHandle[Slot](Locale.PtBr)
      .setValue(_.startsAt, afternoon)
      .setValue(_.endsAt, Some(precise))
    assertEquals(
      form.edits,
      Map("startsAt" -> "2026-06-18T14:30", "endsAt" -> "2026-06-18T22:30:15.250")
    )
    assertEquals(form.parse, Right(Slot(afternoon, Some(precise))))

  test("native bad input is an invalid date-time even though its wire value is empty"):
    val form = FormHandle[Slot](Locale.En)
      .setValue(_.startsAt, afternoon)
      .setNativeDraft(DraftKey.Whole("endsAt"), "", hasBadInput = true)
    assertEquals(
      form.parse.left.map(_.map(_.code.value)),
      Left(List("INVALID_DATE_TIME"))
    )

  test("date-time validation keeps invalid drafts the browser observes as empty"):
    val raw = DateTimeDraft.fromRaw("2026-02-30T14:30").onValidation(DateTimeDraft.empty)
    assertEquals(raw, DateTimeDraft.Raw("2026-02-30T14:30"))
    assertEquals(raw.parse(), Left(DateTimeDraftError.Invalid))
    assertEquals(
      DateTimeDraft.NativeBadInput.onValidation(DateTimeDraft.empty),
      DateTimeDraft.NativeBadInput
    )

  test("date-time validation keeps the current spelling of an equal instant or absence"):
    val spaced = DateTimeDraft
      .fromRaw(" 2026-06-18T14:30 ")
      .onValidation(DateTimeDraft.fromNative("2026-06-18T14:30", hasBadInput = false))
    assertEquals(spaced, DateTimeDraft.Raw(" 2026-06-18T14:30 "))
    assertEquals(spaced.parse(), Right(Some(afternoon)))
    val precise = DateTimeDraft
      .fromRaw("2026-06-18T14:30:00.000")
      .onValidation(DateTimeDraft.fromNative("2026-06-18T14:30", hasBadInput = false))
    assertEquals(precise, DateTimeDraft.Raw("2026-06-18T14:30:00.000"))
    assertEquals(
      DateTimeDraft.fromRaw(" ").onValidation(DateTimeDraft.empty),
      DateTimeDraft.Raw(" ")
    )

  test("date-time validation adopts a changed instant, a clear, bad input and other invalid text"):
    val set = DateTimeDraft.fromValue(Some(afternoon))
    val later = set.onValidation(DateTimeDraft.fromRaw("2026-06-18T15:30"))
    assertEquals(later, DateTimeDraft.Raw("2026-06-18T15:30"))
    assertEquals(later.parse(), Right(Some(afternoon.plusSeconds(3600))))
    assertEquals(set.onValidation(DateTimeDraft.empty), DateTimeDraft.Raw(""))
    assertEquals(set.onValidation(DateTimeDraft.NativeBadInput), DateTimeDraft.NativeBadInput)
    val invalid = DateTimeDraft.fromRaw("2026-02-30T14:30")
    assertEquals(
      invalid.onValidation(DateTimeDraft.fromRaw("2026-02-31T14:30")),
      DateTimeDraft.Raw("2026-02-31T14:30")
    )
    assertEquals(
      invalid.onValidation(DateTimeDraft.fromRaw("2026-02-28T14:30")),
      DateTimeDraft.Raw("2026-02-28T14:30")
    )

  test("an entity date-time default is shown as local text and submits unchanged"):
    val derived = FormSchema.fromProduct[Slot]
    given FormSchema[Slot] = new FormSchema.Impl[Slot](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields.updated(
            "startsAt",
            FieldDef.DateTime(required = true, default = Some(afternoon.toEpochMilli))
          )
        )
      ),
      summon[Decoder[Slot]],
      MarcelValidator.none[Slot]
    )
    val form = FormHandle[Slot](Locale.En)
    assertEquals(form.dateTimeDraftOf("startsAt"), DateTimeDraft.fromRaw("2026-06-18T14:30"))
    assertEquals(form.parse, Right(Slot(afternoon, None)))
    assertEquals(
      FormSchema[Slot].field("startsAt").map(_.coerce("2026-06-18T14:30", Locale.En)),
      Some(Right(Json.fromLong(afternoon.toEpochMilli)))
    )

  test("date-time field validation retains record feedback until submit recomputes it"):
    val startError = ValidationError.Field("startsAt", ValidationCode.InvalidDateTime)
    given MarcelValidator[Slot] with
      def validate(value: Slot): List[ValidationError] =
        if value.endsAt.exists(end => !end.isAfter(value.startsAt)) then List(startError) else Nil
    val rejected = FormHandle[Slot](Locale.En)
      .setValue(_.startsAt, afternoon)
      .setValue(_.endsAt, Some(afternoon.minusSeconds(3600)))
      .validate
    assertEquals(rejected.errorsOf("startsAt"), List(startError))
    val corrected = rejected.setValue(_.endsAt, Some(afternoon.plusSeconds(3600)))
    assertEquals(corrected.validateField("startsAt").errorsOf("startsAt"), List(startError))
    assertEquals(corrected.validate.errorsOf("startsAt"), Nil)
