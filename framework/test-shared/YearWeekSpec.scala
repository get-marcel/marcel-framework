package marcel.test

import io.circe.{Decoder, Encoder, Json}
import java.time.Instant
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.write.*
import marcel.i18n.Locale
import munit.FunSuite

class YearWeekSpec extends FunSuite:
  final case class Weeks(requiredWeek: YearWeek, optionalWeek: Option[YearWeek]) derives MarcelCodec
  @uniqueKeys("week")
  final case class Scheduled(
      id: RefTo[Scheduled],
      createdAt: Instant,
      updatedAt: Instant,
      week: YearWeek
  ) extends Entity[Scheduled] derives MarcelCodec, MarcelEntity

  private val scheduledDefinition = MarcelEntity.of[Scheduled]
  private val scheduledDefinitions: Map[EntityName, EntityDef[?]] =
    Map(scheduledDefinition.name -> scheduledDefinition)

  private def createdWeek(ref: String, raw: String): Event =
    Event.EntityCreated(
      EventEnvelope(EventId(ref), Instant.EPOCH, TxnId("week-uniqueness"), None),
      scheduledDefinition.name,
      Ref(ref),
      Map("week" -> Json.fromString(raw)),
      Version(1)
    )

  private def assertWeekConflict(result: Either[OperationError, Unit]): Unit =
    result match
      case Left(OperationError.Conflict(field, code, _, _)) =>
        assertEquals(field, Some("week"))
        assertEquals(code, "UNIQUENESS_VIOLATION")
      case other => fail(s"expected a uniqueness conflict on week, got $other")

  test("ISO parsing distinguishes valid 53-week years and week-based year boundaries"):
    val first = YearWeek.unsafe("2020-W01")
    assertEquals(first.weekBasedYear, 2020)
    assertEquals(first.week, 1)
    assertEquals(first.toString, "2020-W01")
    assertEquals(YearWeek.parse("2015-W53").map(_.toString), Right("2015-W53"))
    assertEquals(YearWeek.parse("2020-W53").map(_.toString), Right("2020-W53"))
    for raw <- List(
        "2014-W53",
        "2021-W53",
        "2026-W00",
        "2026-W54",
        "2026-W1",
        "2026-01",
        "",
        " 2026-W01",
        "+10000-W01"
      )
    do assertEquals(YearWeek.parse(raw), Left(YearWeekError.Invalid), raw)
    assertEquals(YearWeek.parse(null), Left(YearWeekError.Invalid))
    assertEquals(
      intercept[IllegalArgumentException](YearWeek.unsafe("2021-W53")).getMessage,
      "INVALID_WEEK"
    )

  test("native year range includes extended years without hiding unrepresentable weeks"):
    for raw <- List("0001-W01", "9999-W52", "10000-W01", "275760-W37") do
      assertEquals(YearWeek.parse(raw).map(_.toString), Right(raw))
    for raw <- List("0000-W01", "275760-W38", "999999999-W52") do
      assertEquals(YearWeek.parse(raw), Left(YearWeekError.Invalid))

  test("value equality, hashing and chronology use the week-based year and week"):
    val same = List(YearWeek.unsafe("2020-W53"), YearWeek.unsafe("2020-W53"))
    assertEquals(same.distinct.size, 1)
    assertEquals(same.map(_.hashCode()).distinct.size, 1)
    assert(!same.head.equals("2020-W53"))
    assertEquals(
      List("10000-W01", "9999-W52", "0001-W01").map(YearWeek.unsafe).sorted.map(_.toString),
      List("0001-W01", "9999-W52", "10000-W01")
    )

  test("string codecs preserve the previous native command values and optional absence"):
    val raw = Json.obj(
      "requiredWeek" -> Json.fromString("2026-W45"),
      "optionalWeek" -> Json.fromString("2026-W46")
    )
    val decoded = summon[Decoder[Weeks]].decodeJson(raw)
    assertEquals(decoded.map(summon[Encoder[Weeks]].apply), Right(raw))
    val absent = raw.mapObject(_.add("optionalWeek", Json.Null))
    assertEquals(summon[Decoder[Weeks]].decodeJson(absent).map(_.optionalWeek), Right(None))
    assertEquals(
      summon[Decoder[YearWeek]].decodeJson(Json.fromString("2021-W53")).left.map(_.message),
      Left("INVALID_WEEK")
    )

  test("week drafts distinguish absence, invalid native editing and strict typed values"):
    assertEquals(WeekDraft.empty.raw, "")
    assertEquals(WeekDraft.empty.hasBadInput, false)
    assertEquals(WeekDraft.empty.parse(), Right(None))
    assertEquals(WeekDraft.NativeBadInput.raw, "")
    assertEquals(WeekDraft.NativeBadInput.hasBadInput, true)
    assertEquals(WeekDraft.NativeBadInput.parse(), Left(YearWeekError.Invalid))
    assertEquals(WeekDraft.Raw("2021-W53").parse(), Left(YearWeekError.Invalid))
    val value = YearWeek.unsafe("2020-W53")
    assertEquals(WeekDraft.fromValue(Some(value)).parse(), Right(Some(value)))
    assertEquals(WeekDraft.fromValue(None), WeekDraft.empty)
    assertEquals(WeekDraft.Raw(" 2020-W53 ").parse(), Right(Some(value)))
    assertEquals(YearWeekError.Invalid.code, "INVALID_WEEK")
    assertEquals(
      YearWeekError.Invalid.atField("week"),
      ValidationError.Field("week", ValidationCode.InvalidWeek)
    )

  test("week validation keeps invalid drafts observed as empty and the spelling of equal weeks"):
    assertEquals(WeekDraft.Raw("2021-W53").onValidation(WeekDraft.empty), WeekDraft.Raw("2021-W53"))
    assertEquals(WeekDraft.NativeBadInput.onValidation(WeekDraft.empty), WeekDraft.NativeBadInput)
    assertEquals(
      WeekDraft.Raw(" 2020-W53 ").onValidation(WeekDraft.Raw("2020-W53")),
      WeekDraft.Raw(" 2020-W53 ")
    )
    assertEquals(WeekDraft.Raw(" ").onValidation(WeekDraft.empty), WeekDraft.Raw(" "))

  test("week validation adopts a changed week, a clear, native bad input and other invalid text"):
    val week = WeekDraft.fromValue(Some(YearWeek.unsafe("2020-W53")))
    assertEquals(week.onValidation(WeekDraft.Raw("2021-W01")), WeekDraft.Raw("2021-W01"))
    assertEquals(week.onValidation(WeekDraft.empty), WeekDraft.Raw(""))
    assertEquals(week.onValidation(WeekDraft.NativeBadInput), WeekDraft.NativeBadInput)
    val invalid = WeekDraft.Raw("2021-W53")
    assertEquals(invalid.onValidation(WeekDraft.Raw("2021-W54")), WeekDraft.Raw("2021-W54"))
    assertEquals(invalid.onValidation(WeekDraft.Raw("2021-W52")), WeekDraft.Raw("2021-W52"))

  test("form coercion keeps required empty, optional empty and invalid week failures distinct"):
    val schema = summon[FormSchema[Weeks]]
    assertEquals(schema.form.field("requiredWeek").map(_.inputKind), Some(FormInputKind.Week))
    val valid = FormHandle[Weeks](Locale.En).setValue(_.requiredWeek, YearWeek.unsafe("2020-W53"))
    assertEquals(valid.parse, Right(Weeks(YearWeek.unsafe("2020-W53"), None)))
    assertEquals(
      valid.setDraft(_.optionalWeek, "2021-W53").parse.left.map(_.map(_.code.value)),
      Left(List("INVALID_WEEK"))
    )
    assertEquals(
      valid.setDraft(_.requiredWeek, "").parse.left.map(_.map(_.code.value)),
      Left(List("REQUIRED_FIELD_MISSING"))
    )
    val nativeInvalid = valid.setNativeDraft(DraftKey.Whole("optionalWeek"), "", true)
    assertEquals(nativeInvalid.parse.left.map(_.map(_.code.value)), Left(List("INVALID_WEEK")))
    assertEquals(
      nativeInvalid.validateField("optionalWeek").errorsOf("optionalWeek").map(_.code.value),
      List("INVALID_WEEK")
    )
    assertEquals(
      nativeInvalid.reset.setValue(_.requiredWeek, YearWeek.unsafe("2020-W53")).parse,
      Right(Weeks(YearWeek.unsafe("2020-W53"), None))
    )

  test("entity sampling and schema metadata preserve the owning week constraint"):
    val definition = MarcelEntity.of[Scheduled]
    assertEquals(EntitySchemaCheck.check(List(definition)), Nil)
    val document = SchemaEntityDoc.fromEntityDef(definition, Version(1))
    assertEquals(document.fieldConstraints.get("week"), Some(List(FieldConstraint.YearWeek)))
    val encoded = summon[Encoder[SchemaEntityDoc]].apply(document)
    assertEquals(summon[Decoder[SchemaEntityDoc]].decodeJson(encoded), Right(document))

  test("unique week keys reject equal decoded batch values but accept distinct weeks"):
    val first = createdWeek("first", "0001-W01")
    val duplicate = createdWeek("duplicate", "00001-W01")
    val distinct = createdWeek("distinct", "0001-W02")
    assertEquals(
      Writer
        .validateBatch(scheduledDefinitions, TypedDb.detached(Map.empty), List(first, duplicate)),
      Right(())
    )
    assertEquals(
      Uniqueness.validate(scheduledDefinitions, Map.empty, List(first, distinct)),
      Right(())
    )
    assertWeekConflict(Uniqueness.validate(scheduledDefinitions, Map.empty, List(first, duplicate)))

  test("unique week keys detect equal decoded replayed values but accept distinct weeks"):
    val first = Projection.applyEvent(
      Map.empty,
      createdWeek("first", "0001-W01"),
      scheduledDefinitions
    )
    val duplicate = Projection.applyEvent(
      first,
      createdWeek("duplicate", "00001-W01"),
      scheduledDefinitions
    )
    val distinct = Projection.applyEvent(
      first,
      createdWeek("distinct", "0001-W02"),
      scheduledDefinitions
    )
    assertEquals(StateDecoding.validateState(scheduledDefinitions, duplicate), Right(()))
    assertEquals(Uniqueness.validateState(scheduledDefinitions, distinct), Right(()))
    assertWeekConflict(Uniqueness.validateState(scheduledDefinitions, duplicate))
