package marcel.test

import io.circe.{Decoder, Encoder}
import java.time.{LocalDate, YearMonth}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.native.*
import marcel.schema.*
import marcel.i18n.Locale
import munit.FunSuite

class MonthFormSpec extends FunSuite:
  final case class Months(requiredMonth: YearMonth, optionalMonth: Option[YearMonth])
      derives MarcelCodec

  private val requiredPath: FormPath[Months, YearMonth | Option[YearMonth]] =
    FormPath("requiredMonth")
  private val min = YearMonth.of(2026, 2)
  private val max = YearMonth.of(2026, 11)

  test("month drafts preserve absence and reject malformed text"):
    assertEquals(MonthDraft.empty.raw, "")
    assertEquals(MonthDraft.empty.hasBadInput, false)
    assertEquals(MonthDraft.empty.parse(), Right(None))
    assertEquals(MonthDraft.fromValue(Some(min)).parse(), Right(Some(min)))
    assertEquals(MonthDraft.fromRaw("2026-5").parse(), Left(MonthDraftError.Invalid))
    assertEquals(MonthDraft.fromRaw("2026-13").parse(), Left(MonthDraftError.Invalid))
    assertEquals(
      MonthDraft.fromNative("", hasBadInput = true).parse(),
      Left(MonthDraftError.Invalid)
    )

  test(
    "month drafts use the signed ISO wire and present months native editors cannot show as text"
  ):
    for (month, raw, isText) <- List(
        (YearMonth.of(2026, 6), "2026-06", false),
        (YearMonth.of(10000, 6), "+10000-06", false),
        (YearMonth.of(275760, 9), "+275760-09", false),
        (YearMonth.of(275760, 10), "+275760-10", true),
        (YearMonth.of(999999999, 6), "+999999999-06", true),
        (YearMonth.of(0, 6), "0000-06", true),
        (YearMonth.of(-1, 6), "-0001-06", true)
      )
    do
      val draft = MonthDraft.fromValue(Some(month))
      assertEquals(draft, MonthDraft.Raw(raw))
      assertEquals(draft.isTextPresented, isText, raw)
      assertEquals(draft.parse(), Right(Some(month)))
      assertEquals(Encoder[YearMonth].apply(month).asString, Some(raw))
    assertEquals(MonthDraft.NativeBadInput.isTextPresented, false)
    assertEquals(MonthDraft.fromRaw("2026-13").isTextPresented, false)
    assertEquals(MonthDraft.fromRaw("10000-06").parse(), Right(Some(YearMonth.of(10000, 6))))
    assertEquals(MonthDraft.fromRaw("+2026-06").parse(), Left(MonthDraftError.Invalid))
    for raw <- List("10000-06", "+10000-06") do
      val form = FormHandle[Months](edits = Map("requiredMonth" -> raw), locale = Locale.En)
      assertEquals(form.parse, Right(Months(YearMonth.of(10000, 6), None)))

  test("unsigned month years parse only past 9999 in the native editor's spelling"):
    val extended = YearMonth.of(10000, 6)
    assertEquals(MonthWire.native(extended), Some("10000-06"))
    assertEquals(MonthWire.native(YearMonth.of(2026, 6)), Some("2026-06"))
    assertEquals(MonthDraft.fromRaw("275760-09").parse(), Right(Some(YearMonth.of(275760, 9))))
    for alias <- List("02026-06", "00000-06", "010000-06") do
      assertEquals(MonthDraft.fromRaw(alias).parse(), Left(MonthDraftError.Invalid), alias)
      assertEquals(MonthDraft.fromNative(alias, hasBadInput = false), MonthDraft.Raw(alias))
    val parsed =
      FormHandle[Months](edits = Map("requiredMonth" -> "10000-06"), locale = Locale.En).parse
        .fold(errors => fail(s"Expected a month, got $errors"), identity)
    assertEquals(
      Encoder[Months].apply(parsed).hcursor.downField("requiredMonth").as[String],
      Right("+10000-06")
    )

  test("an equal month committed from text and observed natively has one committed spelling"):
    val native = MonthDraft.fromNative("10000-06", hasBadInput = false)
    for typed <- List(MonthDraft.Text("10000-06"), MonthDraft.Text("+10000-06")) do
      assert(typed.isSameCommitted(native), typed)
      assert(native.isSameCommitted(typed.committed), typed)
    assert(!MonthDraft.Text("10000-07").isSameCommitted(native))
    assert(!MonthDraft.Text("2026-13").isSameCommitted(MonthDraft.Raw("2026-13")))
    assert(!MonthDraft.NativeBadInput.isSameCommitted(MonthDraft.empty))

  test("native month observations take the typed spelling only when they read as a month"):
    assertEquals(
      MonthDraft.fromNative("10000-06", hasBadInput = false),
      MonthDraft.Raw("+10000-06")
    )
    assertEquals(MonthDraft.fromNative("2026-06", hasBadInput = false), MonthDraft.Raw("2026-06"))
    assertEquals(MonthDraft.fromNative("2026-6", hasBadInput = false), MonthDraft.Raw("2026-6"))
    assertEquals(MonthDraft.fromNative("", hasBadInput = false), MonthDraft.Raw(""))
    assertEquals(MonthDraft.fromNative("", hasBadInput = true), MonthDraft.NativeBadInput)

  test("a month text edit stays text until it commits a readable month or an empty value"):
    assertEquals(MonthDraft.Text("2026-13").isTextPresented, true)
    assertEquals(MonthDraft.Text("2026-13").committed, MonthDraft.Text("2026-13"))
    assertEquals(MonthDraft.Text("0000-07").committed, MonthDraft.Raw("0000-07"))
    assertEquals(MonthDraft.Text("0000-07").committed.isTextPresented, true)
    assertEquals(MonthDraft.Text("2026-07").committed, MonthDraft.Raw("2026-07"))
    assertEquals(MonthDraft.Text("2026-07").committed.isTextPresented, false)
    assertEquals(MonthDraft.Text("").committed, MonthDraft.Raw(""))
    assertEquals(
      MonthDraft.Text("2026-13").onValidation(MonthDraft.empty),
      MonthDraft.Text("2026-13")
    )
    assertEquals(
      MonthDraft.Text("0000-07").onValidation(MonthDraft.Text("0000-07")),
      MonthDraft.Raw("0000-07")
    )
    for draft <- List(
        MonthDraft.Raw("2026-07"),
        MonthDraft.NativeBadInput,
        MonthDraft.Text("2026-1")
      )
    do assertEquals(MonthDraft.stored(draft.raw, draft.mode), draft)

  test("date drafts present year 0 as text without widening the four-digit calendar domain"):
    val yearZero = DateDraft.fromValue(Some(LocalDate.of(0, 6, 1)))
    assertEquals(yearZero, DateDraft.Raw("0000-06-01"))
    assertEquals(yearZero.isTextPresented, true)
    assertEquals(DateDraft.fromValue(Some(LocalDate.of(2026, 6, 1))).isTextPresented, false)
    assertEquals(DateDraft.fromRaw("2026-13-01").isTextPresented, false)
    assertEquals(DateDraft.NativeBadInput.isTextPresented, false)
    for raw <- List("+10000-06-01", "10000-06-01") do
      assertEquals(DateDraft.fromRaw(raw).parse(), Left(DateDraftError.Invalid))

  test("a date text edit stays text until it commits a readable date or an empty value"):
    assertEquals(DateDraft.Text("0000-06-0").isTextPresented, true)
    assertEquals(DateDraft.Text("0000-06-0").committed, DateDraft.Text("0000-06-0"))
    assertEquals(DateDraft.Text("2026-02-31").committed, DateDraft.Text("2026-02-31"))
    assertEquals(DateDraft.Text("0000-06-02").committed, DateDraft.Raw("0000-06-02"))
    assertEquals(DateDraft.Text("2026-06-01").committed, DateDraft.Raw("2026-06-01"))
    assertEquals(DateDraft.Text("2026-06-01").committed.isTextPresented, false)
    assertEquals(DateDraft.Text("").committed, DateDraft.Raw(""))
    assertEquals(
      DateDraft.Text("2026-02-31").onValidation(DateDraft.empty),
      DateDraft.Text("2026-02-31")
    )
    for draft <- List(
        DateDraft.Raw("2026-06-01"),
        DateDraft.NativeBadInput,
        DateDraft.Text("0000-06-0")
      )
    do assertEquals(DateDraft.stored(draft.raw, draft.mode), draft)

  test("committing a month text edit keeps its feedback; a new draft or restore replaces the mode"):
    val key = DraftKey.Whole("requiredMonth")
    val external = ValidationError.Field("requiredMonth", ValidationCode.InvalidMonth)
    val typed = FormHandle[Months](locale = Locale.En)
      .setNativeDraft(key, "2026-07", Some(NativeDraftMode.Text))
      .withErrors(List(external))
    assertEquals(typed.monthDraftOf("requiredMonth"), MonthDraft.Text("2026-07"))
    val committed = typed.presentNativeDraft(key, None)
    assertEquals(committed.monthDraftOf("requiredMonth"), MonthDraft.Raw("2026-07"))
    assertEquals(committed.errorsOf("requiredMonth"), List(external))
    val unreadable = committed.setNativeDraft(key, "", hasBadInput = true)
    assertEquals(unreadable.monthDraftOf("requiredMonth"), MonthDraft.NativeBadInput)
    assertEquals(unreadable.hasBadInput("requiredMonth"), true)
    assertEquals(unreadable.errorsOf("requiredMonth"), Nil)
    assertEquals(
      unreadable.setDraft("requiredMonth", "2026-08").monthDraftOf("requiredMonth"),
      MonthDraft.Raw("2026-08")
    )
    val restored = unreadable.restorePendingEdits(Map("requiredMonth" -> "2026-09"))
    assertEquals(restored.monthDraftOf("requiredMonth"), MonthDraft.Raw("2026-09"))
    assertEquals(restored.hasBadInput("requiredMonth"), false)

  test("browser rejection reasons become field errors with their native lengths"):
    for (rejection, expected) <- List(
        NativeRejection.Missing ->
          ValidationError.Field("note", ValidationCode.RequiredFieldMissing),
        NativeRejection.TooShort(3) ->
          ValidationError
            .Field("note", ValidationCode.MinLength, ValidationCode.MinLength.args("min" -> 3)),
        NativeRejection.TooLong(8) ->
          ValidationError
            .Field("note", ValidationCode.MaxLength, ValidationCode.MaxLength.args("max" -> 8)),
        NativeRejection.Format -> ValidationError.Field("note", ValidationCode.InvalidFormat),
        NativeRejection.Unmodeled -> ValidationError.Field("note", ValidationCode.TypeMismatch)
      )
    do assertEquals(rejection.atField("note"), expected)

  test("a browser rejection labels a field only when the field's own rules find nothing"):
    val form = FormHandle[Months](locale = Locale.En).setDraft("requiredMonth", "2026-13")
    assertEquals(
      form.validateNative("requiredMonth", NativeRejection.Format).errorsOf("requiredMonth"),
      List(ValidationError.Field("requiredMonth", ValidationCode.InvalidMonth))
    )
    assertEquals(
      form.validateNative("optionalMonth", NativeRejection.TooShort(4)).errorsOf("optionalMonth"),
      List(
        ValidationError.Field(
          "optionalMonth",
          ValidationCode.MinLength,
          ValidationCode.MinLength.args("min" -> 4)
        )
      )
    )

  test("month validation keeps invalid drafts that the browser observes as empty"):
    val raw = MonthDraft.fromRaw("2026-13").onValidation(MonthDraft.empty)
    assertEquals(raw, MonthDraft.Raw("2026-13"))
    assertEquals(raw.parse(), Left(MonthDraftError.Invalid))
    val native = MonthDraft.NativeBadInput.onValidation(MonthDraft.empty)
    assertEquals(native, MonthDraft.NativeBadInput)
    assertEquals(native.parse(), Left(MonthDraftError.Invalid))

  test("month validation keeps the current spelling of an equal month"):
    val kept = MonthDraft.fromRaw(" 2026-06 ").onValidation(MonthDraft.fromRaw("2026-06"))
    assertEquals(kept, MonthDraft.Raw(" 2026-06 "))
    assertEquals(kept.parse(), Right(Some(YearMonth.of(2026, 6))))

  test("month validation adopts a changed month, a clear and native bad input"):
    val june = MonthDraft.fromValue(Some(YearMonth.of(2026, 6)))
    val july = june.onValidation(MonthDraft.fromRaw("2026-07"))
    assertEquals(july, MonthDraft.Raw("2026-07"))
    assertEquals(july.parse(), Right(Some(YearMonth.of(2026, 7))))
    val cleared = june.onValidation(MonthDraft.empty)
    assertEquals(cleared, MonthDraft.Raw(""))
    assertEquals(cleared.parse(), Right(None))
    val bad = june.onValidation(MonthDraft.NativeBadInput)
    assertEquals(bad, MonthDraft.NativeBadInput)
    assertEquals(bad.parse(), Left(MonthDraftError.Invalid))

  test("month bounds include endpoints and reject inverted ranges"):
    val bounds = MonthBounds(Some(min), Some(max))

    assertEquals(MonthDraft.fromValue(Some(min)).parse(bounds), Right(Some(min)))
    assertEquals(MonthDraft.fromValue(Some(max)).parse(bounds), Right(Some(max)))
    assertEquals(
      MonthDraft.fromValue(Some(min.minusMonths(1))).parse(bounds),
      Left(MonthDraftError.BeforeMinimum(min))
    )
    assertEquals(
      MonthDraft.fromValue(Some(max.plusMonths(1))).parse(bounds),
      Left(MonthDraftError.AfterMaximum(max))
    )
    assertEquals(
      MonthDraft.fromValue(Some(min)).parse(MonthBounds(Some(max), Some(min))),
      Left(MonthDraftError.BeforeMinimum(max))
    )

  test("month draft errors produce structured field errors"):
    assertEquals(
      MonthDraftError.BeforeMinimum(min).atField("competence"),
      ValidationError.Field(
        "competence",
        ValidationCode.MonthBeforeMinimum,
        ValidationCode.MonthBeforeMinimum.args("min" -> min.toString)
      )
    )

  test("YearMonth form fields use the month input kind and strict ISO wire value"):
    val schema = FormSchema.fromProduct[Months]
    val field = schema.form.field("requiredMonth").getOrElse(fail("missing month field"))

    assertEquals(field.fieldDef, FieldDef.Str(required = true, default = None))
    assertEquals(field.constraints, List(FieldConstraint.YearMonth))
    assertEquals(field.inputKind, FormInputKind.Month)
    assertEquals(
      schema.parse(
        Map("requiredMonth" -> "2026-05", "optionalMonth" -> ""),
        Locale.En
      ),
      Right(Months(YearMonth.of(2026, 5), None))
    )
    assertEquals(
      schema
        .parse(
          Map("requiredMonth" -> "2026-13", "optionalMonth" -> ""),
          Locale.En
        )
        .swap
        .toOption
        .getOrElse(Nil)
        .map(_.code.value),
      List("INVALID_MONTH")
    )

  test("FormHandle reparses typed month drafts against current bounds"):
    val handle = FormHandle[Months](Locale.En)
      .setValue(_.requiredMonth, YearMonth.of(2026, 5))
      .setValue(_.optionalMonth, Option.empty[YearMonth])
      .withMonthBounds(requiredPath, MonthBounds(Some(min), Some(max)))

    assertEquals(handle.parse, Right(Months(YearMonth.of(2026, 5), None)))
    assertEquals(
      handle
        .withMonthBounds(requiredPath, MonthBounds(Some(YearMonth.of(2026, 6)), Some(max)))
        .parse
        .swap
        .toOption
        .getOrElse(Nil)
        .map(_.code.value),
      List("MONTH_BEFORE_MINIMUM")
    )

  test("reset clears native evidence and preserves month bounds"):
    val reset = FormHandle[Months](Locale.En)
      .withMonthBounds(requiredPath, MonthBounds(Some(min), Some(max)))
      .setNativeDraft(DraftKey.Whole("requiredMonth"), "", hasBadInput = true)
      .reset
      .setValue(_.requiredMonth, min.minusMonths(1))
      .setValue(_.optionalMonth, Option.empty[YearMonth])

    assertEquals(
      reset.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("MONTH_BEFORE_MINIMUM")
    )

  test("date and month evidence report independently and both recover"):
    final case class Temporals(date: LocalDate, month: YearMonth) derives MarcelCodec
    val invalid = FormHandle[Temporals](Locale.En)
      .setNativeDraft(DraftKey.Whole("date"), "", hasBadInput = true)
      .setNativeDraft(DraftKey.Whole("month"), "2026-13", hasBadInput = false)

    assertEquals(
      invalid.parse.swap.toOption.getOrElse(Nil).collect {
        case ValidationError.Field(field, code, _) => field -> code.value
      },
      List("date" -> "INVALID_DATE", "month" -> "INVALID_MONTH")
    )

    assertEquals(
      invalid
        .setValue(_.date, LocalDate.of(2026, 5, 20))
        .setValue(_.month, YearMonth.of(2026, 5))
        .parse,
      Right(Temporals(LocalDate.of(2026, 5, 20), YearMonth.of(2026, 5)))
    )

  test("month defaults share the draft used by parsing and explicit empty overrides them"):
    val derived = FormSchema.fromProduct[Months]
    given FormSchema[Months] = new FormSchema.Impl[Months](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields.updated(
            "optionalMonth",
            FieldDef.Str(required = false, default = Some("2026-06"))
          )
        )
      ),
      summon[Decoder[Months]],
      MarcelValidator.none[Months]
    )
    val initial = FormHandle[Months](Locale.En).setValue(_.requiredMonth, min)
    assertEquals(initial.monthDraftOf("optionalMonth").parse(), Right(Some(YearMonth.of(2026, 6))))
    assertEquals(initial.parse, Right(Months(min, Some(YearMonth.of(2026, 6)))))
    val partial = initial.setNativeDraft(DraftKey.Whole("optionalMonth"), "", hasBadInput = true)
    assertEquals(
      partial.parse.left.toOption.toList.flatten.map(_.code),
      List(ValidationCode.InvalidMonth)
    )
    val restored = partial.reset.setValue(_.requiredMonth, min)
    assertEquals(restored.parse, Right(Months(min, Some(YearMonth.of(2026, 6)))))
    assertEquals(
      restored.setValue(_.optionalMonth, Option.empty[YearMonth]).parse,
      Right(Months(min, None))
    )

  test("field validation keeps native bad input specific when another required field is absent"):
    val initial = FormHandle[Months](Locale.En)
      .setNativeDraft(DraftKey.Whole("optionalMonth"), "", hasBadInput = true)
    val checked = initial.validateField("optionalMonth")
    assertEquals(checked.errorsOf("optionalMonth").map(_.code), List(ValidationCode.InvalidMonth))
    assertEquals(checked.errorsOf("requiredMonth"), Nil)
    assertEquals(
      checked
        .setValue(_.optionalMonth, Option.empty[YearMonth])
        .validateField("optionalMonth")
        .errorsOf("optionalMonth"),
      Nil
    )

  test("field validation uses current month bounds without requiring a complete record"):
    val optional: FormPath[Months, YearMonth | Option[YearMonth]] = FormPath("optionalMonth")
    val bounded = FormHandle[Months](Locale.En)
      .setValue(_.optionalMonth, Some(min))
      .withMonthBounds(optional, MonthBounds(min = Some(min.plusMonths(1))))
      .validateField("optionalMonth")
    assertEquals(bounded.errorsOf(optional).map(_.code), List(ValidationCode.MonthBeforeMinimum))
    assertEquals(bounded.errorsOf("requiredMonth"), Nil)
    val relaxed = bounded
      .withMonthBounds(optional, MonthBounds(min = Some(min)))
      .validateField("optionalMonth")
    assertEquals(relaxed.errorsOf(optional), Nil)

  test("field validation includes local schema constraints while a sibling is missing"):
    val derived = FormSchema.fromProduct[Months]
    given FormSchema[Months] = new FormSchema.Impl[Months](
      SchemaForm(
        derived.form.entity.copy(fieldConstraints =
          derived.form.entity.fieldConstraints
            .updated("optionalMonth", List(FieldConstraint.YearMonth, FieldConstraint.MaxLength(6)))
        )
      ),
      summon[Decoder[Months]],
      MarcelValidator.none[Months]
    )
    val checked = FormHandle[Months](Locale.En)
      .setValue(_.optionalMonth, Some(min))
      .validateField("optionalMonth")
    assertEquals(checked.errorsOf("optionalMonth").map(_.code), List(ValidationCode.MaxLength))
    assertEquals(checked.errorsOf("requiredMonth"), Nil)

  test("unchanged month checks retain external and record feedback with an invalid sibling"):
    val rejectedMonth = YearMonth.of(2026, 9)
    val error = ValidationError.Field("optionalMonth", ValidationCode.InvalidMonth)
    val derived = FormSchema.fromProduct[Months]
    given FormSchema[Months] = new FormSchema.Impl[Months](
      derived.form,
      summon[Decoder[Months]],
      new MarcelValidator[Months]:
        def validate(value: Months): List[ValidationError] =
          if value.optionalMonth.contains(rejectedMonth) then List(error) else Nil
    )
    val complete = FormHandle[Months](Locale.En)
      .setValue(_.requiredMonth, min)
      .setValue(_.optionalMonth, Some(rejectedMonth))
    assertEquals(complete.validateField("optionalMonth").errorsOf("optionalMonth"), Nil)
    val submitted = complete.validate
    assertEquals(submitted.errorsOf("optionalMonth"), List(error))
    val incomplete = submitted.setDraft("requiredMonth", "")
    val observed = incomplete.validateField("optionalMonth")
    assertEquals(observed.errorsOf("optionalMonth"), List(error))
    val external = complete
      .withErrors(List(error))
      .setDraft("requiredMonth", "")
      .validateField("optionalMonth")
    assertEquals(external.errorsOf("optionalMonth"), List(error))
    val corrected = observed
      .setValue(_.optionalMonth, Some(rejectedMonth.plusMonths(1)))
      .validateField("optionalMonth")
    assertEquals(corrected.errorsOf("optionalMonth"), Nil)
