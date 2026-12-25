package marcel.test

import java.time.{Duration, LocalTime}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.native.*
import marcel.schema.*
import marcel.i18n.Locale
import munit.FunSuite

class TimeFormSpec extends FunSuite:
  final case class Times(requiredTime: LocalTime, optionalTime: Option[LocalTime])
      derives MarcelCodec

  private val requiredPath: FormPath[Times, LocalTime | Option[LocalTime]] =
    FormPath("requiredTime")
  private val optionalPath: FormPath[Times, LocalTime | Option[LocalTime]] =
    FormPath("optionalTime")
  private val late = LocalTime.of(23, 0)
  private val early = LocalTime.of(1, 0)

  test("time drafts keep empty, invalid, native bad input, and exact valid values distinct"):
    assertEquals(TimeDraft.empty.parse(), Right(None))
    assertEquals(TimeDraft.fromRaw("  ").parse(), Right(None))
    assertEquals(TimeDraft.fromRaw("24:00").parse(), Left(TimeDraftError.Invalid))
    assertEquals(TimeDraft.fromRaw("09:").parse(), Left(TimeDraftError.Invalid))
    assertEquals(TimeDraft.NativeBadInput(TimeRules()).parse(), Left(TimeDraftError.Invalid))
    val precise = LocalTime.of(9, 30, 45, 123456789)
    val draft = TimeDraft.fromValue(Some(precise))
    assertEquals(draft.raw, "09:30:45.123456789")
    assertEquals(draft.parse(), Right(Some(precise)))
    assertEquals(draft.shouldUseTextInput, true)
    assertEquals(draft.hasBadInput, false)
    assertEquals(TimeDraft.NativeBadInput(TimeRules()).hasBadInput, true)

  test("text fallback stays text through a valid prefix and returns to native on validation"):
    val rules = TimeRules()
    val prefix =
      TimeDraft.fromInput("09:30", false, TimeControlKind.Text, TemporalInputAction.Edit, rules)
    val completed =
      TimeDraft.fromInput("09:30:45", false, TimeControlKind.Text, TemporalInputAction.Edit, rules)
    val committed =
      TimeDraft.fromInput(
        "09:30:45",
        false,
        TimeControlKind.Text,
        TemporalInputAction.Validate,
        rules
      )
    assertEquals(prefix, TimeDraft.Text("09:30"))
    assertEquals(completed, TimeDraft.Text("09:30:45"))
    assertEquals(committed, TimeDraft.Native("09:30:45"))
    val native =
      TimeDraft.fromInput("09:30", false, TimeControlKind.Native, TemporalInputAction.Edit, rules)
    assertEquals(native, TimeDraft.NativeEditing("09:30", rules))
    assertEquals(native.shouldPreserveNativeDom, true)
    assertEquals(TimeDraft.NativeBadInput(rules).editingMode, Some(TimeEditingMode.Native(rules)))
    assertEquals(TimeDraft.fromRaw("09:30:45.1230").shouldUseTextInput, true)
    assertEquals(TimeDraft.fromRaw("09:30:45.123").shouldUseTextInput, false)

  test("unsupported native input keeps its text node through focus and typing"):
    val rules = TimeRules()
    val focused = TimeDraft.fromInput(
      "",
      false,
      TimeControlKind.NativeDowngradedToText,
      TemporalInputAction.Edit,
      rules
    )
    val typed = TimeDraft.fromInput(
      "23:30",
      false,
      TimeControlKind.NativeDowngradedToText,
      TemporalInputAction.Edit,
      rules
    )
    assertEquals(focused, TimeDraft.TextEditing(""))
    assertEquals(typed, TimeDraft.TextEditing("23:30"))
    assertEquals(typed.editingMode, Some(TimeEditingMode.TextEditing))
    assertEquals(typed.parse(), Right(Some(LocalTime.of(23, 30))))
    val form = FormHandle[Times](Locale.En).setTimeDraft(DraftKey.Whole("requiredTime"), typed)
    assertEquals(form.timeDraftOf("requiredTime"), typed)
    assertEquals(form.parse, Right(Times(LocalTime.of(23, 30), None)))

  test("time rules accept overnight endpoints and reject the forbidden middle"):
    val rules = TimeRules(min = Some(late), max = Some(early))
    assertEquals(TimeDraft.fromValue(Some(late)).parse(rules), Right(Some(late)))
    assertEquals(TimeDraft.fromValue(Some(early)).parse(rules), Right(Some(early)))
    assertEquals(TimeDraft.fromRaw("00:30").parse(rules), Right(Some(LocalTime.of(0, 30))))
    assertEquals(
      TimeDraft.fromRaw("12:00").parse(rules),
      Left(TimeDraftError.OutsideOvernightRange(late, early))
    )
    assertEquals(
      TimeDraft.fromRaw("08:00").parse(TimeRules(min = Some(LocalTime.of(9, 0)))),
      Left(TimeDraftError.BeforeMinimum(LocalTime.of(9, 0)))
    )
    assertEquals(
      TimeDraft.fromRaw("18:00").parse(TimeRules(max = Some(LocalTime.of(17, 0)))),
      Left(TimeDraftError.AfterMaximum(LocalTime.of(17, 0)))
    )

  test("exact time steps use min or midnight as their base"):
    val minute = TimeRules(step = TimeStep.Minute)
    assertEquals(
      TimeDraft.fromRaw("09:00:30").parse(minute),
      Left(TimeDraftError.StepMismatch(60_000_000_000L, LocalTime.MIDNIGHT))
    )
    val shifted = TimeRules(
      min = Some(LocalTime.of(9, 0, 30)),
      step = TimeStep.every(Duration.ofSeconds(60))
    )
    assertEquals(
      TimeDraft.fromRaw("09:00:30").parse(shifted),
      Right(Some(LocalTime.of(9, 0, 30)))
    )
    assertEquals(
      TimeDraft.fromRaw("09:01:00").parse(shifted),
      Left(TimeDraftError.StepMismatch(60_000_000_000L, LocalTime.of(9, 0, 30)))
    )
    assertEquals(
      TimeDraft.fromRaw("09:00:30.125").parse(TimeRules()),
      Right(Some(LocalTime.of(9, 0, 30, 125000000)))
    )
    val overnight = TimeRules(
      min = Some(LocalTime.of(23, 0)),
      max = Some(LocalTime.of(1, 0)),
      step = TimeStep.every(Duration.ofMinutes(7))
    )
    assertEquals(
      TimeDraft.fromRaw("00:31").parse(overnight),
      Left(TimeDraftError.StepMismatch(420_000_000_000L, LocalTime.of(23, 0)))
    )
    assertEquals(
      TimeDraft.fromRaw("00:30").parse(overnight),
      Left(TimeDraftError.StepMismatch(420_000_000_000L, LocalTime.of(23, 0)))
    )
    val fineBase = TimeRules(
      min = Some(LocalTime.of(0, 0, 0, 1)),
      step = TimeStep.Minute
    )
    assertEquals(fineBase.needsTextInput, true)
    assertEquals(
      TimeDraft.fromRaw("00:01:00.000000001").parse(fineBase),
      Right(Some(LocalTime.of(0, 1, 0, 1)))
    )
    assertEquals(
      TimeDraft.fromRaw("00:01").parse(fineBase),
      Left(TimeDraftError.StepMismatch(60_000_000_000L, LocalTime.of(0, 0, 0, 1)))
    )
    assertEquals(TimeRules(max = Some(LocalTime.of(1, 0, 0, 1))).needsTextInput, true)
    val nanos = TimeStep.every(Duration.ofNanos(1))
    assertEquals(nanos.nanoseconds, Some(1L))
    assertEquals(nanos.htmlValue, "0.000000001")
    assertEquals(nanos.needsTextInput, true)
    assertEquals(TimeStep.Any.htmlValue, "any")
    assertEquals(TimeStep.Any.needsTextInput, false)
    intercept[IllegalArgumentException](TimeStep.every(Duration.ZERO))

  test("time errors carry field-specific codes and bounds arguments"):
    assertEquals(
      TimeDraftError.OutsideOvernightRange(late, early).atField("startsAt"),
      ValidationError.Field(
        "startsAt",
        ValidationCode.TimeOutsideOvernightRange,
        ValidationCode.TimeOutsideOvernightRange.args("min" -> "23:00", "max" -> "01:00")
      )
    )
    assertEquals(TimeDraftError.Invalid.atField("startsAt").code.value, "INVALID_TIME")
    val mismatch = TimeDraftError.StepMismatch(1L, LocalTime.of(9, 0, 30))
    assertEquals(mismatch.atField("startsAt").code.value, "TIME_STEP_MISMATCH")

  test("FormSchema accepts exact LocalTime wire values without UI step restrictions"):
    val schema = FormSchema.fromProduct[Times]
    val field = schema.form.field("requiredTime").getOrElse(fail("missing time field"))
    assertEquals(field.inputKind, FormInputKind.Time)
    assertEquals(
      schema.parse(
        Map("requiredTime" -> "09:30:45.123456789", "optionalTime" -> ""),
        Locale.En
      ),
      Right(Times(LocalTime.of(9, 30, 45, 123456789), None))
    )
    assertEquals(
      schema
        .parse(Map("requiredTime" -> "24:00", "optionalTime" -> ""), Locale.En)
        .swap
        .toOption
        .getOrElse(Nil)
        .map(_.code.value),
      List("INVALID_TIME")
    )

  test("FormHandle distinguishes required empty from native invalid in either field"):
    val base = FormHandle[Times](Locale.En).setValue(_.requiredTime, late)
    val empty = FormHandle[Times](Locale.En).parse.swap.toOption.getOrElse(Nil)
    assertEquals(empty.map(_.code.value), List("REQUIRED_FIELD_MISSING"))
    val invalidRequired =
      base.setTimeDraft(DraftKey.Whole("requiredTime"), TimeDraft.NativeBadInput(TimeRules()))
    val invalidOptional =
      base.setTimeDraft(DraftKey.Whole("optionalTime"), TimeDraft.NativeBadInput(TimeRules()))
    assertEquals(
      invalidRequired.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("INVALID_TIME")
    )
    assertEquals(
      invalidOptional.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("INVALID_TIME")
    )
    val editing =
      base.setTimeDraft(
        DraftKey.Whole("requiredTime"),
        TimeDraft.NativeEditing("23:30", TimeRules())
      )
    assertEquals(editing.timeDraftOf("requiredTime"), TimeDraft.NativeEditing("23:30", TimeRules()))
    assertEquals(
      editing
        .withTimeRules(requiredPath, TimeRules(step = TimeStep.every(Duration.ofNanos(1))))
        .timeDraftOf("requiredTime"),
      TimeDraft.NativeEditing("23:30", TimeRules())
    )
    assertEquals(base.parse, Right(Times(late, None)))

  test("FormHandle preserves exact default LocalTime and enforces a configured step"):
    val precise = LocalTime.of(23, 30, 45, 123456789)
    val default = FormHandle[Times](Locale.En).setValue(_.requiredTime, precise)
    assertEquals(default.parse, Right(Times(precise, None)))
    val minute = default.withTimeRules(requiredPath, TimeRules(step = TimeStep.Minute))
    assertEquals(
      minute.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("TIME_STEP_MISMATCH")
    )
    assertEquals(minute.withTimeRules(requiredPath, TimeRules()).parse, Right(Times(precise, None)))

  test("FormHandle checks changed overnight bounds, prefills, and reset"):
    val initial = FormHandle[Times](Locale.En)
      .withTimeRules(requiredPath, TimeRules(min = Some(late), max = Some(early)))
      .withTimeRules(optionalPath, TimeRules(step = TimeStep.Any))
      .setValue(_.requiredTime, LocalTime.of(0, 30))
      .setValue(_.optionalTime, Option(LocalTime.of(0, 30, 45, 125000000)))
    assertEquals(
      initial.parse,
      Right(Times(LocalTime.of(0, 30), Some(LocalTime.of(0, 30, 45, 125000000))))
    )
    val tightened =
      initial.withTimeRules(requiredPath, TimeRules(min = Some(late), max = Some(late)))
    assertEquals(
      tightened.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("TIME_BEFORE_MINIMUM")
    )
    val reset = initial
      .setTimeDraft(DraftKey.Whole("requiredTime"), TimeDraft.NativeBadInput(TimeRules()))
      .reset
      .setValue(_.requiredTime, LocalTime.of(12, 0))
    assertEquals(
      reset.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("TIME_OUTSIDE_OVERNIGHT_RANGE")
    )

  private def timeDefaults(raw: String = "09:30"): FormSchema[Times] =
    given FormField[LocalTime] with
      def fieldDef(required: Boolean): FieldDef = FieldDef.Str(required, Some(raw))
      def constraints: List[FieldConstraint] = FormField.localTime.constraints
      def draft(value: LocalTime, locale: Locale): FieldDraft =
        FormField.localTime.draft(value, locale)
    FormSchema.product[Times]

  test("time getters resolve missing defaults without adding raw values or reset seeds"):
    given FormSchema[Times] = timeDefaults()
    val morning = LocalTime.of(9, 30)
    val form = FormHandle[Times](Locale.En)
    assertEquals(form.timeDraftOf("requiredTime").parse(), Right(Some(morning)))
    assertEquals(form.timeDraftOf("optionalTime").parse(), Right(Some(morning)))
    assertEquals(form.edits, Map.empty[String, String])
    assertEquals(form.defaultDrafts, Map.empty[String, String])
    assertEquals(form.parse, Right(Times(morning, Some(morning))))
    val none = form.setValue(_.optionalTime, Option.empty[LocalTime])
    assertEquals(none.timeDraftOf("optionalTime").parse(), Right(None))
    assertEquals(none.parse, Right(Times(morning, None)))
    val typed = none.setValue(_.requiredTime, LocalTime.of(9, 45))
    assertEquals(typed.timeDraftOf("requiredTime").raw, "09:45")
    assertEquals(typed.parse, Right(Times(LocalTime.of(9, 45), None)))
    val raw = typed.setDraft(_.requiredTime, "09:15")
    assertEquals(raw.timeDraftOf("requiredTime").raw, "09:15")
    assertEquals(raw.parse, Right(Times(LocalTime.of(9, 15), None)))
    assertEquals(raw.reset.edits, Map.empty[String, String])
    assertEquals(raw.reset.parse, Right(Times(morning, Some(morning))))
    assertEquals(raw.reset.timeDraftOf("requiredTime").raw, "09:30")

  test("explicit empty invalid and native partial time drafts override defaults"):
    given FormSchema[Times] = timeDefaults()
    val form = FormHandle[Times](Locale.En)
    val empty = form.setDraft(_.requiredTime, "")
    assertEquals(empty.timeDraftOf("requiredTime").parse(), Right(None))
    assertEquals(
      empty.parse.swap.toOption.toList.flatten.map(_.code.value),
      List("REQUIRED_FIELD_MISSING")
    )
    val invalid = form.setDraft(_.optionalTime, "09:")
    assertEquals(invalid.timeDraftOf("optionalTime").raw, "09:")
    assertEquals(invalid.parse.swap.toOption.toList.flatten.map(_.code.value), List("INVALID_TIME"))
    val partial =
      form.setTimeDraft(DraftKey.Whole("optionalTime"), TimeDraft.NativeBadInput(TimeRules()))
    assertEquals(partial.timeDraftOf("optionalTime"), TimeDraft.NativeBadInput(TimeRules()))
    assertEquals(partial.parse.swap.toOption.toList.flatten.map(_.code.value), List("INVALID_TIME"))
    val minimum = form.withTimeRules(requiredPath, TimeRules(min = Some(LocalTime.of(10, 0))))
    assertEquals(minimum.timeDraftOf("requiredTime").raw, "09:30")
    assertEquals(
      minimum.parse.swap.toOption.toList.flatten.map(_.code.value),
      List("TIME_BEFORE_MINIMUM")
    )
    assertEquals(minimum.edits, Map.empty[String, String])

  test("a nanosecond time default uses the existing exact text draft"):
    given FormSchema[Times] = timeDefaults("09:30:45.123456789")
    val form = FormHandle[Times](Locale.En)
    val exact = LocalTime.of(9, 30, 45, 123456789)
    assertEquals(form.timeDraftOf("requiredTime"), TimeDraft.Text("09:30:45.123456789"))
    assertEquals(form.parse, Right(Times(exact, Some(exact))))
    assertEquals(form.edits, Map.empty[String, String])
