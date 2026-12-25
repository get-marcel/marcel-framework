package marcel.test

import io.circe.{Decoder, DecodingFailure}
import java.time.LocalDate
import java.util.concurrent.atomic.AtomicInteger
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.i18n.Locale
import munit.FunSuite

class DateFormSpec extends FunSuite:
  final case class Dates(requiredDate: LocalDate, optionalDate: Option[LocalDate])
      derives MarcelCodec

  private val requiredPath: FormPath[Dates, LocalDate | Option[LocalDate]] =
    FormPath("requiredDate")
  private val optionalPath: FormPath[Dates, LocalDate | Option[LocalDate]] =
    FormPath("optionalDate")
  private val min = LocalDate.of(2026, 1, 10)
  private val max = LocalDate.of(2026, 12, 20)

  test("date drafts accept bound endpoints and reject dates outside them"):
    val bounds = DateBounds(Some(min), Some(max))

    assertEquals(DateDraft.fromValue(Some(min)).parse(bounds), Right(Some(min)))
    assertEquals(DateDraft.fromValue(Some(max)).parse(bounds), Right(Some(max)))
    assertEquals(
      DateDraft.fromValue(Some(min.minusDays(1))).parse(bounds),
      Left(DateDraftError.BeforeMinimum(min))
    )
    assertEquals(
      DateDraft.fromValue(Some(max.plusDays(1))).parse(bounds),
      Left(DateDraftError.AfterMaximum(max))
    )

  test("inverted dynamic bounds form an empty permitted range"):
    val bounds = DateBounds(min = Some(max), max = Some(min))

    assertEquals(
      DateDraft.fromValue(Some(min)).parse(bounds),
      Left(DateDraftError.BeforeMinimum(max))
    )
    assertEquals(
      DateDraft.fromValue(Some(max)).parse(bounds),
      Left(DateDraftError.AfterMaximum(min))
    )

  test("a stored date draft is parsed against the current bounds"):
    val draft = DateDraft.fromValue(Some(min.minusDays(1)))

    assertEquals(draft.parse(), Right(Some(min.minusDays(1))))
    assertEquals(
      draft.parse(DateBounds(min = Some(min))),
      Left(DateDraftError.BeforeMinimum(min))
    )

  test("date validation keeps invalid drafts the browser observes as empty"):
    val raw = DateDraft.fromRaw("2026-02-30").onValidation(DateDraft.empty)
    assertEquals(raw, DateDraft.Raw("2026-02-30"))
    assertEquals(raw.parse(), Left(DateDraftError.Invalid))
    assertEquals(DateDraft.NativeBadInput.onValidation(DateDraft.empty), DateDraft.NativeBadInput)

  test("date validation keeps the current spelling of an equal date or absence"):
    val kept = DateDraft.fromRaw(" 2026-06-14 ").onValidation(DateDraft.fromRaw("2026-06-14"))
    assertEquals(kept, DateDraft.Raw(" 2026-06-14 "))
    assertEquals(kept.parse(), Right(Some(LocalDate.of(2026, 6, 14))))
    assertEquals(DateDraft.fromRaw(" ").onValidation(DateDraft.empty), DateDraft.Raw(" "))

  test("date validation adopts a changed date, a clear, native bad input and other invalid text"):
    val june = DateDraft.fromValue(Some(LocalDate.of(2026, 6, 14)))
    assertEquals(june.onValidation(DateDraft.fromRaw("2026-06-15")), DateDraft.Raw("2026-06-15"))
    assertEquals(june.onValidation(DateDraft.empty), DateDraft.Raw(""))
    assertEquals(june.onValidation(DateDraft.NativeBadInput), DateDraft.NativeBadInput)
    val invalid = DateDraft.fromRaw("2026-02-30")
    assertEquals(invalid.onValidation(DateDraft.fromRaw("2026-02-31")), DateDraft.Raw("2026-02-31"))
    assertEquals(invalid.onValidation(DateDraft.fromRaw("2026-02-28")), DateDraft.Raw("2026-02-28"))

  test("date draft errors produce reusable structured field errors"):
    assertEquals(
      DateDraftError.BeforeMinimum(min).atField("dueDate"),
      ValidationError.Field(
        "dueDate",
        ValidationCode.DateBeforeMinimum,
        ValidationCode.DateBeforeMinimum.args("min" -> min)
      )
    )

  test("an invalid native date draft replaces required or optional absence on parse"):
    val base = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-05-20")
      .setDraft("optionalDate", "")

    val requiredErrors =
      base
        .setNativeDraft(DraftKey.Whole("requiredDate"), "", hasBadInput = true)
        .parse
        .swap
        .toOption
        .getOrElse(Nil)
    val optionalErrors =
      base
        .setNativeDraft(DraftKey.Whole("optionalDate"), "", hasBadInput = true)
        .parse
        .swap
        .toOption
        .getOrElse(Nil)

    assertEquals(requiredErrors.map(_.code.value), List("INVALID_DATE"))
    assertEquals(optionalErrors.map(_.code.value), List("INVALID_DATE"))

  test("date bounds reject prefilled values and follow current configuration"):
    val filled = FormHandle[Dates](Locale.En)
      .setValue(_.requiredDate, LocalDate.of(2026, 5, 20))
      .setValue(_.optionalDate, Option(LocalDate.of(2026, 6, 15)))
      .withDateBounds(requiredPath, DateBounds(Some(min), Some(max)))
      .withDateBounds(optionalPath, DateBounds(Some(min), Some(max)))

    assert(filled.parse.isRight)

    val changed = filled.withDateBounds(
      requiredPath,
      DateBounds(Some(LocalDate.of(2026, 6, 1)), Some(max))
    )
    val errors = changed.parse.swap.toOption.getOrElse(Nil)

    assertEquals(
      errors.map {
        case ValidationError.Field(field, code, _) => field -> code.value
        case error => fail(s"expected field error, got $error")
      },
      List("requiredDate" -> "DATE_BEFORE_MINIMUM")
    )

    assert(changed.withDateBounds(requiredPath, DateBounds(Some(min), Some(max))).parse.isRight)

  test("date bounds use the form's Unicode whitespace normalization"):
    val bounded = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "\u30002026-01-05\u3000")
      .setDraft("optionalDate", "")
      .withDateBounds(requiredPath, DateBounds(Some(min), Some(max)))

    assertEquals(
      bounded.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("DATE_BEFORE_MINIMUM")
    )

  test("malformed date drafts use one error with or without bounds"):
    val unbounded = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "+2026-05-20")
      .setDraft("optionalDate", "")
    val bounded = unbounded.withDateBounds(requiredPath, DateBounds(Some(min), Some(max)))

    assertEquals(
      unbounded.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("INVALID_DATE")
    )
    assertEquals(
      bounded.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("INVALID_DATE")
    )

  test("reset clears native draft evidence and preserves date bounds"):
    val reset = FormHandle[Dates](Locale.En)
      .withDateBounds(requiredPath, DateBounds(Some(min), Some(max)))
      .setNativeDraft(DraftKey.Whole("requiredDate"), "", hasBadInput = true)
      .reset
      .setValue(_.requiredDate, min.minusDays(1))

    assertEquals(
      reset.parse.swap.toOption.getOrElse(Nil).map(_.code.value),
      List("DATE_BEFORE_MINIMUM")
    )

  test("date bounds reject a schema default absent from form values"):
    val derived = FormSchema.fromProduct[Dates]
    val entity = derived.form.entity
    given FormSchema[Dates] = new FormSchema.Impl[Dates](
      SchemaForm(
        entity.copy(fields =
          entity.fields.updated(
            "requiredDate",
            FieldDef.DateOnly(required = true, default = Some("2026-01-05"))
          )
        )
      ),
      summon[Decoder[Dates]],
      MarcelValidator.none[Dates]
    )

    val errors = FormHandle[Dates](Locale.En)
      .withDateBounds(requiredPath, DateBounds(min = Some(min)))
      .parse
      .swap
      .toOption
      .getOrElse(Nil)

    assertEquals(errors.map(_.code.value), List("DATE_BEFORE_MINIMUM"))

  test("correcting an invalid draft clears its evidence and parses the exact date"):
    val corrected = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-05-20")
      .setNativeDraft(DraftKey.Whole("optionalDate"), "", hasBadInput = true)
      .setNativeDraft(DraftKey.Whole("optionalDate"), "2026-05-21", hasBadInput = false)

    assertEquals(
      corrected.parse,
      Right(Dates(LocalDate.of(2026, 5, 20), Some(LocalDate.of(2026, 5, 21))))
    )

  test("Date draft display and parse share absent-default, explicit-empty and reset semantics"):
    val derived = FormSchema.fromProduct[Dates]
    given FormSchema[Dates] = new FormSchema.Impl[Dates](
      SchemaForm(
        derived.form.entity.copy(fields =
          derived.form.entity.fields.updated(
            "optionalDate",
            FieldDef.DateOnly(required = false, default = Some("2026-06-18"))
          )
        )
      ),
      summon[Decoder[Dates]],
      MarcelValidator.none[Dates]
    )
    val initial = FormHandle[Dates](Locale.En).setDraft("requiredDate", "2026-06-14")
    assertEquals(initial.dateDraftOf("optionalDate"), DateDraft.fromRaw("2026-06-18"))
    assertEquals(
      initial.parse,
      Right(Dates(LocalDate.of(2026, 6, 14), Some(LocalDate.of(2026, 6, 18))))
    )
    val cleared = initial.setDraft("optionalDate", "")
    assertEquals(cleared.dateDraftOf("optionalDate"), DateDraft.empty)
    assertEquals(cleared.parse, Right(Dates(LocalDate.of(2026, 6, 14), None)))
    val invalid = initial.setNativeDraft(DraftKey.Whole("optionalDate"), "", hasBadInput = true)
    assertEquals(invalid.dateDraftOf("optionalDate"), DateDraft.NativeBadInput)
    assertEquals(invalid.parse.swap.toOption.getOrElse(Nil).map(_.code.value), List("INVALID_DATE"))
    val reset = invalid.reset.setDraft("requiredDate", "2026-06-14")
    assertEquals(reset.dateDraftOf("optionalDate"), DateDraft.fromRaw("2026-06-18"))
    assertEquals(
      reset.parse,
      Right(Dates(LocalDate.of(2026, 6, 14), Some(LocalDate.of(2026, 6, 18))))
    )

  test("field validation retains Date domain feedback without depending on other field coercion"):
    val domainError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    given MarcelValidator[Dates] with
      def validate(value: Dates): List[ValidationError] =
        if value.optionalDate.contains(LocalDate.of(2026, 6, 15)) then List(domainError) else Nil
    val rejected = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-06-14")
      .setDraft("optionalDate", "2026-06-15")
      .validate
    assertEquals(rejected.errorsOf("optionalDate"), List(domainError))
    val blurred = rejected.setDraft("requiredDate", "").validateField("optionalDate")
    assertEquals(blurred.errorsOf("optionalDate"), List(domainError))
    val corrected = blurred.setDraft("optionalDate", "2026-06-16").validateField("optionalDate")
    assertEquals(corrected.errorsOf("optionalDate"), Nil)

  test("Date field validation replaces local bounds feedback using current rules"):
    val invalid = FormHandle[Dates](Locale.En)
      .setDraft("optionalDate", "2026-06-15")
      .withDateBounds(optionalPath, DateBounds(min = Some(LocalDate.of(2026, 6, 16))))
      .validateField("optionalDate")
    assertEquals(invalid.errorsOf("optionalDate").map(_.code.value), List("DATE_BEFORE_MINIMUM"))
    val relaxed = invalid.withDateBounds(optionalPath, DateBounds()).validateField("optionalDate")
    assertEquals(relaxed.errorsOf("optionalDate"), Nil)

  test("Date field validation stays local while submit recomputes domain feedback"):
    val domainError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    given MarcelValidator[Dates] with
      def validate(value: Dates): List[ValidationError] =
        if value.requiredDate.isAfter(value.optionalDate.getOrElse(value.requiredDate)) then
          List(domainError)
        else Nil
    val initial = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-06-20")
      .setDraft("optionalDate", "2026-06-15")
    val local = initial.validateField("optionalDate")
    assertEquals(local.errorsOf("optionalDate"), Nil)
    val rejected = local.validate
    assertEquals(rejected.errorsOf("optionalDate"), List(domainError))
    val incomplete = rejected.setDraft("requiredDate", "").validateField("optionalDate")
    assertEquals(incomplete.errorsOf("optionalDate"), List(domainError))
    val accepted = incomplete.setDraft("requiredDate", "2026-06-14").validateField("optionalDate")
    assertEquals(accepted.errorsOf("optionalDate"), List(domainError))
    assertEquals(accepted.validate.errorsOf("optionalDate"), Nil)
    assertEquals(
      accepted.parse,
      Right(Dates(LocalDate.of(2026, 6, 14), Some(LocalDate.of(2026, 6, 15))))
    )

  test("Full validation replaces retained Date feedback while another domain field rejects"):

    val dateError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    val otherError = ValidationError.Field(
      "requiredDate",
      ValidationCode.DateAfterMaximum,
      ValidationCode.DateAfterMaximum.args("max" -> LocalDate.of(2026, 6, 13))
    )
    given MarcelValidator[Dates] with
      def validate(value: Dates): List[ValidationError] =
        if value.requiredDate.isAfter(value.optionalDate.getOrElse(value.requiredDate)) then
          List(dateError)
        else List(otherError)

    val rejected = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-06-20")
      .setDraft("optionalDate", "2026-06-15")
      .validate
    assertEquals(rejected.errorsOf("optionalDate"), List(dateError))
    val blurred = rejected.setDraft("requiredDate", "2026-06-14").validateField("optionalDate")
    assertEquals(blurred.errorsOf("optionalDate"), List(dateError))
    assertEquals(blurred.parse, Left(List(otherError)))
    val submitted = blurred.validate
    assertEquals(submitted.errorsOf("optionalDate"), Nil)
    assertEquals(submitted.errorsOf("requiredDate"), List(otherError))

  test("Date domain feedback survives a native-rejected optional sibling"):
    val domainError = ValidationError.Field("requiredDate", ValidationCode.InvalidDate)
    given MarcelValidator[Dates] with
      def validate(value: Dates): List[ValidationError] =
        if value.optionalDate.nonEmpty then List(domainError) else Nil
    val rejected = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-06-14")
      .setDraft("optionalDate", "2026-06-15")
      .validate
    assertEquals(rejected.errorsOf("requiredDate"), List(domainError))
    val incomplete = rejected.setNativeDraft(DraftKey.Whole("optionalDate"), "", hasBadInput = true)
    val blurred = incomplete.validateField("requiredDate")
    assertEquals(blurred.errorsOf("requiredDate"), List(domainError))
    assertEquals(blurred.dateDraftOf("optionalDate"), DateDraft.NativeBadInput)
    assertEquals(blurred.parse.swap.toOption.getOrElse(Nil).map(_.code.value), List("INVALID_DATE"))

  test("Date domain feedback survives a decoder refusal before the validator"):
    val domainError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    val validatorCalls = new AtomicInteger(0)
    val derived = FormSchema.fromProduct[Dates]
    val regularDecoder = summon[Decoder[Dates]]
    val decoder = Decoder.instance[Dates] { cursor =>
      regularDecoder(cursor).flatMap { value =>
        if value.requiredDate == LocalDate.of(2026, 6, 20) then
          Left(DecodingFailure("fixture decoder refusal", cursor.history))
        else Right(value)
      }
    }
    given FormSchema[Dates] = new FormSchema.Impl[Dates](
      derived.form,
      decoder,
      MarcelValidator { _ =>
        val _ = validatorCalls.incrementAndGet()
        List(domainError)
      }
    )
    val rejected = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-06-14")
      .setDraft("optionalDate", "2026-06-15")
      .validate
    assertEquals(rejected.errorsOf("optionalDate"), List(domainError))
    assertEquals(validatorCalls.get(), 1)
    val blurred = rejected.setDraft("requiredDate", "2026-06-20").validateField("optionalDate")
    assertEquals(validatorCalls.get(), 1)
    assertEquals(blurred.errorsOf("optionalDate"), List(domainError))

  test("Date domain feedback does not revalidate against a rejected Select's old value"):
    final case class Selection(dueDate: LocalDate, choice: String) derives MarcelCodec
    val domainError = ValidationError.Field("dueDate", ValidationCode.InvalidDate)
    val validatorCalls = new AtomicInteger(0)
    given MarcelValidator[Selection] with
      def validate(value: Selection): List[ValidationError] =
        val _ = validatorCalls.incrementAndGet()
        if value.choice == "old" then List(domainError) else Nil
    val rejected = FormHandle[Selection](Locale.En)
      .setDraft("dueDate", "2026-06-14")
      .setDraft("choice", "old")
      .validate
      .rejectSelect("choice")
    val blurred = rejected.validateField("dueDate")
    assertEquals(validatorCalls.get(), 1)
    assertEquals(blurred.valueOf("choice"), "old")
    assertEquals(blurred.errorsOf("dueDate"), List(domainError))
    assertEquals(blurred.errorsOf("choice").map(_.code.value), List("INVALID_SELECT_VALUE"))
    val corrected = blurred.setDraft("choice", "new").validateField("dueDate")
    assertEquals(validatorCalls.get(), 1)
    assertEquals(corrected.errorsOf("dueDate"), List(domainError))
    assertEquals(corrected.validate.errorsOf("dueDate"), Nil)
    assertEquals(validatorCalls.get(), 2)
    assertEquals(corrected.parse, Right(Selection(LocalDate.of(2026, 6, 14), "new")))

  test("Date field validation never calls the command parser and submit still does"):
    val derived = FormSchema.fromProduct[Dates]
    val parseCalls = new AtomicInteger(0)
    val domainError = ValidationError.Field("optionalDate", ValidationCode.InvalidDate)
    given FormSchema[Dates] with
      def form: SchemaForm = derived.form
      def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], Dates] =
        val _ = parseCalls.incrementAndGet()
        Left(List(domainError))
    val local = FormHandle[Dates](Locale.En)
      .setDraft("requiredDate", "2026-06-14")
      .setDraft("optionalDate", "2026-06-15")
      .validateField("optionalDate")
    assertEquals(local.errorsOf("optionalDate"), Nil)
    assertEquals(parseCalls.get(), 0)
    val submitted = local.validate
    assertEquals(submitted.errorsOf("optionalDate"), List(domainError))
    assertEquals(parseCalls.get(), 1)
    val retained = submitted.validateField("optionalDate")
    assertEquals(retained.errorsOf("optionalDate"), List(domainError))
    assertEquals(parseCalls.get(), 1)
