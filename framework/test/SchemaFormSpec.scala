package marcel.test

import marcel.i18n.Locale

import io.circe.{Decoder, Json}
import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import munit.FunSuite
import IntervalTestSupport.built

/** `SchemaForm` / `SchemaFormField` / `FormHandle` are cross-compiled: the same code decides what a
  * Scala.js form renders and what the schema-driven admin inspector accepts. `ValidationJsSpec`
  * exercises the coercion path on the JS side; this spec pins the pure pieces that path is built
  * from — per-field validation dispatch, the defaults table, and the error partition a handle
  * performs.
  */
class SchemaFormSpec extends FunSuite:

  private final case class ScheduleArgs(
      startsAt: LocalTime,
      endsAt: Option[LocalTime]
  ) derives MarcelCodec

  private final case class PriceArgs(price: MoneyCents["BRL"]) derives MarcelCodec

  private val guestForm: SchemaForm = SchemaForm(
    SchemaEntityDoc(
      name = EntityName("guest"),
      version = Version(1),
      fields = Map(
        "name" -> FieldDef.Str(required = true),
        "email" -> FieldDef.Str(required = true),
        "notes" -> FieldDef.Str(required = false),
        "partySize" -> FieldDef.Num(required = true, kind = NumberKind.Integer)
      ),
      fieldConstraints = Map(
        "name" -> List(FieldConstraint.NonBlank),
        "email" -> List(FieldConstraint.Email),
        "partySize" -> List(FieldConstraint.Positive)
      )
    )
  )

  private def codesOf(errors: List[ValidationError]): List[(String, String)] =
    errors.map {
      case ValidationError.Field(field, code, _) => field -> code.value
      case ValidationError.Form(code, _, _) => "" -> code.value
    }

  private def coercionCodes(
      result: Either[List[ValidationError], Json]
  ): List[(String, String)] =
    result.left.toOption.fold(Nil)(codesOf)

  // validateField — dispatch to the named field, or refuse the name

  test("validateField accepts a value satisfying the field's constraints"):
    assertEquals(guestForm.validateField("name", Json.fromString("Ada")), Nil)

  test("validateField reports the field's own constraint code"):
    assertEquals(
      codesOf(guestForm.validateField("email", Json.fromString("not-an-email"))),
      List("email" -> "INVALID_EMAIL")
    )

  test("validateField reports every violated constraint of the field, not just the first"):
    assertEquals(
      codesOf(guestForm.validateField("partySize", Json.fromInt(0))),
      List("partySize" -> "MUST_BE_POSITIVE")
    )

  test("validateField rejects an unknown field name instead of silently passing"):
    assertEquals(
      guestForm.validateField("nickname", Json.fromString("x")),
      List(ValidationError.Field("nickname", ValidationCode.UnknownField))
    )

  test("validateField treats a null on a required field as the missing-value error"):
    assertEquals(
      guestForm.validateField("name", Json.Null),
      List(ValidationError.Field("name", ValidationCode.RequiredFieldMissing))
    )

  test("validateField accepts a null on an optional field"):
    assertEquals(guestForm.validateField("notes", Json.Null), Nil)

  test("validateField on an unknown field wins over the null check"):
    // The name is judged first: an unknown field reports UNKNOWN_FIELD, never REQUIRED_FIELD_MISSING.
    assertEquals(
      guestForm.validateField("nickname", Json.Null),
      List(ValidationError.Field("nickname", ValidationCode.UnknownField))
    )

  test("validateField does not enforce required-ness of the OTHER fields"):
    // Per-field validation is exactly that — the whole-map `validate` owns completeness.
    assertEquals(guestForm.validateField("notes", Json.fromString("late arrival")), Nil)

  // coerce — the input layer, and the only place a submitted value is trimmed

  test("coerce trims a text field before handing it to the codec"):
    assertEquals(guestForm.coerceField("name", "  Ada  ", Locale.En), Right(Json.fromString("Ada")))

  test("coerce reads a whitespace-only required field as missing, not as a short value"):
    assertEquals(
      guestForm.coerceField("name", "   ", Locale.En),
      Left(List(ValidationError.Field("name", ValidationCode.RequiredFieldMissing)))
    )

  test("coerce turns a whitespace-only optional field into a JSON null"):
    assertEquals(guestForm.coerceField("notes", "   ", Locale.En), Right(Json.Null))

  test("coerce trims non-text kinds too, so a padded number still parses"):
    assertEquals(
      guestForm.coerceField("partySize", " 4 ", Locale.En),
      Right(Json.fromDoubleOrNull(4.0))
    )

  test("coerce keeps whitespace INSIDE the value — only the edges are trimmed"):
    assertEquals(
      guestForm.coerceField("name", "  Ada  Lovelace  ", Locale.En),
      Right(Json.fromString("Ada  Lovelace"))
    )

  test("coerce strips unicode whitespace, not just ASCII — the blank checks downstream count it"):
    // U+3000 IDEOGRAPHIC SPACE is whitespace to `isBlank` but not to `trim`. Stripping it here is
    // what keeps a blank required field reporting REQUIRED_FIELD_MISSING instead of falling
    // through to the constraint and coming back as MUST_BE_NON_EMPTY.
    assertEquals(
      guestForm.coerceField("name", "\u3000", Locale.En),
      Left(List(ValidationError.Field("name", ValidationCode.RequiredFieldMissing)))
    )
    assertEquals(guestForm.coerceField("notes", "\u3000", Locale.En), Right(Json.Null))
    assertEquals(
      guestForm.coerceField("name", "\u3000Ada\u3000", Locale.En),
      Right(Json.fromString("Ada"))
    )

  test("coerce reads a padded boolean — the strip is what parseBoolean relies on"):
    // parseBoolean does no trimming of its own; it only ever sees the stripped value.
    val flag = SchemaFormField("flag", FieldDef.Bool(required = true), Nil)
    assertEquals(flag.coerce(" true ", Locale.En), Right(Json.fromBoolean(true)))
    assertEquals(flag.coerce("\u3000on\u3000", Locale.En), Right(Json.fromBoolean(true)))
    assertEquals(flag.coerce(" no ", Locale.En), Right(Json.fromBoolean(false)))
    assertEquals(
      flag.coerce("  ", Locale.En),
      Left(List(ValidationError.Field("flag", ValidationCode.RequiredFieldMissing)))
    )

  test("coerce rejects invalid lexical numbers and booleans"):
    val quantity =
      SchemaFormField("quantity", FieldDef.Num(required = true, kind = NumberKind.Decimal), Nil)
    val flag = SchemaFormField("flag", FieldDef.Bool(required = true), Nil)

    assertEquals(quantity.coerce("2.5", Locale.En), Right(Json.fromDoubleOrNull(2.5)))
    assertEquals(
      coercionCodes(quantity.coerce("NaN", Locale.En)),
      List("quantity" -> "TYPE_MISMATCH")
    )
    assertEquals(
      coercionCodes(quantity.coerce("Infinity", Locale.En)),
      List("quantity" -> "TYPE_MISMATCH")
    )
    assertEquals(flag.coerce("yes", Locale.En), Right(Json.True))
    assertEquals(coercionCodes(flag.coerce("maybe", Locale.En)), List("flag" -> "TYPE_MISMATCH"))

  test("coerce accepts real calendar dates and rejects malformed or impossible dates"):
    val day = SchemaFormField("day", FieldDef.DateOnly(required = true), Nil)
    val invalidDate = Left(List(ValidationError.Field("day", ValidationCode.InvalidDate)))

    assertEquals(day.coerce("2024-02-29", Locale.En), Right(Json.fromString("2024-02-29")))
    assertEquals(day.coerce("2023-02-29", Locale.En), invalidDate)
    assertEquals(day.coerce("not-a-date", Locale.En), invalidDate)

  test("coerce reads a datetime as app-zone local date and time and rejects epoch numbers"):
    val startsAt = SchemaFormField("startsAt", FieldDef.DateTime(required = true), Nil)

    assertEquals(
      startsAt.coerce("2024-04-24T20:06:40", Locale.En),
      Right(Json.fromLong(1714000000000L))
    )
    assertEquals(
      coercionCodes(startsAt.coerce("1714000000000", Locale.En)),
      List("startsAt" -> "INVALID_DATE_TIME")
    )
    assertEquals(
      coercionCodes(startsAt.coerce("2024-02-30T10:00", Locale.En)),
      List("startsAt" -> "INVALID_DATE_TIME")
    )

  test("coerce parses localized major units and rejects malformed or out-of-range money"):
    val price = SchemaFormField(
      "price",
      FieldDef.Money(required = true, currency = "BRL"),
      List(FieldConstraint.NonNegative)
    )

    assertEquals(price.coerce("19.99", Locale.En), Right(Json.fromLong(1999L)))
    assertEquals(
      coercionCodes(price.coerce("-1", Locale.En)),
      List("price" -> "MUST_BE_NON_NEGATIVE")
    )
    assertEquals(coercionCodes(price.coerce("19,99", Locale.En)), List("price" -> "INVALID_MONEY"))
    assertEquals(
      coercionCodes(price.coerce("1000000000000001", Locale.En)),
      List("price" -> "MONEY_OUT_OF_RANGE")
    )

  test("coerce accepts only declared enum values"):
    val status = SchemaFormField(
      "status",
      FieldDef.Enum(
        required = true,
        enumName = EnumName("Status"),
        values = List("Draft", "Published")
      ),
      Nil
    )

    assertEquals(status.coerce(" Draft ", Locale.En), Right(Json.fromString("Draft")))
    assertEquals(
      coercionCodes(status.coerce("Archived", Locale.En)),
      List("status" -> "INVALID_ENUM_VALUE")
    )

  test("coerce preserves a reference's string wire value after boundary stripping"):
    val owner = SchemaFormField(
      "owner",
      FieldDef.Ref(required = true, entity = EntityName("user")),
      Nil
    )

    assertEquals(owner.coerce(" user-42 ", Locale.En), Right(Json.fromString("user-42")))

  test("no form holds a file field, and a derived form over a StoredFileRef does not compile"):
    val fieldRefusal = intercept[IllegalArgumentException](
      SchemaFormField("document", FieldDef.File(required = true), Nil)
    )
    val entityFormRefusal =
      intercept[IllegalArgumentException](FormSchema[SchemaFormSpec.Attachment])

    assertEquals(
      List(fieldRefusal, entityFormRefusal).map(_.getMessage),
      List.fill(2)("form field 'document' holds a stored file, which no form edits")
    )
    val errors = scala.compiletime.testing.typeCheckErrors("""
      final case class AttachArgs(note: String, document: Option[StoredFileRef])
          derives MarcelCodec
      FormSchema[AttachArgs]
    """)
    assertEquals(
      errors.map(_.message.linesIterator.next()),
      List(
        "No given instance of type marcel.schema.FormField[Option[marcel.entity.StoredFileRef]] was found."
      )
    )

  test("coerce parses JSON values and reports malformed JSON as a type mismatch"):
    val metadata = SchemaFormField("metadata", FieldDef.Json(required = true), Nil)
    val expected = Json.obj(
      "enabled" -> Json.True,
      "tags" -> Json.arr(Json.fromString("new"))
    )

    assertEquals(
      metadata.coerce(" {\"enabled\":true,\"tags\":[\"new\"]} ", Locale.En),
      Right(expected)
    )
    assertEquals(
      metadata.coerce("[1,true]", Locale.En),
      Right(Json.arr(Json.fromInt(1), Json.True))
    )
    assertEquals(metadata.coerce("42", Locale.En), Right(Json.fromInt(42)))
    assertEquals(
      coercionCodes(metadata.coerce("{not-json}", Locale.En)),
      List("metadata" -> "TYPE_MISMATCH")
    )

  test("coerce normalizes and validates constrained string field shapes"):
    val email = SchemaFormField(
      "email",
      FieldDef.Str(required = true),
      List(FieldConstraint.Email)
    )
    val website = SchemaFormField(
      "website",
      FieldDef.Str(required = true),
      List(FieldConstraint.Url)
    )
    val slug = SchemaFormField(
      "slug",
      FieldDef.Str(required = true),
      List(FieldConstraint.Slug)
    )

    assertEquals(
      email.coerce(" ADA@EXAMPLE.COM ", Locale.En),
      Right(Json.fromString("ada@example.com"))
    )
    assertEquals(
      coercionCodes(email.coerce("not-email", Locale.En)),
      List("email" -> "INVALID_EMAIL")
    )
    assertEquals(
      website.coerce(" https://Example.com/products ", Locale.En),
      Right(Json.fromString("https://Example.com/products"))
    )
    assertEquals(
      coercionCodes(website.coerce("example.com", Locale.En)),
      List("website" -> "INVALID_URL")
    )
    assertEquals(slug.coerce(" product-1 ", Locale.En), Right(Json.fromString("product-1")))
    assertEquals(coercionCodes(slug.coerce("Product", Locale.En)), List("slug" -> "INVALID_SLUG"))

  test("generic type mismatches carry expected type as structured message data"):
    val cases = List(
      (
        SchemaFormField("value", FieldDef.Num(required = true, kind = NumberKind.Decimal), Nil),
        "not-number",
        "number"
      ),
      (SchemaFormField("value", FieldDef.Bool(required = true), Nil), "maybe", "boolean"),
      (SchemaFormField("value", FieldDef.Json(required = true), Nil), "{not-json}", "json")
    )

    cases.foreach { case (field, raw, expectedType) =>
      field
        .coerce(raw, Locale.En)
        .left
        .toOption
        .getOrElse(fail(s"expected $expectedType mismatch")) match
        case List(error: ValidationError.Field) =>
          assertEquals(error.code.value, "TYPE_MISMATCH", expectedType)
          assertEquals(error.message.args, Map.empty, expectedType)
        case errors => fail(s"expected one field error for $expectedType, got: $errors")
    }

  test("a whole-form coerce trims every submitted field"):
    assertEquals(
      guestForm.coerce(
        Map("name" -> " Ada ", "email" -> " ADA@x.com ", "notes" -> " vip ", "partySize" -> " 2 "),
        Locale.En
      ),
      Right(
        Map(
          "name" -> Json.fromString("Ada"),
          "email" -> Json.fromString("ada@x.com"),
          "notes" -> Json.fromString("vip"),
          "partySize" -> Json.fromDoubleOrNull(2.0)
        )
      )
    )

  test("a blank required field fails the whole-form coerce as missing"):
    assertEquals(
      codesOf(
        guestForm
          .coerce(Map("name" -> " ", "email" -> "ada@x.com", "partySize" -> "2"), Locale.En)
          .left
          .getOrElse(Nil)
      ),
      List("name" -> "REQUIRED_FIELD_MISSING")
    )

  test("LocalTime FormField uses strict string wire storage and distinct time metadata"):
    val field = summon[FormField[LocalTime]]
    assertEquals(field.fieldDef(required = true), FieldDef.Str(required = true, default = None))
    assertEquals(field.constraints, List(FieldConstraint.LocalTime))
    assertEquals(field.draft(LocalTime.of(9, 30), Locale.En), FieldDraft.Text("09:30"))

    val optionalField = summon[FormField[Option[LocalTime]]]
    assertEquals(
      optionalField.fieldDef(required = true),
      FieldDef.Str(required = false, default = None)
    )
    assertEquals(optionalField.constraints, List(FieldConstraint.LocalTime))

  test("YearMonth FormField stores and drafts an ISO month string"):
    val field = summon[FormField[YearMonth]]
    assertEquals(field.fieldDef(required = true), FieldDef.Str(required = true, default = None))
    assertEquals(field.constraints, List(FieldConstraint.YearMonth))
    assertEquals(field.draft(YearMonth.of(2026, 5), Locale.En), FieldDraft.Text("2026-05"))

  test("LocalTimeWire uses a strict native-control formatter grammar"):
    assertEquals(LocalTimeWire.parse("00:00"), Some(LocalTime.MIDNIGHT))
    assertEquals(LocalTimeWire.parse("23:59:58"), Some(LocalTime.of(23, 59, 58)))
    assertEquals(
      LocalTimeWire.parse("09:30:45.123456789"),
      Some(LocalTime.of(9, 30, 45, 123456789))
    )
    List(
      "9:30",
      "09:3",
      "09:30:",
      "09:30.5",
      "09:30:45.",
      "09:30:45.1234567890",
      "24:00",
      "09:60",
      " 09:30 ",
      "09:30Z"
    ).foreach(raw => assertEquals(LocalTimeWire.parse(raw), None, raw))
    assertEquals(LocalTimeWire.format(LocalTime.of(9, 30)), "09:30")
    assertEquals(LocalTimeWire.format(LocalTime.of(9, 30, 45, 120000000)), "09:30:45.120")

  test("LocalTime constraint is the single source of a string field's time input kind"):
    val timeField = SchemaFormField(
      "startsAt",
      FieldDef.Str(required = true),
      List(FieldConstraint.LocalTime)
    )
    val ordinaryString = timeField.copy(constraints = Nil)
    val nonString =
      timeField.copy(fieldDef = FieldDef.Num(required = true, kind = NumberKind.Decimal))

    assertEquals(timeField.inputKind, FormInputKind.Time)
    assertEquals(ordinaryString.inputKind, FormInputKind.Text)
    assertEquals(nonString.inputKind, FormInputKind.Number)

  test("inputKind maps every persisted FieldDef shape to its form control"):
    val inputKinds = List(
      FieldDef.Str(required = true) -> FormInputKind.Text,
      FieldDef.Num(required = true, kind = NumberKind.Decimal) -> FormInputKind.Number,
      FieldDef.Bool(required = true) -> FormInputKind.Checkbox,
      FieldDef.DateOnly(required = true) -> FormInputKind.Date,
      FieldDef.DateTime(required = true) -> FormInputKind.DateTime,
      FieldDef.Money(required = true, currency = "BRL") -> FormInputKind.Money,
      FieldDef.Duration(required = true) -> FormInputKind.Duration,
      FieldDef.Enum(
        required = true,
        enumName = EnumName("Status"),
        values = List("Draft")
      ) -> FormInputKind.Select,
      FieldDef.Ref(required = true, entity = EntityName("user")) -> FormInputKind.Ref,
      FieldDef.Json(required = true) -> FormInputKind.JsonText
    )

    inputKinds.foreach { case (fieldDef, expectedKind) =>
      assertEquals(SchemaFormField("field", fieldDef, Nil).inputKind, expectedKind, fieldDef)
    }

  test("SchemaForm and SchemaFormField retain case-class copy and pattern matching"):
    val copied = guestForm.copy(entity = guestForm.entity.copy(name = EntityName("copiedGuest")))
    val SchemaForm(copiedEntity) = copied
    val SchemaFormField(fieldName, fieldDef, constraints) = copied.fields.head

    assertEquals(copiedEntity.name, EntityName("copiedGuest"))
    assertEquals(fieldName, copied.fields.head.name)
    assertEquals(fieldDef, copied.fields.head.fieldDef)
    assertEquals(constraints, copied.fields.head.constraints)

  test("derived LocalTime command forms carry Time input kinds and decode strict ISO values"):
    val form = FormSchema[ScheduleArgs]
    assertEquals(form.field("startsAt").map(_.inputKind), Some(FormInputKind.Time))
    assertEquals(form.field("endsAt").map(_.inputKind), Some(FormInputKind.Time))
    assertEquals(form.field("startsAt").map(_.required), Some(true))
    assertEquals(form.field("endsAt").map(_.required), Some(false))

    assertEquals(
      summon[FormSchema[ScheduleArgs]]
        .parse(Map("startsAt" -> "09:30:45", "endsAt" -> "18:15"), Locale.En),
      Right(ScheduleArgs(LocalTime.of(9, 30, 45), Some(LocalTime.of(18, 15))))
    )

  test("LocalTime form coercion canonicalizes ISO time and rejects non-ISO input at the field"):
    val field = FormSchema[ScheduleArgs].field("startsAt").get
    assertEquals(field.coerce("09:30:00", Locale.En), Right(Json.fromString("09:30")))
    assertEquals(
      field.coerce("9:30", Locale.En).left.toOption.get.map(_.code.value),
      List("INVALID_TIME")
    )
    assertEquals(
      field.coerce("24:00", Locale.En).left.toOption.get.map(_.code.value),
      List("INVALID_TIME")
    )

  test("MoneyCents command forms keep Money metadata and decode localized money"):
    val form = FormSchema[PriceArgs]
    assertEquals(form.field("price").map(_.inputKind), Some(FormInputKind.Money))
    assertEquals(form.field("price").flatMap(_.currency), Some("BRL"))
    assertEquals(
      summon[FormSchema[PriceArgs]].parse(Map("price" -> "12.34"), Locale.En),
      Right(PriceArgs(MoneyCents.unsafe["BRL"](1234L)))
    )

  test("a decode failure after coercion keeps the decoder's reason as operator detail"):
    val refusing = FormSchema.Impl[PriceArgs](
      FormSchema[PriceArgs],
      Decoder.failedWithMessage("price is not accepted"),
      MarcelValidator.none
    )
    val invalid = ValidationCode.InvalidForm
    assertEquals(
      refusing.parse(Map("price" -> "12.34"), Locale.En),
      Left(
        List(
          ValidationError.Form(
            invalid,
            invalid.message,
            Some("DecodingFailure at : price is not accepted")
          )
        )
      )
    )

  // SchemaFormField.defaultValue — the JSON literal each FieldDef default becomes

  private def field(fieldDef: FieldDef): SchemaFormField =
    SchemaFormField("f", fieldDef, Nil)

  test("a Str default becomes a JSON string"):
    assertEquals(
      field(FieldDef.Str(required = true, default = Some("draft"))).defaultValue,
      Some(Json.fromString("draft"))
    )

  test("a Num default becomes a JSON number"):
    assertEquals(
      field(
        FieldDef.Num(required = true, kind = NumberKind.Decimal, default = Some(2.5))
      ).defaultValue,
      Some(Json.fromDoubleOrNull(2.5))
    )

  test("a Bool default becomes a JSON boolean"):
    assertEquals(
      field(FieldDef.Bool(required = true, default = Some(false))).defaultValue,
      Some(Json.False)
    )

  test("a DateOnly default stays the calendar string"):
    assertEquals(
      field(FieldDef.DateOnly(required = true, default = Some("2026-08-10"))).defaultValue,
      Some(Json.fromString("2026-08-10"))
    )

  test("a DateTime default becomes a JSON long, not a double"):
    assertEquals(
      field(FieldDef.DateTime(required = true, default = Some(1_754_784_000_000L))).defaultValue,
      Some(Json.fromLong(1_754_784_000_000L))
    )

  test("a Money default becomes a JSON long of cents"):
    assertEquals(
      field(FieldDef.Money(required = true, currency = "BRL", default = Some(1999L))).defaultValue,
      Some(Json.fromLong(1999L))
    )

  test("an Enum default becomes the case-name string"):
    assertEquals(
      field(
        FieldDef.Enum(
          required = true,
          enumName = EnumName("DocStatus"),
          values = List("draft", "sent"),
          default = Some("draft")
        )
      ).defaultValue,
      Some(Json.fromString("draft"))
    )

  test("a field with no configured default has no default value"):
    assertEquals(field(FieldDef.Str(required = true, default = None)).defaultValue, None)

  test("a Ref field never has a default, since it cannot carry one"):
    assertEquals(
      field(FieldDef.Ref(required = true, entity = EntityName("guest"))).defaultValue,
      None
    )

  test("a Json field never has a default"):
    assertEquals(field(FieldDef.Json(required = true)).defaultValue, None)

  test("a non-finite Num default is no default, as in projection and the writer"):
    assertEquals(
      field(
        FieldDef.Num(required = true, kind = NumberKind.Decimal, default = Some(Double.NaN))
      ).defaultValue,
      None
    )

  test("a required field carrying a default is not reported missing by the whole-map validate"):
    val withDefault = SchemaForm(
      SchemaEntityDoc(
        name = EntityName("doc"),
        version = Version(1),
        fields = Map("status" -> FieldDef.Str(required = true, default = Some("draft")))
      )
    )
    assertEquals(withDefault.validate(Map.empty), Nil)

  test("SchemaForm.from returns the requested entity and rejects an unknown entity"):
    val schema = SchemaDoc(
      entities = List(guestForm.entity),
      commands = Nil,
      secrets = Nil
    )

    assertEquals(
      SchemaForm.from(schema, EntityName("guest")).map(_.entity),
      Right(guestForm.entity)
    )
    assertEquals(
      SchemaForm.from(schema, EntityName("missing")),
      Left("unknown entity: missing")
    )

  // FormHandle.withErrors / clearErrors — the Field-vs-Form partition

  private final case class GuestArgs(name: String, email: String)

  private val filledHandle: FormHandle[GuestArgs] =
    new FormHandle[GuestArgs](
      locale = Locale.En,
      edits = Map("name" -> "Ada", "email" -> "ada@example.com"),
      submitting = true
    )

  test("withErrors routes field errors into the per-field map"):
    val nameError = ValidationError.Field("name", ValidationCode.MustBeNonEmpty)
    val handle = filledHandle.withErrors(List(nameError))
    assertEquals(handle.errors, Map("name" -> List(nameError)))
    assertEquals(handle.formErrors, Nil)

  test("withErrors routes form errors into the form-level list"):
    val formError = ValidationError.Form(ValidationCode.InvalidForm)
    val handle = filledHandle.withErrors(List(formError))
    assertEquals(handle.errors, Map.empty[String, List[ValidationError]])
    assertEquals(handle.formErrors, List(formError))

  test("withErrors groups several errors on the same field, preserving their order"):
    val first = ValidationError.Field("email", ValidationCode.MustBeNonEmpty)
    val second = ValidationError.Field("email", ValidationCode.InvalidEmail)
    assertEquals(
      filledHandle.withErrors(List(first, second)).errorsOf("email"),
      List(first, second)
    )

  test("withErrors splits a mixed list into both buckets in one pass"):
    val fieldError = ValidationError.Field("name", ValidationCode.MustBeNonEmpty)
    val formError = ValidationError.Form(ValidationCode.InvalidForm)
    val handle = filledHandle.withErrors(List(fieldError, formError))
    assertEquals(handle.errors, Map("name" -> List(fieldError)))
    assertEquals(handle.formErrors, List(formError))

  test("withErrors REPLACES the previous errors instead of merging them"):
    val stale = ValidationError.Field("name", ValidationCode.MustBeNonEmpty)
    val fresh = ValidationError.Field("email", ValidationCode.InvalidEmail)
    val handle = filledHandle.withErrors(List(stale)).withErrors(List(fresh))
    assertEquals(handle.errors, Map("email" -> List(fresh)))
    assertEquals(handle.errorsOf("name"), Nil)

  test("withErrors with an empty list clears both buckets"):
    val handle = filledHandle
      .withErrors(List(ValidationError.Field("name", ValidationCode.MustBeNonEmpty)))
      .withErrors(Nil)
    assertEquals(handle.errors, Map.empty[String, List[ValidationError]])
    assertEquals(handle.formErrors, Nil)

  test("withErrors leaves the edits and submitting flag untouched"):
    val handle = filledHandle.withErrors(List(ValidationError.Form(ValidationCode.InvalidForm)))
    assertEquals(handle.edits, filledHandle.edits)
    assertEquals(handle.submitting, true)

  test("clearErrors empties both error buckets"):
    val handle = filledHandle
      .withErrors(
        List(
          ValidationError.Field("name", ValidationCode.MustBeNonEmpty),
          ValidationError.Form(ValidationCode.InvalidForm)
        )
      )
      .clearErrors
    assertEquals(handle.errors, Map.empty[String, List[ValidationError]])
    assertEquals(handle.formErrors, Nil)

  test("clearErrors keeps what the user typed — that is what separates it from reset"):
    val handle = filledHandle
      .withErrors(List(ValidationError.Field("name", ValidationCode.MustBeNonEmpty)))
      .clearErrors
    assertEquals(handle.edits, filledHandle.edits)
    assertEquals(handle.submitting, true)
    assertEquals(handle.reset.edits, Map.empty[String, String])
    assertEquals(handle.reset.submitting, false)

  test("clearErrors on a clean handle is a no-op"):
    assertEquals(filledHandle.clearErrors, filledHandle)

  private final case class ContactArgs(
      backupEmail: Option[Email],
      phone: Option[PhoneNumber],
      website: UrlString
  ) derives MarcelCodec

  private given contactSchema: FormSchema[ContactArgs] =
    FormSchema.Impl[ContactArgs](
      FormSchema.fromProduct[ContactArgs].form,
      summon[Decoder[ContactArgs]],
      MarcelValidator(args =>
        if args.backupEmail.isEmpty && args.phone.isEmpty then
          List(ValidationError.Field("backupEmail", ValidationCode.MustBeNonEmpty))
        else Nil
      )
    )

  test("validateField reports only the checked text or phone draft's own coercion failure"):
    val drafted = FormHandle[ContactArgs](Locale.En)
      .setDraft("backupEmail", "Bia@")
      .setDraft("phone", "1234")
      .setDraft("website", "")
    assertEquals(
      drafted.validateField("backupEmail").errors,
      Map("backupEmail" -> List(ValidationError.Field("backupEmail", ValidationCode.InvalidEmail)))
    )
    assertEquals(
      drafted.validateField("phone").errors,
      Map("phone" -> List(ValidationError.Field("phone", ValidationCode.InvalidPhone)))
    )
    assertEquals(
      drafted.validateField("website").errors,
      Map("website" -> List(ValidationError.Field("website", ValidationCode.RequiredFieldMissing)))
    )
    assertEquals(
      drafted.setDraft("phone", "").validateField("phone").errors,
      Map.empty[String, List[ValidationError]]
    )

  test("validateField keeps record feedback on a valid text field while a sibling is invalid"):
    val recordError = ValidationError.Field("backupEmail", ValidationCode.MustBeNonEmpty)
    val rejected =
      FormHandle[ContactArgs](Locale.En).setDraft("website", "https://marcel.dev").validate
    assertEquals(rejected.errors, Map("backupEmail" -> List(recordError)))
    val retained = rejected
      .setDraft("website", "marcel.dev")
      .validateField("website")
      .validateField("backupEmail")
    assertEquals(
      retained.errors,
      Map(
        "backupEmail" -> List(recordError),
        "website" -> List(ValidationError.Field("website", ValidationCode.InvalidUrl))
      )
    )

  test("a derived enum FormField carries the enum's simple type name and its case names"):
    assertEquals(
      summon[FormField[SpecDocStatus]].fieldDef(required = true),
      FieldDef.Enum(
        required = true,
        enumName = EnumName("SpecDocStatus"),
        values = List("Draft", "Sent"),
        default = None
      )
    )

  test("an enum field round-trips through the schema wire codec, enum name included"):
    import SchemaWireCodecs.given
    import io.circe.syntax.*
    val fieldDef: FieldDef =
      FieldDef.Enum(
        required = false,
        enumName = EnumName("SpecDocStatus"),
        values = List("Draft", "Sent"),
        default = Some("Draft")
      )
    assertEquals(fieldDef.asJson.hcursor.get[String]("enumName"), Right("SpecDocStatus"))
    assertEquals(fieldDef.asJson.as[FieldDef], Right(fieldDef))

  test("a file field round-trips through the schema wire codec as kind file"):
    import SchemaWireCodecs.given
    import io.circe.syntax.*
    val fieldDef: FieldDef = FieldDef.File(required = false)
    assertEquals(fieldDef.asJson, Json.obj("kind" -> "file".asJson, "required" -> false.asJson))
    assertEquals(fieldDef.asJson.as[FieldDef], Right(fieldDef))

  test("a duration field round-trips through the schema wire codec as kind duration"):
    import SchemaWireCodecs.given
    import io.circe.syntax.*
    val fieldDef: FieldDef = FieldDef.Duration(required = true, default = Some(5_400_000L))
    assertEquals(
      fieldDef.asJson,
      Json.obj(
        "kind" -> "duration".asJson,
        "required" -> true.asJson,
        "default" -> 5_400_000L.asJson
      )
    )
    assertEquals(fieldDef.asJson.as[FieldDef], Right(fieldDef))

  test("the LocalTime form constraint round-trips through schema metadata"):
    import SchemaWireCodecs.given
    import io.circe.syntax.*
    val constraint = FieldConstraint.LocalTime
    assertEquals(constraint.asJson.hcursor.get[String]("kind"), Right("localTime"))
    assertEquals(constraint.asJson.as[FieldConstraint], Right(constraint))

  test("interval fields round-trip through the schema wire codec with their defaults"):
    import SchemaWireCodecs.given
    import io.circe.syntax.*
    val slot = built(
      DateTimeInterval.exclusive(
        Instant.ofEpochMilli(1777896000000L),
        Instant.ofEpochMilli(1777899600000L)
      )
    )
    val season =
      built(MonthInterval.Inclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 3)))
    val stay =
      built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
    val hours = built(TimeOfDayInterval.exclusive(LocalTime.of(22, 0), LocalTime.of(2, 0)))
    val fieldDefs: List[FieldDef] = List(
      FieldDef.DateTimeInterval(required = true, default = Some(slot)),
      FieldDef.DateInterval(required = false, IntervalEnd.Inclusive, default = Some(stay)),
      FieldDef.MonthInterval(required = true, IntervalEnd.Inclusive, default = Some(season)),
      FieldDef.TimeOfDayInterval(required = false, default = Some(hours)),
      FieldDef.DateInterval(required = true, IntervalEnd.Exclusive)
    )
    assertEquals(
      fieldDefs.map(_.asJson),
      List(
        Json.obj(
          "kind" -> Json.fromString("datetimeInterval"),
          "required" -> Json.True,
          "default" -> Json.obj(
            "start" -> Json.fromLong(1777896000000L),
            "end" -> Json.fromLong(1777899600000L)
          )
        ),
        Json.obj(
          "kind" -> Json.fromString("dateInterval"),
          "required" -> Json.False,
          "default" -> Json.obj(
            "start" -> Json.fromString("2026-11-01"),
            "end" -> Json.fromString("2026-11-04")
          ),
          "end" -> Json.fromString("inclusive")
        ),
        Json.obj(
          "kind" -> Json.fromString("monthInterval"),
          "required" -> Json.True,
          "default" -> Json.obj(
            "start" -> Json.fromString("2026-01"),
            "end" -> Json.fromString("2026-04")
          ),
          "end" -> Json.fromString("inclusive")
        ),
        Json.obj(
          "kind" -> Json.fromString("timeOfDayInterval"),
          "required" -> Json.False,
          "default" -> Json.obj(
            "start" -> Json.fromString("22:00"),
            "end" -> Json.fromString("02:00")
          )
        ),
        Json.obj(
          "kind" -> Json.fromString("dateInterval"),
          "required" -> Json.True,
          "default" -> Json.Null,
          "end" -> Json.fromString("exclusive")
        )
      )
    )
    assertEquals(fieldDefs.map(_.asJson.as[FieldDef]), fieldDefs.map(Right(_)))

  test("the schema wire codec rejects a framework 81 date or month interval without its end"):
    import SchemaWireCodecs.given
    val framework81 = List(
      """{"kind":"dateInterval","required":true,"default":null}""",
      """{"kind":"monthInterval","required":false,"default":{"start":"2026-01","end":"2026-04"}}"""
    )
    assertEquals(
      framework81.map(wire =>
        io.circe.parser.decode[FieldDef](wire).left.map {
          case failure: io.circe.DecodingFailure => failure.pathToRootString
          case other => Some(other.getMessage)
        }
      ),
      List(Left(Some(".end")), Left(Some(".end")))
    )

  test("the schema wire codec rejects an inverted interval default"):
    import SchemaWireCodecs.given
    val inverted = Json.obj(
      "kind" -> Json.fromString("dateInterval"),
      "required" -> Json.True,
      "end" -> Json.fromString("exclusive"),
      "default" -> Json.obj(
        "start" -> Json.fromString("2026-11-04"),
        "end" -> Json.fromString("2026-11-01")
      )
    )
    assertEquals(
      inverted.as[FieldDef].left.map(_.message),
      Left(IntervalError.EndNotAfterStart.code.value)
    )

  test("one raw text for an interval field is a type mismatch, blank or not"):
    val form = SchemaForm(
      SchemaEntityDoc(
        name = EntityName("Booking"),
        version = Version(1),
        fields = Map("stay" -> FieldDef.DateInterval(required = true, IntervalEnd.Inclusive))
      )
    )
    val mismatch = Left(List(ValidationError.Field("stay", ValidationCode.TypeMismatch)))
    assertEquals(
      form.coerceField("stay", """{"start":"2026-11-01","end":"2026-11-04"}""", Locale.En),
      mismatch
    )
    assertEquals(form.coerceField("stay", "", Locale.En), mismatch)
    assertEquals(
      form.coerce(Map("stay.start" -> "2026-11-01", "stay.last" -> "2026-11-04"), Locale.En),
      Right(
        Map(
          "stay" -> Json.obj(
            "start" -> Json.fromString("2026-11-01"),
            "end" -> Json.fromString("2026-11-05")
          )
        )
      )
    )

  test("a form rejects a field name that reads as another field's interval end"):
    val error = intercept[IllegalArgumentException](
      SchemaForm(
        SchemaEntityDoc(
          name = EntityName("Booking"),
          version = Version(1),
          fields = Map(
            "stay" -> FieldDef.DateInterval(required = true, IntervalEnd.Exclusive),
            "stay.start" -> FieldDef.Str(required = false)
          )
        )
      )
    )
    assertEquals(
      error.getMessage,
      "requirement failed: A form field name cannot end in .start, .end or .last; those keys name interval ends"
    )

enum SpecDocStatus derives EnumCodec:
  case Draft, Sent

object SchemaFormSpec:
  final case class Attachment(
      id: RefTo[Attachment],
      createdAt: Instant,
      updatedAt: Instant,
      document: StoredFileRef
  ) extends Entity[Attachment] derives MarcelCodec, MarcelEntity
