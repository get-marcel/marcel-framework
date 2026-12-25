package marcel.test

import io.circe.{Encoder, Json}
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.i18n.Locale
import munit.FunSuite

class NumberCoercionSpec extends FunSuite:
  final case class Numbers(count: Int, serial: Long, optional: Option[Double]) derives MarcelCodec
  private val required =
    SchemaFormField("number", FieldDef.Num(required = true, kind = NumberKind.Decimal), Nil)
  private val optional =
    SchemaFormField("number", FieldDef.Num(required = false, kind = NumberKind.Decimal), Nil)

  test("coercion constructs exact integer JSON before existing numeric codecs"):
    assertEquals(
      required.coerce("9007199254740993", Locale.PtBr).map(_.noSpaces),
      Right("9007199254740993")
    )
    assertEquals(
      required.coerce("2147483647", Locale.PtBr).map(_.as[Int]),
      Right(Right(2147483647))
    )
    val form = FormHandle[Numbers](Locale.PtBr)
      .setValue(_.count, 2147483647)
      .setValue(_.serial, 9007199254740993L)
      .setDraft(_.optional, "1.25e1")
    assertEquals(form.parse, Right(Numbers(2147483647, 9007199254740993L, Some(12.5))))
    assertEquals(
      form.parse.map(summon[Encoder[Numbers]].apply(_).noSpaces),
      Right("{\"count\":2147483647,\"serial\":9007199254740993,\"optional\":12.5}")
    )

  test("finite decimal exponent and legacy spellings retain decoded numeric semantics"):
    val values = List(
      "2.5" -> 2.5,
      "1e2" -> 100.0,
      "-3.125e-2" -> -0.03125,
      " 2.5 " -> 2.5,
      "1e-400" -> 0.0,
      "+2" -> 2.0,
      ".5" -> 0.5,
      "1." -> 1.0,
      "01" -> 1.0,
      "0x1.0p0" -> 1.0
    )
    values.foreach { case (raw, expected) =>
      assertEquals(
        required.coerce(raw, Locale.PtBr).flatMap(_.as[Double].left.map(_ => Nil)),
        Right(expected),
        raw
      )
    }
    val negativeZero = required.coerce("-0", Locale.PtBr).toOption.get.as[Double].toOption.get
    assertEquals(java.lang.Double.doubleToRawLongBits(negativeZero), Long.MinValue)

  test("required optional and nonfinite numeric failures remain structured"):
    assertEquals(optional.coerce("", Locale.PtBr), Right(Json.Null))
    assertEquals(
      required.coerce("", Locale.PtBr).left.map(_.map(_.code.value)),
      Left(List("REQUIRED_FIELD_MISSING"))
    )
    List("NaN", "Infinity", "-Infinity", "1e309", "not-number", "2,5", "1e").foreach { raw =>
      assertEquals(
        required.coerce(raw, Locale.PtBr).left.map(_.map(_.code.value)),
        Left(List("TYPE_MISMATCH")),
        raw
      )
    }

  test("finite underflow retains typed integer zero while large integers stay exact"):
    val json = required.coerce("1e-400", Locale.PtBr)
    assertEquals(json, Right(Json.fromInt(0)))
    assertEquals(json.map(_.as[Int]), Right(Right(0)))
    assertEquals(json.map(_.as[Long]), Right(Right(0L)))
    assertEquals(json.map(_.as[Double]), Right(Right(0.0)))
    val form = FormHandle[Numbers](Locale.PtBr)
      .setDraft(_.count, "1e-400")
      .setDraft(_.serial, "1e-400")
      .setDraft(_.optional, "1e-400")
    assertEquals(form.parse, Right(Numbers(0, 0L, Some(0.0))))
    assertEquals(
      form
        .setValue(_.count, 2147483647)
        .setValue(_.serial, 9007199254740993L)
        .parse
        .map(summon[Encoder[Numbers]].apply),
      Right(
        Json.obj(
          "count" -> Json.fromInt(2147483647),
          "serial" -> Json.fromLong(9007199254740993L),
          "optional" -> Json.fromInt(0)
        )
      )
    )

  test("integer fields reject fractions with their own code while decimals accept them"):
    val integer =
      SchemaFormField("count", FieldDef.Num(required = true, kind = NumberKind.Integer), Nil)
    assertEquals(
      integer.coerce("1.5", Locale.PtBr).left.map(_.map(_.code.value)),
      Left(List("MUST_BE_WHOLE_NUMBER"))
    )
    assertEquals(integer.coerce("1e2", Locale.PtBr).map(_.as[Int]), Right(Right(100)))
    assertEquals(required.coerce("1.5", Locale.PtBr).map(_.as[Double]), Right(Right(1.5)))
    val bounded = SchemaFormField(
      "rating",
      FieldDef.Num(required = true, kind = NumberKind.Integer),
      List(FieldConstraint.Between(1, 5))
    )
    assertEquals(
      bounded.coerce("1.5", Locale.PtBr).left.map(_.map(_.code.value)),
      Left(List("MUST_BE_WHOLE_NUMBER"))
    )
    assertEquals(
      bounded.coerce("6", Locale.PtBr).left.map(_.map(_.code.value)),
      Left(List("MUST_BE_BETWEEN"))
    )
    assertEquals(
      FormHandle[Numbers](Locale.PtBr)
        .setDraft(_.count, "1.5")
        .setValue(_.serial, 1L)
        .parse
        .left
        .map(_.map(_.code.value)),
      Left(List("MUST_BE_WHOLE_NUMBER"))
    )

  test("number drafts parse empty as absence and finite text as exact values"):
    assertEquals(NumberDraft.empty.parse(), Right(None))
    assertEquals(NumberDraft.Raw("  ").parse(), Right(None))
    assertEquals(NumberDraft.Raw(" 42 ").parse(), Right(Some(BigDecimal(42))))
    assertEquals(NumberDraft.Raw("-3.25").parse(), Right(Some(BigDecimal("-3.25"))))
    assertEquals(
      NumberDraft.Raw("9007199254740993").parse(),
      Right(Some(BigDecimal("9007199254740993")))
    )
    assertEquals(NumberDraft.Raw("1e-400").parse(), Right(Some(BigDecimal(0))))
    List("NaN", "Infinity", "1e309", "2,5", "abc").foreach { raw =>
      assertEquals(NumberDraft.Raw(raw).parse(), Left(NumberInputError.Invalid), raw)
    }

  test("native bad input stays invalid while its wire text is empty"):
    val badInput = NumberDraft.fromNative("", hasBadInput = true)
    assertEquals(badInput, NumberDraft.NativeBadInput)
    assertEquals(badInput.raw, "")
    assertEquals(badInput.hasBadInput, true)
    assertEquals(badInput.parse(), Left(NumberInputError.Invalid))
    val typed = NumberDraft.fromNative("7", hasBadInput = false)
    assertEquals(typed, NumberDraft.Raw("7"))
    assertEquals(typed.hasBadInput, false)
    assertEquals(typed.parse(), Right(Some(BigDecimal(7))))

  test("number drafts render stored values as their editing text"):
    assertEquals(NumberDraft.fromValue(None), NumberDraft.empty)
    assertEquals(NumberDraft.fromValue(Some(BigDecimal("2.50"))).raw, "2.50")
    assertEquals(NumberDraft.fromValue(Some(BigDecimal(-12))).parse(), Right(Some(BigDecimal(-12))))

  test("a native validation pass keeps bad input and the typed spelling of an equal value"):
    assertEquals(
      NumberDraft.NativeBadInput.onValidation(NumberDraft.empty),
      NumberDraft.NativeBadInput
    )
    assertEquals(
      NumberDraft.Raw("1.50").onValidation(NumberDraft.Raw("1.5")),
      NumberDraft.Raw("1.50")
    )
    assertEquals(NumberDraft.Raw("1").onValidation(NumberDraft.Raw("2")), NumberDraft.Raw("2"))
    assertEquals(
      NumberDraft.empty.onValidation(NumberDraft.NativeBadInput),
      NumberDraft.NativeBadInput
    )

  test("blur validation reports native bad input and schema number rules"):
    val form = FormHandle[Numbers](Locale.PtBr).setValue(_.serial, 1L)
    val badInput = form
      .setNativeDraft(DraftKey.Whole("count"), "", hasBadInput = true)
      .validateField("count")
    assertEquals(badInput.errorsOf("count").map(_.code.value), List("INVALID_NUMBER"))
    val fraction = form.setDraft(_.count, "1.5").validateField("count")
    assertEquals(fraction.errorsOf("count").map(_.code.value), List("MUST_BE_WHOLE_NUMBER"))
    val text = form.setDraft(_.count, "abc").validateField("count")
    assertEquals(text.errorsOf("count").map(_.code.value), List("TYPE_MISMATCH"))
    assertEquals(fraction.setDraft(_.count, "3").validateField("count").errorsOf("count"), Nil)

  test("submitting native bad input reports one invalid number for that field"):
    val submitted = FormHandle[Numbers](Locale.PtBr)
      .setValue(_.count, 2)
      .setValue(_.serial, 1L)
      .setNativeDraft(DraftKey.Whole("optional"), "", hasBadInput = true)
      .parse
    assertEquals(
      submitted.left.map(_.map(error => error.code.value)),
      Left(List("INVALID_NUMBER"))
    )
    assertEquals(
      submitted.left.map(_.collect { case ValidationError.Field(field, _, _) => field }),
      Left(List("optional"))
    )
