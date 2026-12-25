package marcel.test

import marcel.i18n.Locale

import io.circe.{Decoder, Encoder, Json}
import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import munit.FunSuite

/** The phone primitive: one canonical spelling, and a field declared as a phone that cannot hold
  * something which is not one.
  *
  * The defect this closes is NEW-4 of the M19 audit: the contract said `format: phone`, the CLI
  * turned that into `LengthString[8,20]`, and `"abcdefgh"` was a perfectly good telephone number
  * all the way to the handler.
  */
class PhoneNumberSpec extends FunSuite:

  test("a number keeps its digits and loses every separator a person types"):
    assertEquals(PhoneNumber.parse("(11) 98765-4321").map(_.value), Right("11987654321"))
    assertEquals(PhoneNumber.parse("11 98765 4321").map(_.value), Right("11987654321"))
    assertEquals(PhoneNumber.parse("11.98765.4321").map(_.value), Right("11987654321"))
    assertEquals(PhoneNumber.parse("  11987654321  ").map(_.value), Right("11987654321"))

  test("two spellings of the same number are the same value"):
    assertEquals(PhoneNumber.parse("(11) 98765-4321"), PhoneNumber.parse("11987654321"))

  test("a country prefix is kept, because it changes which number this is"):
    assertEquals(PhoneNumber.parse("+55 11 98765-4321").map(_.value), Right("+5511987654321"))
    assertNotEquals(PhoneNumber.parse("+5511987654321"), PhoneNumber.parse("5511987654321"))
    assertEquals(PhoneNumber.parse("+55 11 98765-4321").map(_.digits), Right("5511987654321"))

  test("letters are not a phone number, which is the whole point"):
    assertEquals(PhoneNumber.parse("abcdefgh"), Left(PhoneNumberError.InvalidFormat))
    assertEquals(PhoneNumber.parse("11 9876-abcd"), Left(PhoneNumberError.InvalidFormat))
    assertEquals(PhoneNumber.parse(""), Left(PhoneNumberError.InvalidFormat))
    assertEquals(PhoneNumber.parse("   "), Left(PhoneNumberError.InvalidFormat))

  test("parse exposes a typed error whose boundary code is stable"):
    val error: PhoneNumberError = PhoneNumberError.InvalidFormat
    assertEquals(PhoneNumber.parse("not a number"), Left(error))
    assertEquals(error.code, PhoneNumber.Code)

  test("only ASCII digits count, so one canonical form cannot have two spellings"):
    // Char.isDigit is true for fullwidth and Arabic-Indic digits. Accepting them would make
    // "１１９８７６５４３２１" a canonical number that never equals the one the same person
    // typed on another keyboard.
    assertEquals(PhoneNumber.parse("１１９８７６５４３２１"), Left(PhoneNumberError.InvalidFormat))
    assertEquals(PhoneNumber.parse("١١٩٨٧٦٥٤٣٢١"), Left(PhoneNumberError.InvalidFormat))
    assertEquals(PhoneNumber.parse("1198765432١"), Left(PhoneNumberError.InvalidFormat))

  test("the length band is E.164's: eight digits to fifteen"):
    assertEquals(PhoneNumber.parse("1234567"), Left(PhoneNumberError.InvalidFormat))
    assertEquals(PhoneNumber.parse("12345678").map(_.value), Right("12345678"))
    assertEquals(PhoneNumber.parse("123456789012345").map(_.value), Right("123456789012345"))
    assertEquals(PhoneNumber.parse("1234567890123456"), Left(PhoneNumberError.InvalidFormat))

  test("unsafe throws on the value parse refuses"):
    assertEquals(PhoneNumber.unsafe("(11) 98765-4321").value, "11987654321")
    val error = intercept[IllegalArgumentException](PhoneNumber.unsafe("abcdefgh"))
    assertEquals(error.getMessage, PhoneNumber.Code)

  test("the codec normalises on the way in and writes the canonical form out"):
    assertEquals(
      Decoder[PhoneNumber].decodeJson(Json.fromString("(11) 98765-4321")).map(_.value),
      Right("11987654321")
    )
    val decodingFailure = Decoder[PhoneNumber].decodeJson(Json.fromString("abcdefgh")).swap.toOption
    assert(
      decodingFailure.exists(_.getMessage.contains(PhoneNumber.Code)),
      decodingFailure.toString
    )
    assertEquals(
      Encoder[PhoneNumber].apply(PhoneNumber.unsafe("11987654321")),
      Json.fromString("11987654321")
    )

  test("the primitive declares a string field carrying the phone constraint"):
    val primitive = summon[MarcelPrimitive[PhoneNumber]]
    assertEquals(primitive.fieldDef(required = true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.Phone))

  test("the phone constraint rejects a non-number and passes a number"):
    assertEquals(
      FieldConstraint
        .validateOne("customerPhone", Json.fromString("abcdefgh"), FieldConstraint.Phone)
        .map(_.code.value),
      Some("INVALID_PHONE")
    )
    assertEquals(
      FieldConstraint
        .validateOne("customerPhone", Json.fromString("(11) 98765-4321"), FieldConstraint.Phone),
      None
    )

  test("a phone form field submits the canonical spelling, and refuses letters"):
    val field = SchemaFormField(
      "customerPhone",
      FieldDef.Str(required = true, default = None),
      List(FieldConstraint.Phone)
    )
    assertEquals(field.coerce("(11) 98765-4321", Locale.En), Right(Json.fromString("11987654321")))
    assertEquals(
      field.coerce("abcdefgh", Locale.En).left.map(_.map(_.code.value)),
      Left(List("INVALID_PHONE"))
    )

  test("a phone field asks the page for a phone input, not a text box"):
    val phone = SchemaFormField(
      "customerPhone",
      FieldDef.Str(required = true, default = None),
      List(FieldConstraint.Phone)
    )
    val plain = SchemaFormField("name", FieldDef.Str(required = true, default = None), Nil)
    assertEquals(phone.inputKind, FormInputKind.Phone)
    assertEquals(plain.inputKind, FormInputKind.Text)

  test("the constraint survives the schema document round trip"):
    import SchemaWireCodecs.given
    val encoded = Encoder[FieldConstraint].apply(FieldConstraint.Phone)
    assertEquals(Decoder[FieldConstraint].decodeJson(encoded), Right(FieldConstraint.Phone))
