package marcel.test

import java.time.{LocalTime, YearMonth}

import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*
import munit.FunSuite

class PrimitiveFieldDefSpec extends FunSuite:

  test("NonEmptyString maps to a required-aware Str carrying the non-blank constraint"):
    val primitive = summon[MarcelPrimitive[NonEmptyString]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.fieldDef(false), FieldDef.Str(required = false, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.NonBlank))

  test("PositiveInt maps to Num with the positive constraint"):
    val primitive = summon[MarcelPrimitive[PositiveInt]]
    assertEquals(
      primitive.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      primitive.fieldDef(false),
      FieldDef.Num(required = false, kind = NumberKind.Integer, default = None)
    )
    assertEquals(primitive.constraints, List(FieldConstraint.Positive))

  test("NonNegativeInt maps to Num with the non-negative constraint"):
    val primitive = summon[MarcelPrimitive[NonNegativeInt]]
    assertEquals(
      primitive.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      primitive.fieldDef(false),
      FieldDef.Num(required = false, kind = NumberKind.Integer, default = None)
    )
    assertEquals(primitive.constraints, List(FieldConstraint.NonNegative))

  test("PositiveLong maps to Num with the positive constraint, like its Int sibling"):
    val primitive = summon[MarcelPrimitive[PositiveLong]]
    assertEquals(
      primitive.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      primitive.fieldDef(false),
      FieldDef.Num(required = false, kind = NumberKind.Integer, default = None)
    )
    assertEquals(primitive.constraints, List(FieldConstraint.Positive))

  test("NonNegativeLong maps to Num with the non-negative constraint"):
    val primitive = summon[MarcelPrimitive[NonNegativeLong]]
    assertEquals(
      primitive.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      primitive.fieldDef(false),
      FieldDef.Num(required = false, kind = NumberKind.Integer, default = None)
    )
    assertEquals(primitive.constraints, List(FieldConstraint.NonNegative))

  test("UrlString maps to Str with the url constraint, not to a bare non-blank string"):
    val primitive = summon[MarcelPrimitive[UrlString]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.fieldDef(false), FieldDef.Str(required = false, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.Url))

  test("Slug maps to Str with the slug constraint"):
    val primitive = summon[MarcelPrimitive[Slug]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.fieldDef(false), FieldDef.Str(required = false, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.Slug))

  test("Email maps to Str with the email constraint (the source of INVALID_EMAIL)"):
    val primitive = summon[MarcelPrimitive[Email]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.fieldDef(false), FieldDef.Str(required = false, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.Email))

  test("LocalTime maps to Str with the local-time constraint"):
    val primitive = summon[MarcelPrimitive[LocalTime]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.fieldDef(false), FieldDef.Str(required = false, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.LocalTime))

  test("YearMonth maps to Str with the year-month constraint"):
    val primitive = summon[MarcelPrimitive[YearMonth]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.fieldDef(false), FieldDef.Str(required = false, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.YearMonth))

  // Parameterized primitives — the singleton bound must reach the constraint,
  // not merely satisfy the compile-time guard.

  test("MinLengthString carries its singleton bound into a MinLength constraint"):
    val primitive = summon[MarcelPrimitive[MinLengthString[3]]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.MinLength(3)))

  test("two MinLengthString bounds produce two different constraints"):
    assertEquals(
      summon[MarcelPrimitive[MinLengthString[1]]].constraints,
      List(FieldConstraint.MinLength(1))
    )
    assertEquals(
      summon[MarcelPrimitive[MinLengthString[99]]].constraints,
      List(FieldConstraint.MinLength(99))
    )

  test("MaxLengthString carries its singleton bound into a MaxLength constraint"):
    val primitive = summon[MarcelPrimitive[MaxLengthString[140]]]
    assertEquals(primitive.fieldDef(false), FieldDef.Str(required = false, default = None))
    assertEquals(primitive.constraints, List(FieldConstraint.MaxLength(140)))

  test("MaxLengthString accepts a zero bound, which requirePositive would have rejected"):
    assertEquals(
      summon[MarcelPrimitive[MaxLengthString[0]]].constraints,
      List(FieldConstraint.MaxLength(0))
    )

  test("LengthString emits min then max, in that order"):
    val primitive = summon[MarcelPrimitive[LengthString[2, 8]]]
    assertEquals(primitive.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(
      primitive.constraints,
      List(FieldConstraint.MinLength(2), FieldConstraint.MaxLength(8))
    )

  test("LengthString allows an equal min and max (a fixed-width string)"):
    assertEquals(
      summon[MarcelPrimitive[LengthString[4, 4]]].constraints,
      List(FieldConstraint.MinLength(4), FieldConstraint.MaxLength(4))
    )

  test("BoundedInt maps to Num with a single Between constraint"):
    val primitive = summon[MarcelPrimitive[BoundedInt[1, 5]]]
    assertEquals(
      primitive.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(primitive.constraints, List(FieldConstraint.Between(1, 5)))

  test("BoundedInt keeps a negative lower bound instead of clamping it"):
    assertEquals(
      summon[MarcelPrimitive[BoundedInt[-10, 10]]].constraints,
      List(FieldConstraint.Between(-10, 10))
    )

  test("MoneyCents maps to Money carrying the currency singleton"):
    val primitive = summon[MarcelPrimitive[MoneyCents["BRL"]]]
    assertEquals(
      primitive.fieldDef(true),
      FieldDef.Money(required = true, currency = "BRL", default = None)
    )
    assertEquals(
      primitive.fieldDef(false),
      FieldDef.Money(required = false, currency = "BRL", default = None)
    )

  test("a different MoneyCents currency produces a different FieldDef"):
    assertNotEquals(
      summon[MarcelPrimitive[MoneyCents["BRL"]]].fieldDef(true),
      summon[MarcelPrimitive[MoneyCents["USD"]]].fieldDef(true)
    )

  // FormField — the form-rendering twin of the same mapping

  test("the plain scalar FormFields map to their FieldDef variant with no constraints"):
    assertEquals(FormField.string.fieldDef(true), FieldDef.Str(required = true, default = None))
    assertEquals(FormField.string.constraints, Nil)
    assertEquals(
      FormField.int.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      FormField.long.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Integer, default = None)
    )
    assertEquals(
      FormField.double.fieldDef(true),
      FieldDef.Num(required = true, kind = NumberKind.Decimal, default = None)
    )
    assertEquals(FormField.boolean.fieldDef(true), FieldDef.Bool(required = true, default = None))

  test("FormField.fromPrimitive forwards both halves of the primitive's metadata"):
    val field = summon[FormField[Email]]
    assertEquals(field.fieldDef(true), summon[MarcelPrimitive[Email]].fieldDef(true))
    assertEquals(field.constraints, List(FieldConstraint.Email))

  test("FormField for an Option is never required, whatever the caller asks for"):
    // An `Option[A]` field is optional by construction — the wrapper drops the requested flag so a
    // derived form can't demand a value the type says may be absent.
    val field = summon[FormField[Option[Email]]]
    assertEquals(field.fieldDef(true), FieldDef.Str(required = false, default = None))
    assertEquals(field.fieldDef(false), FieldDef.Str(required = false, default = None))

  test("FormField for an Option keeps the inner constraints so validation still applies"):
    assertEquals(summon[FormField[Option[Email]]].constraints, List(FieldConstraint.Email))
