package marcel.test

import io.circe.Json
import marcel.forms.*
import marcel.i18n.Messages
import munit.FunSuite

/** Edge-case coverage for `FieldConstraint.validateOne`, focused on values that are the right JSON
  * type but semantically invalid. Type mismatches (string in a Num field, etc.) are checked earlier
  * by the writer's `checkType`, so constraints intentionally skip non-matching types — what they
  * must NOT do is silently pass values of the matching type that fail the constraint.
  */
class FieldConstraintSpec extends FunSuite:

  private def betweenErrors(value: Json): List[String] =
    FieldConstraint
      .validate("rating", value, List(FieldConstraint.Between(1, 5)))
      .map(_.code.value)

  test("Between: in-range integer passes"):
    assertEquals(betweenErrors(Json.fromInt(3)), Nil)

  test("Between: boundary values pass"):
    assertEquals(betweenErrors(Json.fromInt(1)), Nil)
    assertEquals(betweenErrors(Json.fromInt(5)), Nil)

  test("Between: out-of-range integer fails"):
    assertEquals(betweenErrors(Json.fromInt(7)), List("MUST_BE_BETWEEN"))

  test("Between checks only the range; the integer field kind owns whole numbers"):
    assertEquals(betweenErrors(Json.fromDoubleOrNull(3.7)), Nil)

  test("Between: number beyond Int range fails (no silent pass for 1e10)"):
    assertEquals(betweenErrors(Json.fromDoubleOrNull(1e10)), List("MUST_BE_BETWEEN"))

  test("Between: negative non-integral number fails"):
    assertEquals(betweenErrors(Json.fromDoubleOrNull(-0.5)), List("MUST_BE_BETWEEN"))

  test("Between: integral-valued double passes (3.0 is the integer 3)"):
    assertEquals(betweenErrors(Json.fromDoubleOrNull(3.0)), Nil)

  test("Between: non-number is skipped (type mismatch is checkType's job)"):
    assertEquals(betweenErrors(Json.fromString("3")), Nil)

  test("Positive: zero and negative fail, fractional positive passes"):
    def errs(v: Json) =
      FieldConstraint.validate("qty", v, List(FieldConstraint.Positive)).map(_.code.value)
    assertEquals(errs(Json.fromInt(0)), List("MUST_BE_POSITIVE"))
    assertEquals(errs(Json.fromInt(-2)), List("MUST_BE_POSITIVE"))
    assertEquals(errs(Json.fromDoubleOrNull(0.5)), Nil)

  test("NonNegative: negative fails, zero passes"):
    def errs(v: Json) =
      FieldConstraint.validate("qty", v, List(FieldConstraint.NonNegative)).map(_.code.value)
    assertEquals(errs(Json.fromDoubleOrNull(-0.1)), List("MUST_BE_NON_NEGATIVE"))
    assertEquals(errs(Json.fromInt(0)), Nil)

  // A positive MinLength implies presence. The constraint has to agree with the primitive that
  // emitted it (`MinLengthString`/`LengthString` reject blank), otherwise a form would say a
  // whitespace-only name is fine and the writer's decoder would reject it right after.
  test("MinLength: a whitespace-only value fails as absent, not as too short"):
    def errs(v: Json) =
      FieldConstraint.validate("name", v, List(FieldConstraint.MinLength(2))).map(_.code.value)
    assertEquals(errs(Json.fromString("  ")), List("MUST_BE_NON_EMPTY"))
    assertEquals(errs(Json.fromString("        ")), List("MUST_BE_NON_EMPTY"))
    assertEquals(errs(Json.fromString("a")), List("MIN_LENGTH"))
    assertEquals(errs(Json.fromString(" ab ")), Nil)

  test("MinLength: a zero minimum is a pure bound, so blank passes"):
    def errs(v: Json) =
      FieldConstraint.validate("notes", v, List(FieldConstraint.MinLength(0))).map(_.code.value)
    assertEquals(errs(Json.fromString("  ")), Nil)

  test("NonBlank: whitespace-only fails, padded content passes untouched"):
    def errs(v: Json) =
      FieldConstraint.validate("name", v, List(FieldConstraint.NonBlank)).map(_.code.value)
    assertEquals(errs(Json.fromString("   ")), List("MUST_BE_NON_EMPTY"))
    assertEquals(errs(Json.fromString(" ab ")), Nil)

  test("validateOne covers every constraint's pass, failure, and wrong-JSON-type contract"):
    val cases = List(
      (
        FieldConstraint.NonBlank,
        Json.fromString("value"),
        Json.fromString(" "),
        Json.fromInt(1),
        "MUST_BE_NON_EMPTY"
      ),
      (
        FieldConstraint.MinLength(2),
        Json.fromString("ab"),
        Json.fromString("a"),
        Json.fromInt(1),
        "MIN_LENGTH"
      ),
      (
        FieldConstraint.MaxLength(2),
        Json.fromString("ab"),
        Json.fromString("abc"),
        Json.True,
        "MAX_LENGTH"
      ),
      (
        FieldConstraint.Positive,
        Json.fromInt(1),
        Json.fromInt(0),
        Json.fromString("1"),
        "MUST_BE_POSITIVE"
      ),
      (
        FieldConstraint.NonNegative,
        Json.fromInt(0),
        Json.fromInt(-1),
        Json.fromString("0"),
        "MUST_BE_NON_NEGATIVE"
      ),
      (
        FieldConstraint.Between(1, 5),
        Json.fromInt(3),
        Json.fromInt(9),
        Json.fromString("3"),
        "MUST_BE_BETWEEN"
      ),
      (
        FieldConstraint.Email,
        Json.fromString("ada@example.com"),
        Json.fromString("not-email"),
        Json.fromInt(1),
        "INVALID_EMAIL"
      ),
      (
        FieldConstraint.Url,
        Json.fromString("https://example.com"),
        Json.fromString("example.com"),
        Json.fromInt(1),
        "INVALID_URL"
      ),
      (
        FieldConstraint.Slug,
        Json.fromString("valid-slug"),
        Json.fromString("Invalid"),
        Json.fromInt(1),
        "INVALID_SLUG"
      ),
      (
        FieldConstraint.LocalTime,
        Json.fromString("09:30"),
        Json.fromString("9:30"),
        Json.fromInt(930),
        "TYPE_MISMATCH"
      )
    )

    cases.foreach { case (constraint, validValue, invalidValue, wrongTypeValue, expectedCode) =>
      assertEquals(FieldConstraint.validateOne("value", validValue, constraint), None, constraint)
      assertEquals(
        FieldConstraint.validateOne("value", invalidValue, constraint).map(_.code.value),
        Some(expectedCode),
        constraint
      )
      assertEquals(
        FieldConstraint.validateOne("value", wrongTypeValue, constraint),
        None,
        constraint
      )
    }

  test("LocalTime failure is a type mismatch whose sentence takes no argument"):
    val error = FieldConstraint
      .validateOne("startsAt", Json.fromString("9:30"), FieldConstraint.LocalTime)
      .getOrElse(fail("expected a LocalTime type mismatch"))

    assertEquals(error.code.value, "TYPE_MISMATCH")
    assertEquals(error.message.args, Map.empty)
    assertEquals(Messages.source(error.message), "Invalid value")

  test("validate accumulates failures in declared constraint order"):
    val errors = FieldConstraint.validate(
      "email",
      Json.fromString("x"),
      List(FieldConstraint.MinLength(3), FieldConstraint.Email)
    )

    assertEquals(errors.map(_.code.value), List("MIN_LENGTH", "INVALID_EMAIL"))

  test("LocalTime: strict native time strings pass and malformed strings fail"):
    def errors(value: Json) =
      FieldConstraint.validate("startsAt", value, List(FieldConstraint.LocalTime)).map(_.code.value)
    assertEquals(errors(Json.fromString("09:30")), Nil)
    assertEquals(errors(Json.fromString("09:30:45.125")), Nil)
    assertEquals(errors(Json.fromString("9:30")), List("TYPE_MISMATCH"))
    assertEquals(errors(Json.fromString("09:30:45.")), List("TYPE_MISMATCH"))
    assertEquals(errors(Json.fromInt(930)), Nil)
