package marcel.test

import marcel.read.{Comparison, RowCondition}
import marcel.read.RowCondition.*

import io.circe.{Encoder, Json}
import munit.FunSuite

class RowConditionSpec extends FunSuite:
  private val isOpen = Equals("status", Json.fromString("Open"))
  private val isLarge = Compares("size", Comparison.Greater, Json.fromInt(3))

  test("and drops a constant and skips the right side of a false one"):
    assertEquals(RowCondition.and(Constant(true), isOpen), isOpen)
    assertEquals(RowCondition.and(Constant(false), fail("evaluated")), Constant(false))
    assertEquals(RowCondition.and(isOpen, isLarge), And(isOpen, isLarge))

  test("or drops a constant and skips the right side of a true one"):
    assertEquals(RowCondition.or(Constant(false), isOpen), isOpen)
    assertEquals(RowCondition.or(Constant(true), fail("evaluated")), Constant(true))
    assertEquals(RowCondition.or(isOpen, isLarge), Or(isOpen, isLarge))

  test("an absent value is null"):
    assertEquals(RowCondition.isAbsent("note"), Equals("note", Json.Null))
    assertEquals(
      RowCondition.equalsOptional("note", None, Encoder.encodeString),
      Equals("note", Json.Null)
    )
    assertEquals(
      RowCondition.equalsOptional("note", Some("x"), Encoder.encodeString),
      Equals("note", Json.fromString("x"))
    )

  test("oneOf encodes each value"):
    assertEquals(
      RowCondition.oneOf("size", List(1, 2), Json.fromInt),
      OneOf("size", List(Json.fromInt(1), Json.fromInt(2)))
    )

  test("a condition reads as one line of prose"):
    val condition = Or(
      And(isOpen, Not(isLarge)),
      And(Not(RowCondition.isAbsent("note")), OneOf("size", List(Json.fromInt(1), Json.Null)))
    )
    assertEquals(
      condition.toString,
      "((status = \"Open\" and not size > 3) or (note is present and size in [1, null]))"
    )
