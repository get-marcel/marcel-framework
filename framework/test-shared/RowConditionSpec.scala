package marcel.test

import marcel.codec.EpochMillis
import marcel.read.{Comparison, RowCondition, StoredScalar}
import marcel.read.Comparison.*
import marcel.read.RowCondition.*
import marcel.read.StoredScalar.{Integer, Real, Text}

import cats.data.NonEmptyList
import io.circe.{Encoder, Json}
import munit.FunSuite

import java.time.{Instant, LocalDate}

class RowConditionSpec extends FunSuite:
  private val isOpen = Equals("status", Text("Open"))
  private val isLarge = Compares("size", Greater, Integer(3))
  private val always = Constant(true)
  private val never = Constant(false)

  test("and folds a constant on either side and skips the right side of a false one"):
    assertEquals(RowCondition.and(always, isOpen), isOpen)
    assertEquals(RowCondition.and(never, fail("evaluated")), never)
    assertEquals(RowCondition.and(isOpen, always), isOpen)
    assertEquals(RowCondition.and(isOpen, never), never)
    assertEquals(RowCondition.and(isOpen, isLarge), And(isOpen, isLarge))

  test("or folds a constant on either side and skips the right side of a true one"):
    assertEquals(RowCondition.or(never, isOpen), isOpen)
    assertEquals(RowCondition.or(always, fail("evaluated")), always)
    assertEquals(RowCondition.or(isOpen, never), isOpen)
    assertEquals(RowCondition.or(isOpen, always), always)
    assertEquals(RowCondition.or(isOpen, isLarge), Or(isOpen, isLarge))

  test("not folds a constant"):
    assertEquals(RowCondition.not(always), never)
    assertEquals(RowCondition.not(never), always)
    assertEquals(RowCondition.not(isOpen), Not(isOpen))
    assertEquals(RowCondition.present("note"), Not(Absent("note")))

  test("a value without a stored form equals nothing"):
    assertEquals(RowCondition.equalTo("note", Some(Text("x"))), Equals("note", Text("x")))
    assertEquals(RowCondition.equalTo("note", None), never)

  test("an absent value differs from one without a stored form"):
    def equal(value: Option[Double]) =
      RowCondition.equalToOption("ratio", value, StoredScalar.ofDouble)
    assertEquals(equal(None), Absent("ratio"))
    assertEquals(equal(Some(0.5)), Equals("ratio", Real(0.5)))
    assertEquals(equal(Some(Double.NaN)), never)

  test("oneOf keeps each distinct value that has a stored form"):
    def oneOf(values: Double*) = RowCondition.oneOf("ratio", values, StoredScalar.ofDouble)
    assertEquals(
      oneOf(0.5, Double.NaN, 1.5, 0.5),
      OneOf("ratio", NonEmptyList.of(Real(0.5), Real(1.5)))
    )
    assertEquals(oneOf(Double.NaN), never)

  test("oneOfOptions matches an absent field only when the values hold None"):
    def oneOf(values: Option[Double]*) =
      RowCondition.oneOfOptions("ratio", values, StoredScalar.ofDouble)
    val half = OneOf("ratio", NonEmptyList.one(Real(0.5)))
    assertEquals(oneOf(Some(0.5), None), Or(Absent("ratio"), half))
    assertEquals(oneOf(Some(0.5)), half)
    assertEquals(oneOf(None), Absent("ratio"))
    assertEquals(oneOf(), never)

  test("mirrored swaps the sides of a comparison"):
    assertEquals(
      Comparison.values.toList.map(_.mirrored),
      List(Greater, GreaterOrEqual, Less, LessOrEqual)
    )

  private def compared(condition: Comparison => RowCondition): List[RowCondition] =
    Comparison.values.toList.map(condition)

  private def lowerThanBound = List(present("at"), present("at"), never, never)
  private def higherThanBound = List(never, never, present("at"), present("at"))

  test("a whole number and a finite Double are compared as they are"):
    assertEquals(RowCondition.compares("size", Greater, 3L), isLarge)
    assertEquals(RowCondition.compares("ratio", Less, 0.5), Compares("ratio", Less, Real(0.5)))

  test("a non-finite Double bound decides the comparison"):
    assertEquals(compared(RowCondition.compares("at", _, Double.PositiveInfinity)), lowerThanBound)
    assertEquals(compared(RowCondition.compares("at", _, Double.NegativeInfinity)), higherThanBound)
    assertEquals(compared(RowCondition.compares("at", _, Double.NaN)), List.fill(4)(never))

  test("a date bound outside years 0 to 9999 decides the comparison"):
    assertEquals(compared(RowCondition.compares("at", _, LocalDate.MAX)), lowerThanBound)
    assertEquals(compared(RowCondition.compares("at", _, LocalDate.MIN)), higherThanBound)
    assertEquals(
      RowCondition.compares("at", Less, LocalDate.of(9999, 12, 31)),
      Compares("at", Less, Text("9999-12-31"))
    )
    assertEquals(
      RowCondition.compares("at", Greater, LocalDate.of(0, 1, 1)),
      Compares("at", Greater, Text("0000-01-01"))
    )

  test("an instant bound outside epoch milliseconds decides the comparison"):
    assertEquals(compared(RowCondition.compares("at", _, Instant.MAX)), lowerThanBound)
    assertEquals(compared(RowCondition.compares("at", _, Instant.MIN)), higherThanBound)

  test("an instant bound inside a millisecond is rounded as its comparison needs"):
    def bounds(bound: Instant) = compared(RowCondition.compares("at", _, bound))
    def expected(millis: Long, comparisons: Comparison*) =
      comparisons.toList.map(Compares("at", _, Integer(millis)))
    assertEquals(bounds(Instant.ofEpochMilli(5)), expected(5, Comparison.values*))
    List(5L, -5L).foreach: millis =>
      assertEquals(
        bounds(Instant.ofEpochMilli(millis).plusNanos(1)),
        expected(millis, LessOrEqual, LessOrEqual, Greater, Greater)
      )

  test("StoredScalar converts a value only when a field can hold it exactly"):
    assertEquals(StoredScalar.ofDouble(0.5), Some(Real(0.5)))
    assertEquals(StoredScalar.ofDouble(Double.PositiveInfinity), None)
    assertEquals(StoredScalar.ofInstant(Instant.ofEpochMilli(-5)), Some(Integer(-5)))
    assertEquals(StoredScalar.ofInstant(Instant.ofEpochMilli(5).plusNanos(1)), None)
    assertEquals(StoredScalar.ofInstant(Instant.MAX), None)
    assertEquals(StoredScalar.ofInstant(Instant.MIN), None)
    assertEquals(EpochMillis.isStorable(EpochMillis.Latest), true)

  test("StoredScalar reads the JSON scalar an encoder writes"):
    def encoded(json: Json) = StoredScalar.encoded(Encoder.encodeJson)(json)
    assertEquals(encoded(Json.fromString("x")), Some(Text("x")))
    assertEquals(encoded(Json.fromLong(Long.MaxValue)), Some(Integer(Long.MaxValue)))
    assertEquals(encoded(Json.fromDoubleOrNull(0.5)), Some(Real(0.5)))
    assertEquals(encoded(Json.True), Some(Integer(1)))
    assertEquals(encoded(Json.False), Some(Integer(0)))

  test("an encoder that writes no JSON scalar is a programmer error"):
    List(Json.Null -> "Null", Json.arr() -> "Array", Json.obj() -> "Object").foreach:
      (json, name) =>
        val error =
          intercept[IllegalArgumentException](StoredScalar.encoded(Encoder.encodeJson)(json))
        assert(error.getMessage.contains(s"JSON of type $name"), error.getMessage)
