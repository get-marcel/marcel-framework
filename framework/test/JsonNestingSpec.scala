package marcel.test

import marcel.codec.JsonNesting

import io.circe.Json
import munit.FunSuite

class JsonNestingSpec extends FunSuite:

  test("the deepest branch counts, and a value that holds none has no level"):
    val json = Json.obj("flat" -> Json.fromInt(1), "deep" -> nestedArrays(2))
    assert(JsonNesting.isWithin(json, 3))
    assert(!JsonNesting.isWithin(json, 2))
    assert(JsonNesting.isWithin(Json.fromInt(1), 0))

  test("nesting deeper than any stack is counted"):
    val value = nestedArrays(1_000_000)
    assert(JsonNesting.isWithin(value, 1_000_000))
    assert(!JsonNesting.isWithin(value, 999_999))
