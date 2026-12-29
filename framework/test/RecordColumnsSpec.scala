package marcel.test

import marcel.core.*
import marcel.read.{ColumnForm, StoredScalar}
import marcel.runtime.db.RecordColumns

import io.circe.Json
import io.circe.syntax.*
import munit.FunSuite

class RecordColumnsSpec extends FunSuite:
  private val own = FrameworkFieldNames("id", "createdAt", "updatedAt")

  test("a record comes from its columns, with an empty one as null"):
    val columns =
      RecordColumns(Map("size" -> ColumnForm.Real, "name" -> ColumnForm.Text), None)
    assertEquals(columns.names, List("name", "size"))
    assertEquals(
      columns.instanceOf(Ref("r1"), List(None, Some(StoredScalar.Real(1.5)))),
      Map("name" -> Json.Null, "size" -> 1.5.asJson)
    )

  test("the ref and the timestamps come under each name that a projection gives them"):
    val columns = RecordColumns(
      List("createdAt", "updatedAt").map(_ -> ColumnForm.Integer).toMap,
      Some(own)
    )
    assertEquals(
      columns.instanceOf(Ref("r1"), List(1, 2).map(time => Some(StoredScalar.Integer(time)))),
      Map(
        "id" -> "r1".asJson,
        "createdAt" -> 1.asJson,
        "updatedAt" -> 2.asJson,
        "_createdAt" -> 1.asJson,
        "_updatedAt" -> 2.asJson
      )
    )

  test("only an entity that declares no timestamps has the projection's own"):
    assertEquals(RecordColumns.timestampsOf(None), List("_createdAt", "_updatedAt"))
    assertEquals(RecordColumns.timestampsOf(Some(own)), List("createdAt", "updatedAt"))

  test("a number of more digits than a real holds does not fit its column"):
    val number = Json.fromBigDecimal(BigDecimal("0.1000000000000000000001"))
    assertEquals(ColumnForm.Real.write(number), None)
