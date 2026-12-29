package marcel.test

import marcel.core.*
import marcel.read.{ColumnForm, StoredScalar}

import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import munit.FunSuite

class ColumnFormSpec extends FunSuite:
  import ColumnForm.*

  private def json(text: String): Json = parse(text).fold(throw _, identity)

  test("a value reads back equal from the column it was written to"):
    val values = List(
      Text -> List("", "it's \"quoted\"", "ação 😀", "1", "null").map(_.asJson),
      Integer -> List("0", "-1", "9007199254740991", "1.0", "1e3").map(json),
      Real -> List("0", "0.1", "-2.5", "3", "1e300", "1e-300", "1234567.125").map(json),
      Flag -> List(Json.True, Json.False),
      Document -> List("""{"b":[1,1.50,null],"a":{}}""", "[]", "\"text\"", "0.1", "true").map(json)
    )
    values.foreach { (form, written) =>
      written.foreach(value =>
        assertEquals(form.write(value).map(form.read), Some(value), clue((form, value)))
      )
    }

  test("a negative zero becomes zero, as SQLite keeps it"):
    // The two zeros are equal, but not what one divided by them gives.
    val reciprocals = List(0.0, -0.0)
      .flatMap(zero => Real.write(zero.asJson))
      .collect { case StoredScalar.Real(stored) => 1 / stored }
    assertEquals(reciprocals, List.fill(2)(Double.PositiveInfinity))

  test("a column takes no value that it would change"):
    val refused = List(
      Text -> List("1", "true", "{}"),
      Integer -> List("1.5", "\"1\"", "1e30"),
      Real -> List("\"1\"", "1e400"),
      Flag -> List("1", "\"true\"")
    )
    refused.foreach { (form, texts) =>
      texts.foreach(text => assertEquals(form.write(json(text)), None, clue((form, text))))
    }

  test("a column that holds something else fails"):
    List(
      Text -> StoredScalar.Integer(1),
      Integer -> StoredScalar.Text("1"),
      Flag -> StoredScalar.Integer(2),
      Document -> StoredScalar.Text("{")
    ).foreach((form, stored) => intercept[IllegalStateException](form.read(stored)))

  test("each kind of field has the column that filters and sorts its values"):
    assertEquals(
      List(
        FieldDef.Str(required = true),
        FieldDef.Num(required = true, NumberKind.Integer),
        FieldDef.Num(required = true, NumberKind.Decimal),
        FieldDef.Bool(required = true),
        FieldDef.DateOnly(required = true),
        FieldDef.DateTime(required = true),
        FieldDef.Json(required = true)
      ).map(ColumnForm.of),
      List(Text, Integer, Real, Flag, Text, Integer, Document)
    )
