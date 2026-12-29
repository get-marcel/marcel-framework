package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.{ColumnForm, StoredField, StoredScalar, UnstorableRecord}

import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import munit.FunSuite

import java.time.Instant

/** Numbers past a Double, which a JSON parser keeps on the JVM and not in a browser. */
class ExtremeNumbersSpec extends FunSuite:
  import ExtremeNumbersSpec.*

  private def json(text: String): Json = parse(text).fold(throw _, identity)

  test("a number of more digits than a real holds does not fit its column"):
    assertEquals(ColumnForm.Real.write(json("0.1000000000000000000001")), None)

  test("a number too large for a Double is refused, also in an optional field"):
    val load = MarcelEntity.of[Load]
    def stored(field: String, number: String) =
      val written = Map(
        "id" -> "l1".asJson,
        "createdAt" -> 1.asJson,
        "updatedAt" -> 2.asJson,
        "weight" -> 1.5.asJson
      )
      StoredField.allOf(load, written.updated(field, json(number))).map(_(field).scalar)
    List("weight", "spare").foreach { field =>
      assertEquals(stored(field, "1e300"), Right(StoredScalar.Real(1e300)))
      assertEquals(stored(field, "1e400"), Left(UnstorableRecord.ValueLost(field)))
    }

object ExtremeNumbersSpec:
  final case class Load(
      id: RefTo[Load],
      createdAt: Instant,
      updatedAt: Instant,
      weight: Double,
      spare: Option[Double]
  ) extends Entity[Load] derives MarcelCodec, MarcelEntity
