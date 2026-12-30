package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.{StoredField, StoredScalar, UnstorableRecord}

import io.circe.syntax.*
import io.circe.{CursorOp, Decoder, Encoder, Json}
import munit.FunSuite

import java.time.{Instant, LocalTime}

class StoredFieldSpec extends FunSuite:
  import StoredFieldSpec.*

  private val shift = MarcelEntity.of[Shift]
  private val written = Map(
    "id" -> "s1".asJson,
    "createdAt" -> 1.asJson,
    "updatedAt" -> 2.asJson,
    "startsAt" -> "09:00".asJson,
    "note" -> Json.Null,
    "place" -> Json.obj("room" -> 1.asJson, "former" -> true.asJson)
  )

  test("a field is held in its encoded form, and a Json field as it was written"):
    assertEquals(
      StoredField.allOf(shift, written).map(_ - "id" - "createdAt" - "updatedAt"),
      Right(
        Map(
          "startsAt" -> StoredField("09:00:00".asJson, StoredScalar.Text("09:00:00")),
          "place" -> StoredField(
            written("place"),
            StoredScalar.Text("""{"room":1,"former":true}""")
          )
        )
      )
    )

  test("a record that does not decode has no columns"):
    StoredField.allOf(shift, written.updated("startsAt", "soon".asJson)) match
      case Left(UnstorableRecord.Undecodable(failure)) =>
        assertEquals(CursorOp.opsToPath(failure.cause.history), ".startsAt")
      case other => fail(s"expected a decode failure, got $other")

  private def encodedAs(encoded: Json, field: FieldDef = integer(required = true)) =
    val definition =
      EntityDef[Json](EntityName("shift"), Map("size" -> field))(using
        Decoder.const(encoded),
        Encoder.encodeJson
      )
    StoredField.allOf(definition, Map("size" -> 1.asJson)).left.map(_.toString)

  private def integer(required: Boolean) = FieldDef.Num(required, NumberKind.Integer)

  test("a codec that does not fit the declared fields fails, and loses nothing silently"):
    assertEquals(
      encodedAs(Json.obj("size" -> 2.asJson)),
      Right(Map("size" -> StoredField(2.asJson, StoredScalar.Integer(2))))
    )
    assertEquals(
      encodedAs(Json.obj("size" -> "1".asJson)),
      Left("field size encodes to a value that its column cannot hold")
    )
    assertEquals(encodedAs(1.asJson), Left("the record encodes to no JSON object"))

  test("a value that its codec does not write back fails, unless an optional field drops it"):
    val lost = Left("field size has a value that its codec does not write back")
    val asNull = Json.obj("size" -> Json.Null)
    assertEquals(encodedAs(Json.obj(), integer(required = false)), lost)
    assertEquals(encodedAs(asNull), lost)
    assertEquals(encodedAs(asNull, integer(required = false)), Right(Map.empty))

  test("the key fields alone decode as they do in the whole record"):
    val startAlone = StoredField.partialDefinition(shift, List("startsAt")).get
    assertEquals(
      StoredField.allOf(startAlone, Map("startsAt" -> "09:00".asJson)),
      Right(Map("startsAt" -> StoredField("09:00:00".asJson, StoredScalar.Text("09:00:00"))))
    )
    assert(StoredField.allOf(startAlone, Map("startsAt" -> "soon".asJson)).isLeft)
    val handWritten =
      EntityDef[Json](EntityName("shift"), Map("size" -> integer(required = true)))
    assertEquals(StoredField.partialDefinition(handWritten, List("size")), None)

  test("a codec that throws fails like one that refuses"):
    val throwing = EntityDef[Json](EntityName("shift"), Map.empty)(using
      Decoder.decodeJson.map(_ => throw IllegalStateException("broken")),
      Encoder.encodeJson
    )
    assertEquals(
      StoredField.decode(throwing, Map.empty).left.map(_.toString),
      Left("the codec failed: java.lang.IllegalStateException: broken")
    )

object StoredFieldSpec:
  final case class Place(room: Int) derives MarcelCodec

  final case class Shift(
      id: RefTo[Shift],
      createdAt: Instant,
      updatedAt: Instant,
      startsAt: LocalTime,
      note: Option[String],
      place: Place
  ) extends Entity[Shift] derives MarcelCodec, MarcelEntity
