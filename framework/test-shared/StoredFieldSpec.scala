package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.effects.TrackedEffect
import marcel.entity.*
import marcel.jobs.TrackedJob
import marcel.read.{StoredField, StoredScalar}

import io.circe.syntax.*
import io.circe.{Decoder, Encoder, Json}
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
    assert(StoredField.allOf(shift, written.updated("startsAt", "soon".asJson)).isLeft)

  private def encodedAs(encoded: Json) =
    val definition = EntityDef[Json](
      EntityName("shift"),
      Map("size" -> FieldDef.Num(required = true, NumberKind.Integer))
    )(using Decoder.const(encoded), Encoder.encodeJson)
    StoredField.allOf(definition, Map("size" -> 1.asJson))

  test("a codec that does not fit the declared fields fails, and loses nothing silently"):
    assert(encodedAs(Json.obj("size" -> 1.asJson)).isRight)
    assert(encodedAs(Json.obj("size" -> "1".asJson)).isLeft)
    assert(encodedAs(1.asJson).isLeft)

  test("the framework's enums that are written as tagged objects are Json fields"):
    val tagged = List(
      MarcelEntity.of[TrackedJob] -> "principalKind",
      MarcelEntity.of[TrackedEffect] -> "principalKind",
      MarcelEntity.of[TrackedEffect] -> "deliveryMode"
    )
    tagged.foreach((entity, field) =>
      assertEquals(entity.fields.get(field), Some(FieldDef.Json(required = true)))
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
