package marcel.test

import marcel.contracts.ProductSchemas.{
  field,
  nullableField,
  optionalField,
  product,
  singletonMember
}
import io.circe.syntax.*
import munit.FunSuite
import sttp.apispec.circe.*
import sttp.tapir.Schema
import sttp.tapir.docs.apispec.schema.TapirSchemaToJsonSchema
import sttp.tapir.Schema.SName
import sttp.tapir.SchemaType.{SProduct, SProductField, SchemaWithValue}

class ProductSchemasSpec extends FunSuite:

  private final case class Seat(row: String, label: Option[String], note: Option[String])

  private final case class Booking(seat: Option[Seat])

  private enum Aisle:
    case Left, Right

  private val seatSchema: Schema[Seat] =
    product[Seat](
      "marcel.test.Seat",
      field("row", Schema.schemaForString, _.row),
      optionalField("label", Schema.schemaForString, _.label),
      nullableField("note", Schema.schemaForString, _.note)
    )

  private def seatFields: List[SProductField[Seat]] =
    seatSchema.schemaType match
      case SProduct(fields) => fields
      case otherSchemaType => fail(s"expected a product, got $otherSchemaType")

  test("a product schema is named and lists its fields in order") {
    assertEquals(seatSchema.name, Some(SName("marcel.test.Seat")))
    assertEquals(seatFields.map(_.name.encodedName), List("row", "label", "note"))
    assertEquals(seatFields.map(_.schema.isOptional), List(false, true, false))
  }

  test("a nullable field is required and accepts null") {
    val noteSchema = seatFields.find(_.name.encodedName == "note").map(_.schema)
    assertEquals(noteSchema.map(_.isOptional), Some(false))
    assertEquals(noteSchema.map(_.attribute(Schema.Nullable.Attribute).isDefined), Some(true))
  }

  test("a nullable field of a named schema accepts null without making that schema nullable") {
    val bookingSchema =
      product[Booking]("marcel.test.Booking", nullableField("seat", seatSchema, _.seat))
    val rendered = TapirSchemaToJsonSchema(bookingSchema, markOptionsAsNullable = false).asJson
    val seat = rendered.hcursor.downField("properties").downField("seat")

    assertEquals(seat.get[List[String]]("type"), Right(List("object", "null")))
    assertEquals(seat.get[List[String]]("required"), Right(List("row", "note")))
    assertEquals(
      rendered.hcursor.downField("$defs").focus.flatMap(_.asObject).map(_.keys.toList),
      None
    )
  }

  test("each field reads its value from the instance") {
    assertEquals(
      seatFields.map(_.get(Seat("A", Some("window"), Some("quiet")))),
      List(Some("A"), Some(Some("window")), Some(Some("quiet")))
    )
    assertEquals(
      seatFields.map(_.get(Seat("B", None, None))),
      List(Some("B"), Some(None), Some(None))
    )
  }

  test("a singleton member matches only its own enum case") {
    val aisleSchema = Schema.string[Aisle]
    val leftMember = singletonMember("left", aisleSchema, Aisle.Left)

    assertEquals(leftMember.kind, "left")
    assertEquals(
      leftMember.schemaWithValue(Aisle.Left),
      Some(SchemaWithValue(aisleSchema, Aisle.Left))
    )
    assertEquals(leftMember.schemaWithValue(Aisle.Right), None)
  }
