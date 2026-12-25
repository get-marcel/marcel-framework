package marcel.contracts

import io.circe.{Codec, Decoder, Encoder}
import sttp.tapir.{FieldName, Schema, Validator}
import sttp.tapir.Schema.SName
import sttp.tapir.SchemaType.{SCoproduct, SProduct, SProductField, SRef, SchemaWithValue}

import scala.reflect.ClassTag

trait WireNames[E]:
  protected def wireValues: List[E]
  def wireName(value: E): String
  protected def schemaName: Option[SName] = None

  given Codec[E] = Codec.from(
    Decoder.decodeString.emap(raw =>
      wireValues.find(wireName(_) == raw).toRight(s"unknown value: $raw")
    ),
    Encoder.encodeString.contramap(wireName)
  )

  given Schema[E] =
    schemaName.foldLeft(WireNames.schema(wireValues)(wireName))(_.name(_))

object WireNames:
  def schema[E](values: List[E])(wireName: E => String): Schema[E] =
    Schema.string[E].validate(Validator.enumeration(values, value => Some(wireName(value))))

// Builds an object schema whose fields are listed instead of derived.
private[marcel] object ProductSchemas:

  def field[T, F](name: String, fieldSchema: Schema[F], read: T => F): SProductField[T] =
    SProductField(FieldName(name), fieldSchema, value => Some(read(value)))

  def optionalField[T, F](
      name: String,
      fieldSchema: Schema[F],
      read: T => Option[F]
  ): SProductField[T] =
    SProductField(FieldName(name), fieldSchema.asOption, value => Some(read(value)))

  // Inlines a named schema: Tapir would make the shared component nullable.
  def nullableField[T, F](
      name: String,
      fieldSchema: Schema[F],
      read: T => Option[F]
  ): SProductField[T] =
    SProductField(
      FieldName(name),
      fieldSchema.copy(name = None).nullable.asOption.copy(isOptional = false),
      value => Some(read(value))
    )

  def product[T](name: String, fields: SProductField[T]*): Schema[T] =
    Schema(SProduct(fields.toList), name = Some(SName(name)))

  final case class KindMember[T](
      kind: String,
      schema: Schema[? <: T],
      schemaWithValue: T => Option[SchemaWithValue[?]]
  )

  def member[T, M <: T](kind: String, memberSchema: Schema[M])(using
      memberClass: ClassTag[M]
  ): KindMember[T] =
    KindMember(kind, memberSchema, memberClass.unapply(_).map(SchemaWithValue(memberSchema, _)))

  // A parameterless enum case shares its enum's class, so it matches by value.
  def singletonMember[T](kind: String, memberSchema: Schema[T], memberValue: T): KindMember[T] =
    KindMember(
      kind,
      memberSchema,
      value => Option.when(value == memberValue)(SchemaWithValue(memberSchema, value))
    )

  def kindTaggedUnion[T](name: String, members: KindMember[T]*): Schema[T] =
    val mapping =
      members.flatMap(member => member.schema.name.map(member.kind -> SRef(_))).toMap
    val coproduct = SCoproduct[T](members.toList.map(_.schema), None)(value =>
      members.view.flatMap(_.schemaWithValue(value)).headOption
    )
    Schema(
      coproduct.addDiscriminatorField(FieldName("kind"), Schema.schemaForString, mapping),
      name = Some(SName(name))
    )
