package marcel.forms

import marcel.core.{EntityDef, Ref, RefTo, encodeAsMap}
import marcel.entity.{Patch, PatchSchema, PatchShape}
import marcel.i18n.Locale
import marcel.read.{SliceOne, TypedDb}
import marcel.schema.{FormField, SchemaFormField}

import io.circe.Json
import io.circe.syntax.*

private[marcel] final case class PatchArg(
    argument: String,
    schema: PatchSchema[?],
    fields: List[PatchArg.Field[?]]
):
  def bind(db: TypedDb[?], ref: Ref, locale: Locale): SliceOne[BoundRow] =
    PatchArg.rowOf(db, schema.entityDef, ref).map { shown =>
      val confirmed = PatchArg.rowOf(db.confirmed, schema.entityDef, ref).toOption
      BoundRow(
        fields.flatMap(_.drafts(shown, locale)).toMap,
        confirmed.fold(Map.empty)(row => fields.map(_.valueIn(row)).toMap)
      )
    }

  def patchJson(ref: Ref, edited: Map[String, Json]): Json =
    PatchArg.encoded(schema, ref, edited)

private[marcel] object PatchArg:
  final case class Field[B](
      shapeField: String,
      definition: SchemaFormField,
      formField: FormField[B],
      schemaField: PatchSchema.Field[B]
  ):
    def path: String = definition.name

    def drafts(row: Map[String, Json], locale: Locale): Map[String, String] =
      formField.draft(decoded(row), locale).entries(path).map((key, raw) => key.toString -> raw)

    def valueIn(row: Map[String, Json]): (String, Json) = path -> schemaField.codec(decoded(row))

    def canonical(json: Json): Option[Json] =
      schemaField.codec.decodeJson(json).toOption.map(schemaField.codec(_))

    private def decoded(row: Map[String, Json]): B =
      schemaField.codec.decodeJson(row.getOrElse(shapeField, Json.Null)).fold(throw _, identity)

  def field[S, B](
      schema: PatchSchema[S],
      argument: String,
      shapeField: String,
      formField: FormField[B]
  ): Field[B] =
    val path = FormPath.patchField(argument, shapeField)
    Field(
      shapeField,
      SchemaFormField(path, formField.fieldDef(required = true), formField.constraints),
      formField,
      schema.field(FormPath[S, B](shapeField))
    )

  def unbound(argument: String): Nothing =
    throw IllegalStateException(s"Give the Patch argument $argument a row with editing")

  private def rowOf[E](
      db: TypedDb[?],
      entityDef: EntityDef[E],
      ref: Ref
  ): SliceOne[Map[String, Json]] =
    db.findOne(entityDef, ref).map(row => encodeAsMap(row)(using entityDef.encoder))

  private def encoded[S](schema: PatchSchema[S], ref: Ref, edited: Map[String, Json]): Json =
    Patch(schema, RefTo[PatchShape.EntityOf[S]](ref.value), edited).asJson

private[marcel] final case class BoundRow(
    drafts: Map[String, String],
    confirmed: Map[String, Json]
)

private[marcel] final case class EditedRow(ref: Ref, bound: Option[BoundRow] = None)
