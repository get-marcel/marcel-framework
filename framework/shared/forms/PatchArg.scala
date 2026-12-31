package marcel.forms

import marcel.core.{Ref, RefTo, encodeAsMap}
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
    PatchArg.rowOf(db, schema, ref).map { shown =>
      val confirmed = PatchArg.rowOf(db.confirmed, schema, ref).toOption
      BoundRow(
        drafts = fields.flatMap(_.drafts(shown, locale)).toMap,
        shown = valuesIn(shown),
        confirmed = confirmed.fold(Map.empty)(valuesIn)
      )
    }

  /** `edited` is keyed by shape field; `seen` by form path. */
  def patchJson(ref: Ref, edited: Map[String, Json], seen: Map[String, Json]): Json =
    val shown = fields.flatMap(field => seen.get(field.path).map(field.shapeField -> _)).toMap
    PatchArg.encoded(schema, ref, edited, shown)

  private def valuesIn(row: Map[String, Json]): Map[String, Json] =
    fields.map(field => field.path -> field.valueIn(row)).toMap

private[marcel] object PatchArg:
  final case class Field[B](
      shapeField: String,
      definition: SchemaFormField,
      formField: FormField[B],
      schemaField: PatchSchema.Field[B]
  ):
    def path: String = definition.name

    def drafts(row: Map[String, Json], locale: Locale): Map[String, String] =
      formField
        .draft(schemaField.decodedIn(row, shapeField), locale)
        .entries(path)
        .map((key, raw) => key.toString -> raw)

    def valueIn(row: Map[String, Json]): Json = schemaField.valueIn(row, shapeField)

    def canonical(json: Json): Option[Json] =
      schemaField.codec.decodeJson(json).toOption.map(schemaField.codec(_))

    def decoded(json: Json): B = schemaField.codec.decodeJson(json).fold(throw _, identity)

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

  private def rowOf(
      db: TypedDb[?],
      schema: PatchSchema[?],
      ref: Ref
  ): SliceOne[Map[String, Json]] =
    val entityDef = schema.entityDef
    db.findOne(entityDef, ref).map(row => encodeAsMap(row)(using entityDef.encoder))

  private def encoded[S](
      schema: PatchSchema[S],
      ref: Ref,
      edited: Map[String, Json],
      seen: Map[String, Json]
  ): Json =
    Patch(schema, RefTo[PatchShape.EntityOf[S]](ref.value), edited, seen).asJson

/** `shown` holds the displayed row's values and `confirmed` the server's, both by form path. */
private[marcel] final case class BoundRow(
    drafts: Map[String, String],
    shown: Map[String, Json],
    confirmed: Map[String, Json]
)

/** `seen` holds, by form path, the value each field showed before the person edited it. `refused`
  * holds what `seen` was for each field of the last save refused as an edit conflict.
  */
private[marcel] final case class EditedRow(
    ref: Ref,
    bound: Option[BoundRow] = None,
    seen: Map[String, Json] = Map.empty,
    refused: Map[String, Json] = Map.empty
):
  /** `isHeld` tells the fields whose `seen` value the person's edit rests on. */
  def boundTo(row: BoundRow, isHeld: String => Boolean): EditedRow =
    val held = seen.filter((path, _) => isHeld(path))
    copy(bound = Some(row), seen = row.shown.filterNot((path, _) => isHeld(path)) ++ held)
