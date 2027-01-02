package marcel.forms

import marcel.async.Optimistic
import marcel.core.{EventId, Ref, RefTo, encodeAsMap}
import marcel.entity.{Patch, PatchSchema, PatchShape}
import marcel.i18n.Locale
import marcel.read.{DbBasis, SliceOne, TypedDb}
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
      val confirmed = PatchArg
        .rowOf(db.confirmed, schema, ref)
        .toOption
        .fold(Map.empty[String, Json])(valuesIn)
      val position = db.basis match
        case DbBasis.At(cursor) if !schema.entityDef.ephemeral => Some(cursor)
        case DbBasis.At(_) | DbBasis.Detached => None
      BoundRow(
        drafts = fields.flatMap(_.drafts(shown, locale)).toMap,
        shown = valuesIn(shown).map((path, value) =>
          path -> SeenValue(value, position.filter(_ => confirmed.get(path).contains(value)))
        ),
        confirmed = confirmed
      )
    }

  def patchJson(ref: Ref, edited: Map[String, Json], seen: Map[String, Json]): Json =
    PatchArg.encoded(schema, ref, byShapeField(edited), byShapeField(seen))

  private def byShapeField(values: Map[String, Json]): Map[String, Json] =
    fields.flatMap(field => values.get(field.path).map(field.shapeField -> _)).toMap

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

// `drafts` is keyed by draft key, the other maps by form path.
private[marcel] final case class BoundRow(
    drafts: Map[String, String],
    shown: Map[String, SeenValue],
    confirmed: Map[String, Json]
)

// `at` is a position only when the log holds `value` there.
private[marcel] final case class SeenValue(value: Json, at: Option[EventId])

private[marcel] final case class EditedRow(
    ref: Ref,
    bound: Option[BoundRow] = None,
    seen: Map[String, SeenValue] = Map.empty
):
  def boundTo(row: BoundRow, isHeld: String => Boolean): EditedRow =
    // The server never knows a provisional ref, so none is held.
    val held =
      seen.filter((path, seen) => isHeld(path) && Optimistic.scanLocalRefs(seen.value).isEmpty)
    copy(bound = Some(row), seen = row.shown ++ held)

  def seenValues: Map[String, Json] = seen.view.mapValues(_.value).toMap

// `refusedOver` is what the refused save took for the stored value.
private[marcel] final case class OpenConflict(
    refusedOver: Option[Json],
    error: ValidationError.Field
)
