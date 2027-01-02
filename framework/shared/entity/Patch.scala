package marcel.entity

import marcel.codec.EpochMillis
import marcel.core.{Entity, EntityDef, RefTo, encodeAsMap}
import marcel.forms.FormPath
import marcel.macros.PatchShapeMacro

import cats.syntax.traverse.*
import io.circe.{ACursor, Codec, Decoder, DecodingFailure, Encoder, Json, JsonObject}
import io.circe.syntax.*

import scala.annotation.{implicitNotFound, publicInBinary}
import scala.compiletime.{constValue, erasedValue, summonInline}
import scala.deriving.Mirror

/** The fields of entity `E` a person edits together. Each field repeats an `E` field with the same
  * type; `derives PatchSchema` rejects the shape where it is declared when a field is missing from
  * `E`, has another type, is framework-managed or the `@ownedBy` owner, or holds a `SensitiveValue`
  * at any depth, and when `E` is a system entity. A shape holding the workflow status fails when
  * its schema is first used.
  *
  * {{{
  * case class TaskDetails(title: NonEmptyString, description: Option[String])
  *     extends PatchShape[Task] derives PatchSchema
  * }}}
  */
trait PatchShape[E]

object PatchShape:
  type EntityOf[S] = S match
    case PatchShape[e] => e

@implicitNotFound("${S} needs `derives PatchSchema` beside `extends PatchShape[<Entity>]`.")
final class PatchSchema[S] @publicInBinary private[marcel] (
    shape: String,
    entity: MarcelEntity[?],
    private[marcel] val fields: Map[String, PatchSchema.Field[?]]
):
  private[marcel] def entityDef: EntityDef[?] = entity.entityDef

  private[marcel] def field[B](path: FormPath[S, B]): PatchSchema.Field[B] =
    fields(path.name).asInstanceOf[PatchSchema.Field[B]]

  private[marcel] def valuesIn(row: Map[String, Json]): Map[String, Json] =
    fields.map((name, field) => name -> field.valueIn(row, name))

  entityDef.workflow.foreach(workflow =>
    require(
      !fields.contains(workflow.field),
      s"PatchShape $shape: '${workflow.field}' is the workflow status of ${entityDef.name}; " +
        "change it through a transition."
    )
  )

object PatchSchema:
  private[marcel] final case class Field[B](codec: Codec[B], isOptional: Boolean):
    def decodedIn(row: Map[String, Json], name: String): B =
      codec.decodeJson(row.getOrElse(name, Json.Null)).fold(throw _, identity)

    def valueIn(row: Map[String, Json], name: String): Json = codec(decodedIn(row, name))

    def isSame(left: Json, right: Json): Boolean =
      EncodedValue.areSame(left, right)(codec.decodeJson(_))

  inline def derived[S](using shape: Mirror.ProductOf[S]): PatchSchema[S] =
    PatchSchema[S](
      constValue[shape.MirroredLabel],
      checkedEntity[S],
      fieldsOf[shape.MirroredElemLabels, shape.MirroredElemTypes].toMap
    )

  private inline def checkedEntity[S]: MarcelEntity[?] = ${ PatchShapeMacro.checkedEntity[S] }

  private inline def fieldsOf[Names <: Tuple, Types <: Tuple]: List[(String, Field[?])] =
    import EpochMillis.given
    inline erasedValue[(Names, Types)] match
      case _: (EmptyTuple, EmptyTuple) => Nil
      case _: ((name *: names), (field *: fields)) =>
        val codec = Codec.from(summonInline[Decoder[field]], summonInline[Encoder[field]])
        (constValue[name].toString -> Field(codec, isOptional[field])) :: fieldsOf[names, fields]

  private inline def isOptional[B]: Boolean =
    inline erasedValue[B] match
      case _: Option[?] => true
      case _ => false

/** One edit of one entity row: its ref and only the fields the edit changes. A field the patch
  * leaves out keeps its latest stored value. A patch built from the row on screen also carries the
  * value each changed field had there, which the command compares with the stored one.
  *
  * On the wire it is `{"ref": "...", "fields": {...}, "seen": {...}}`: a name absent from `fields`
  * is untouched, `null` clears an optional field, and `seen` is left out when nothing was seen. A
  * form leaves out of `seen` each field whose log position it sends beside the arguments.
  *
  * {{{
  * Patch.fromRow[TaskDetails](task).set(_.title, title).clear(_.description)
  * }}}
  */
final class Patch[S] @publicInBinary private[marcel] (
    private[marcel] val schema: PatchSchema[S],
    private[marcel] val rowRef: RefTo[PatchShape.EntityOf[S]],
    private[marcel] val fields: Map[String, Json],
    shown: Map[String, Json]
):
  private[marcel] lazy val seen: Map[String, Json] =
    shown.filter((name, _) => fields.contains(name))

  def ref: RefTo[PatchShape.EntityOf[S]] = rowRef

  def isEmpty: Boolean = fields.isEmpty

  /** Throws `IllegalArgumentException` when `value` encodes as `null` on a required field. */
  inline def set[B, V](inline field: S => B, value: V)(using conforms: V <:< B): Patch[S] =
    withField(FormPath.field(field), conforms(value))

  inline def clear[B](inline field: S => Option[B]): Patch[S] =
    withJson(FormPath.field(field).name, Json.Null)

  /** `None` when the field is untouched; a cleared optional field reads `Some(None)`. */
  inline def get[B](inline field: S => B): Option[B] =
    valueOf(FormPath.field(field))

  @publicInBinary private[marcel] def withField[B](path: FormPath[S, B], value: B): Patch[S] =
    val field = schema.field(path)
    val json = field.codec(value)
    require(!json.isNull || field.isOptional, Patch.requiredMessage(path.name))
    withJson(path.name, json)

  @publicInBinary private[marcel] def withJson(name: String, json: Json): Patch[S] =
    Patch(schema, ref, fields.updated(name, json), shown)

  private[marcel] def withoutSeen(names: Set[String]): Patch[S] =
    Patch(schema, ref, fields, shown -- names)

  @publicInBinary private[marcel] def valueOf[B](path: FormPath[S, B]): Option[B] =
    fields
      .get(path.name)
      .map(json => schema.field(path).codec.decodeJson(json).fold(throw _, identity))

  override def equals(other: Any): Boolean = other match
    case that: Patch[?] =>
      that.schema.entityDef.name == schema.entityDef.name && that.ref == ref &&
      that.fields == fields && that.seen == seen
    case _ => false

  override def hashCode: Int = (schema.entityDef.name, ref, fields, seen).hashCode

  override def toString: String =
    s"Patch(${schema.entityDef.name}, ${ref.value}, $fields, seen = $seen)"

object Patch:
  /** A patch that does not know what the person saw. A command that answers `Reject` to a conflict
    * refuses it; build that command's patch with [[fromRow]].
    */
  def of[S](ref: RefTo[PatchShape.EntityOf[S]])(using schema: PatchSchema[S]): Patch[S] =
    Patch(schema, ref, Map.empty, Map.empty)

  /** A patch of the row on screen, carrying the value each field it changes had there. */
  def fromRow[S](row: PatchShape.EntityOf[S])(using
      schema: PatchSchema[S],
      isEntity: PatchShape.EntityOf[S] <:< Entity[?]
  ): Patch[S] =
    val entityDef = schema.entityDef.asInstanceOf[EntityDef[PatchShape.EntityOf[S]]]
    val shown = schema.valuesIn(encodeAsMap(row)(using entityDef.encoder))
    Patch(schema, RefTo(isEntity(row).id.value), Map.empty, shown)

  given encoder[S]: Encoder.AsObject[Patch[S]] = Encoder.AsObject.instance(patch =>
    JsonObject.fromIterable(
      List("ref" -> patch.ref.value.asJson, "fields" -> Json.fromFields(patch.fields)) ++
        Option.when(patch.seen.nonEmpty)("seen" -> Json.fromFields(patch.seen))
    )
  )

  /** Stores each field as its codec re-encodes it, so input a field type normalizes on decode (an
    * `Email`'s case and whitespace) is stored in its canonical form.
    */
  given decoder[S](using schema: PatchSchema[S]): Decoder[Patch[S]] = Decoder.instance { cursor =>
    for
      ref <- cursor.get[RefTo[PatchShape.EntityOf[S]]]("ref")
      fields <- canonicalFields(schema, cursor.downField("fields"))
      seen <- cursor.downField("seen").success.fold(Right(Map.empty))(canonicalFields(schema, _))
    yield Patch(schema, ref, fields, seen)
  }

  private def requiredMessage(name: String): String =
    s"'$name' is required and cannot be cleared"

  private def canonicalFields[S](
      schema: PatchSchema[S],
      fields: ACursor
  ): Decoder.Result[Map[String, Json]] =
    fields
      .as[JsonObject]
      .flatMap(_.keys.toList.traverse(canonicalField(schema, fields, _)))
      .map(_.toMap)

  private def canonicalField[S](
      schema: PatchSchema[S],
      fields: ACursor,
      name: String
  ): Decoder.Result[(String, Json)] =
    val cursor = fields.downField(name)
    schema.fields.get(name) match
      case None => Left(DecodingFailure(s"'$name' is not an editable field", cursor.history))
      case Some(field) if cursor.focus.exists(_.isNull) && !field.isOptional =>
        Left(DecodingFailure(requiredMessage(name), cursor.history))
      case Some(field) => reencoded(field.codec, cursor).map(name -> _)

  private def reencoded[B](codec: Codec[B], field: ACursor): Decoder.Result[Json] =
    codec.tryDecode(field).map(codec(_))
