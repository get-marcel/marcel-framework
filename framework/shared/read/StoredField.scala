package marcel.read

import marcel.core.{EntityDef, EntityInstance, FieldDef}

import io.circe.{DecodingFailure, Json, JsonObject}

import scala.util.Try

/** What the column of a field holds: `scalar`, which reads back as JSON equal to `json`. */
private[marcel] final case class StoredField(json: Json, scalar: StoredScalar)

/** A decoded record, with what the columns of its table hold for its present fields. */
private[marcel] final case class DecodedRecord[A](value: A, fields: Map[String, StoredField])

private[marcel] object StoredField:
  /** A field is held in the encoded form of its decoded value, but a `FieldDef.Json` field as it
    * was written. A Left when `instance` does not decode, when its codec throws or leaves out a
    * value, or when a column cannot hold what a field encodes to.
    */
  def decode[A](
      definition: EntityDef[A],
      instance: EntityInstance
  ): Either[QueryDecodeFailure, DecodedRecord[A]] =
    Try(
      decodeInstance(instance)(using definition.decoder)
        .map(value => value -> definition.encoder(value))
    ).toEither.left
      .map(error => failure(error.toString))
      .flatten
      .flatMap((value, encoded) =>
        encoded.asObject
          .toRight(failure("the record encodes to no JSON object"))
          .flatMap(fromEncoded(definition, instance, _))
          .map(DecodedRecord(value, _))
      )

  def allOf(
      definition: EntityDef[?],
      instance: EntityInstance
  ): Either[QueryDecodeFailure, Map[String, StoredField]] =
    decode(definition, instance).map(_.fields)

  private def fromEncoded(
      definition: EntityDef[?],
      instance: EntityInstance,
      encoded: JsonObject
  ): Either[QueryDecodeFailure, Map[String, StoredField]] =
    val stored = Map.newBuilder[String, StoredField]
    val fields = definition.fields.iterator
    var refusal = Option.empty[QueryDecodeFailure]
    // Runs for every row of a boot, where a traverse costs as much as the codec.
    while refusal.isEmpty && fields.hasNext do
      val (name, field) = fields.next()
      val form = ColumnForm.of(field)
      valueOf(name, field, instance, encoded) match
        case Some(value) if !value.isNull =>
          form.write(value) match
            case Some(scalar) => stored += name -> StoredField(jsonOf(form, value, scalar), scalar)
            case None => refusal = Some(unheld(name, form))
        case None if presentIn(instance, name).isDefined =>
          refusal = Some(failure(s"field $name has a value that its codec leaves out"))
        case _ => ()
    refusal.toLeft(stored.result())

  // None when the encoded record lacks the field.
  private def valueOf(
      name: String,
      field: FieldDef,
      instance: EntityInstance,
      encoded: JsonObject
  ): Option[Json] =
    val written = field match
      case FieldDef.Json(_) => presentIn(instance, name)
      case _ => None
    written.orElse(encoded(name))

  // Reading a document again would only parse the text that was just written.
  private def jsonOf(form: ColumnForm, value: Json, scalar: StoredScalar): Json =
    if form == ColumnForm.Document then value else form.read(scalar)

  def presentIn(fields: Map[String, Json], name: String): Option[Json] =
    fields.get(name).filterNot(_.isNull)

  private def unheld(field: String, form: ColumnForm): QueryDecodeFailure =
    failure(s"field $field encodes to a value that a column of $form cannot hold")

  private def failure(message: String): QueryDecodeFailure =
    QueryDecodeFailure(DecodingFailure(message, Nil))
