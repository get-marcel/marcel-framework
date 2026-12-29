package marcel.read

import marcel.core.{EntityDef, EntityInstance, FieldDef}

import io.circe.{DecodingFailure, Json, JsonObject}

import scala.util.Try

/** What the column of a field holds: `scalar`, which reads back as JSON equal to `json`. */
private[marcel] final case class StoredField(json: Json, scalar: StoredScalar)

private[marcel] object StoredField:
  /** The present fields of `instance` as the columns of its table hold them: in the encoded form of
    * the decoded value, but a `FieldDef.Json` field as it was written. A Left when `instance` does
    * not decode, or when a column cannot hold what its field encodes to.
    */
  def allOf(
      definition: EntityDef[?],
      instance: EntityInstance
  ): Either[QueryDecodeFailure, Map[String, StoredField]] =
    encodedInstance(definition, instance).flatMap(of(definition, instance, _))

  /** The same for an `instance` that decodes to a value which encodes to `encoded`. */
  def of(
      definition: EntityDef[?],
      instance: EntityInstance,
      encoded: Json
  ): Either[QueryDecodeFailure, Map[String, StoredField]] =
    encoded.asObject
      .toRight(QueryDecodeFailure(DecodingFailure("the record encodes to no JSON object", Nil)))
      .flatMap(fields => fromEncoded(definition, instance, fields))

  /** The decoded `instance`, or why columns cannot hold it. */
  def held[A](
      definition: EntityDef[A],
      instance: EntityInstance
  ): Either[QueryDecodeFailure, A] =
    for
      value <- decodeInstance(instance)(using definition.decoder)
      encoded <- Try(definition.encoder(value)).toEither.left.map(error =>
        QueryDecodeFailure(DecodingFailure(error.toString, Nil))
      )
      _ <- of(definition, instance, encoded)
    yield value

  private def fromEncoded(
      definition: EntityDef[?],
      instance: EntityInstance,
      encoded: JsonObject
  ): Either[QueryDecodeFailure, Map[String, StoredField]] =
    val stored = Map.newBuilder[String, StoredField]
    val fields = definition.fields.iterator
    var failure = Option.empty[QueryDecodeFailure]
    // Runs for every row of a boot, where a traverse costs as much as the codec.
    while failure.isEmpty && fields.hasNext do
      val (name, field) = fields.next()
      val form = ColumnForm.of(field)
      valueOf(name, field, instance, encoded).foreach(value =>
        form.write(value) match
          case Some(scalar) => stored += name -> StoredField(jsonOf(form, value, scalar), scalar)
          case None => failure = Some(unheld(name, form))
      )
    failure.toLeft(stored.result())

  private def valueOf(
      name: String,
      field: FieldDef,
      instance: EntityInstance,
      encoded: JsonObject
  ): Option[Json] =
    val written = field match
      case FieldDef.Json(_) => presentIn(instance, name)
      case _ => None
    written.orElse(encoded(name).filterNot(_.isNull))

  // Reading a document again would only parse the text that was just written.
  private def jsonOf(form: ColumnForm, value: Json, scalar: StoredScalar): Json =
    if form == ColumnForm.Document then value else form.read(scalar)

  def presentIn(fields: Map[String, Json], name: String): Option[Json] =
    fields.get(name).filterNot(_.isNull)

  private def unheld(field: String, form: ColumnForm): QueryDecodeFailure =
    QueryDecodeFailure(
      DecodingFailure(s"field $field encodes to a value that a column of $form cannot hold", Nil)
    )
