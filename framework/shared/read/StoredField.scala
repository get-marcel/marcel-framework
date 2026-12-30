package marcel.read

import marcel.codec.MarcelCodec
import marcel.core.{AppCodeFailure, EntityDef, EntityInstance, FieldDef}

import io.circe.{Encoder, Json, JsonObject}

/** What the column of a field holds: `scalar`, which reads back as JSON equal to `json`. */
private[marcel] final case class StoredField(json: Json, scalar: StoredScalar)

private[marcel] final case class DecodedRecord[A](value: A, fields: Map[String, StoredField])

private[marcel] object StoredField:
  import UnstorableRecord.*

  /** A field is held in the encoded form of its decoded value, but a `FieldDef.Json` field as it
    * was written.
    */
  def decode[A](
      definition: EntityDef[A],
      instance: EntityInstance
  ): Either[UnstorableRecord, DecodedRecord[A]] =
    AppCodeFailure
      .caught(
        decodeInstance(instance)(using definition.decoder)
          .map(value => value -> definition.encoder(value))
      )
      .fold(error => Left(CodecThrew(error)), _.left.map(Undecodable(_)))
      .flatMap((value, encoded) =>
        encoded.asObject
          .toRight(EncodedToNoObject)
          .flatMap(fromEncoded(definition, instance, _))
          .map(DecodedRecord(value, _))
      )

  def allOf(
      definition: EntityDef[?],
      instance: EntityInstance
  ): Either[UnstorableRecord, Map[String, StoredField]] =
    decode(definition, instance).map(_.fields)

  /** A definition that decodes only `fields` of a record, each to its encoded form. None when the
    * codec of the whole record was written by hand.
    */
  def partialDefinition(
      definition: EntityDef[?],
      fields: List[String]
  ): Option[EntityDef[JsonObject]] = definition.decoder match
    case codec: MarcelCodec.Impl[?] =>
      codec
        .partial(fields)
        .map(decoder =>
          EntityDef(
            definition.name,
            definition.fields.filter((name, _) => fields.contains(name))
          )(using decoder, Encoder.encodeJsonObject)
        )
    case _ => None

  private def fromEncoded(
      definition: EntityDef[?],
      instance: EntityInstance,
      encoded: JsonObject
  ): Either[UnstorableRecord, Map[String, StoredField]] =
    val stored = Map.newBuilder[String, StoredField]
    val fields = definition.fields.iterator
    var refusal = Option.empty[UnstorableRecord]
    // Runs for every row of a boot, where a traverse costs as much as the codec.
    while refusal.isEmpty && fields.hasNext do
      val (name, field) = fields.next()
      val form = ColumnForm.of(field)
      valueOf(name, field, instance, encoded) match
        case Some(value) if !value.isNull =>
          form.write(value) match
            case Some(scalar) => stored += name -> StoredField(jsonOf(form, value, scalar), scalar)
            case None => refusal = Some(ValueUnheld(name))
        case written =>
          // Infinity encodes to null, and a null column would read back as no number.
          val mustWrite = written.isEmpty || field.required || form == ColumnForm.Real
          if mustWrite && presentIn(instance, name).isDefined then refusal = Some(ValueLost(name))
    refusal.toLeft(stored.result())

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
