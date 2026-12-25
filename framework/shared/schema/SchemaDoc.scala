package marcel.schema

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.values.*

import io.circe.{Decoder, Encoder, HCursor, Json, JsonObject}
import io.circe.syntax.*

final case class SchemaCommandDoc(name: String) derives MarcelCodec

/** One declared read-only query, surfaced over `/__marcel/schema` so App Supervision / Studio can
  * list the query surface alongside commands and entities.
  */
final case class SchemaQueryDoc(name: String) derives MarcelCodec

final case class SchemaSecretDoc(
    name: String,
    description: String,
    present: Boolean,
    masked: Boolean = true
) derives MarcelCodec

final case class SchemaCronDoc(
    key: String,
    schedule: String,
    produces: List[String],
    priority: Int,
    remainingRuns: Option[Int]
) derives MarcelCodec

/** The registration handshake a declared webhook answers, as reported over `/__marcel/schema`: the
  * name of its `WebhookChallenge` scheme, never the challenge's `Secret`.
  */
enum SchemaWebhookHandshake:
  case NoHandshake, MetaHub, SlackUrlVerification

object SchemaWebhookHandshake:
  // Lowercase wire spellings, matching the catalog names an app author writes
  // (`WebhookChallenge.metaHub`, ...). Same explicit-mapping style as `OnDeleteRule`.
  private[marcel] def wireName(handshake: SchemaWebhookHandshake): String = handshake match
    case NoHandshake => "none"
    case MetaHub => "metaHub"
    case SlackUrlVerification => "slackUrlVerification"

  given io.circe.Encoder[SchemaWebhookHandshake] = io.circe.Encoder[String].contramap(wireName)

  given io.circe.Decoder[SchemaWebhookHandshake] = io.circe
    .Decoder[String]
    .emap(raw =>
      values
        .find(wireName(_) == raw)
        .toRight(
          s"unknown SchemaWebhookHandshake: '$raw' (expected none|metaHub|slackUrlVerification)"
        )
    )

/** One declared inbound webhook, surfaced over `/__marcel/schema` so the Studio can show the public
  * URL to paste into the provider's dashboard. `path` is app-relative (`/webhooks/<name>`); the
  * full public URL is `https://<slug>.<domain><path>`. `handshake` says whether pasting that URL is
  * enough or the provider will first call it with a challenge the app already answers.
  */
final case class SchemaWebhookDoc(
    name: String,
    path: String,
    handshake: SchemaWebhookHandshake
) derives MarcelCodec

final case class SchemaEntityDoc(
    name: EntityName,
    version: Version,
    fields: Map[String, FieldDef],
    uniqueness: List[UniqueKey] = Nil,
    fieldConstraints: Map[String, List[FieldConstraint]] = Map.empty,
    /** One-line effective-visibility description from the app's read policy (`ReadRule.rendered`).
      * `None` when the schema is built without a policy in hand (tests, dynamic admin paths).
      */
    visibility: Option[String] = None
)

object SchemaEntityDoc:
  import SchemaWireCodecs.given

  def fromEntityDef(
      ed: EntityDef[?],
      version: Version,
      visibility: Option[String] = None
  ): SchemaEntityDoc =
    SchemaEntityDoc(
      name = ed.name,
      version = version,
      fields = ed.fields,
      uniqueness = ed.uniqueness,
      fieldConstraints = ed.fieldConstraints,
      visibility = visibility
    )

  given Encoder[SchemaEntityDoc] = Encoder.AsObject.instance { ed =>
    val base = JsonObject(
      "name" -> ed.name.asJson,
      "version" -> ed.version.asJson,
      "fields" -> ed.fields.asJson
    )
    val withUniqueness =
      if ed.uniqueness.isEmpty then base
      else base.add("uniqueness", ed.uniqueness.asJson)
    val withConstraints =
      if ed.fieldConstraints.isEmpty then withUniqueness
      else withUniqueness.add("fieldConstraints", ed.fieldConstraints.asJson)
    ed.visibility match
      case Some(v) => withConstraints.add("visibility", Json.fromString(v))
      case None => withConstraints
  }

  given Decoder[SchemaEntityDoc] = Decoder.instance { c =>
    for
      name <- c.get[EntityName]("name")
      version <- c.get[Version]("version")
      fields <- c.get[Map[String, FieldDef]]("fields")
      uniqueness <- c.getOrElse[List[UniqueKey]]("uniqueness")(Nil)
      fieldConstraints <- c.getOrElse[Map[String, List[FieldConstraint]]]("fieldConstraints")(
        Map.empty
      )
      visibility <- c.getOrElse[Option[String]]("visibility")(None)
    yield SchemaEntityDoc(name, version, fields, uniqueness, fieldConstraints, visibility)
  }

final case class SchemaDoc(
    entities: List[SchemaEntityDoc],
    commands: List[SchemaCommandDoc],
    secrets: List[SchemaSecretDoc],
    crons: List[SchemaCronDoc] = Nil,
    queries: List[SchemaQueryDoc] = Nil,
    webhooks: List[SchemaWebhookDoc] = Nil,
    // The app's clamped `MarcelApp.presenceTimeout`, in milliseconds.
    presenceTimeoutMs: Long = 0
) derives MarcelCodec:
  def withSecretsUnbound: SchemaDoc = copy(secrets = secrets.map(_.copy(present = false)))

object SchemaWireCodecs:
  private def defaulted[D: Encoder](kind: String, required: Boolean, default: Option[D]): Json =
    Json.obj("kind" -> kind.asJson, "required" -> required.asJson, "default" -> default.asJson)

  given Encoder[FieldDef] = Encoder.instance {
    case FieldDef.Str(r, d) => defaulted("string", r, d)
    case FieldDef.Num(r, NumberKind.Integer, d) => defaulted("integer", r, d)
    case FieldDef.Num(r, NumberKind.Decimal, d) => defaulted("number", r, d)
    case FieldDef.Bool(r, d) => defaulted("boolean", r, d)
    case FieldDef.DateOnly(r, d) => defaulted("date", r, d)
    case FieldDef.DateTime(r, d) => defaulted("datetime", r, d)
    case FieldDef.Money(r, c, d) =>
      Json.obj(
        "kind" -> "money".asJson,
        "required" -> r.asJson,
        "currency" -> c.asJson,
        "default" -> d.asJson
      )
    case FieldDef.Duration(r, d) => defaulted("duration", r, d)
    case FieldDef.DateTimeInterval(r, d) => defaulted("datetimeInterval", r, d)
    case FieldDef.DateInterval(r, end, d) =>
      defaulted("dateInterval", r, d).deepMerge(Json.obj("end" -> end.asJson))
    case FieldDef.MonthInterval(r, end, d) =>
      defaulted("monthInterval", r, d).deepMerge(Json.obj("end" -> end.asJson))
    case FieldDef.TimeOfDayInterval(r, d) => defaulted("timeOfDayInterval", r, d)
    case FieldDef.Enum(r, enumName, vs, d) =>
      Json.obj(
        "kind" -> "enum".asJson,
        "required" -> r.asJson,
        "enumName" -> enumName.asJson,
        "values" -> vs.asJson,
        "default" -> d.asJson
      )
    case FieldDef.Ref(r, e, od) =>
      val base = Json.obj("kind" -> "ref".asJson, "required" -> r.asJson, "entity" -> e.asJson)
      if od == OnDeleteRule.defaultFor(r) then base
      else base.deepMerge(Json.obj("onDelete" -> od.asJson))
    case FieldDef.File(r) =>
      Json.obj("kind" -> "file".asJson, "required" -> r.asJson)
    case FieldDef.Json(r) =>
      Json.obj("kind" -> "json".asJson, "required" -> r.asJson)
  }

  given Decoder[FieldDef] = Decoder.instance { c =>
    c.get[String]("kind").flatMap {
      case "string" => defaultedKind[String](c)(FieldDef.Str.apply)
      case "integer" => defaultedKind[Double](c)(FieldDef.Num(_, NumberKind.Integer, _))
      case "number" => defaultedKind[Double](c)(FieldDef.Num(_, NumberKind.Decimal, _))
      case "boolean" => defaultedKind[Boolean](c)(FieldDef.Bool.apply)
      case "date" => defaultedKind[String](c)(FieldDef.DateOnly.apply)
      case "datetime" => defaultedKind[Long](c)(FieldDef.DateTime.apply)
      case "duration" => defaultedKind[Long](c)(FieldDef.Duration.apply)
      case "money" =>
        for
          r <- required(c)
          currency <- c.get[String]("currency")
          default <- c.get[Option[Long]]("default")
        yield FieldDef.Money(r, currency, default)
      case "enum" =>
        for
          r <- required(c)
          enumName <- c.get[EnumName]("enumName")
          values <- c.get[List[String]]("values")
          default <- c.get[Option[String]]("default")
        yield FieldDef.Enum(r, enumName, values, default)
      case "ref" =>
        for
          r <- required(c)
          entity <- c.get[EntityName]("entity")
          onDelete <- c
            .get[Option[OnDeleteRule]]("onDelete")
            .map(_.getOrElse(OnDeleteRule.defaultFor(r)))
        yield FieldDef.Ref(r, entity, onDelete)
      case "datetimeInterval" =>
        defaultedKind[DateTimeInterval](c)(FieldDef.DateTimeInterval.apply)
      case "dateInterval" =>
        c.get[IntervalEnd]("end")
          .flatMap(end =>
            defaultedKind[DateInterval](c)(FieldDef.DateInterval(_, end, _))(using
              DateInterval.wire(end).decoder
            )
          )
      case "monthInterval" =>
        c.get[IntervalEnd]("end")
          .flatMap(end =>
            defaultedKind[MonthInterval](c)(FieldDef.MonthInterval(_, end, _))(using
              MonthInterval.wire(end).decoder
            )
          )
      case "timeOfDayInterval" =>
        defaultedKind[TimeOfDayInterval](c)(FieldDef.TimeOfDayInterval.apply)
      case "file" =>
        required(c).map(FieldDef.File.apply)
      case "json" =>
        required(c).map(FieldDef.Json.apply)
      case other =>
        Left(io.circe.DecodingFailure(s"unknown FieldDef kind: $other", c.history))
    }
  }

  given Encoder[FieldConstraint] = Encoder.instance {
    case FieldConstraint.NonBlank =>
      Json.obj("kind" -> "nonBlank".asJson)
    case FieldConstraint.MinLength(n) =>
      Json.obj("kind" -> "minLength".asJson, "n" -> n.asJson)
    case FieldConstraint.MaxLength(n) =>
      Json.obj("kind" -> "maxLength".asJson, "n" -> n.asJson)
    case FieldConstraint.Positive =>
      Json.obj("kind" -> "positive".asJson)
    case FieldConstraint.NonNegative =>
      Json.obj("kind" -> "nonNegative".asJson)
    case FieldConstraint.Between(min, max) =>
      Json.obj("kind" -> "between".asJson, "min" -> min.asJson, "max" -> max.asJson)
    case FieldConstraint.Email =>
      Json.obj("kind" -> "email".asJson)
    case FieldConstraint.Url =>
      Json.obj("kind" -> "url".asJson)
    case FieldConstraint.Slug =>
      Json.obj("kind" -> "slug".asJson)
    case FieldConstraint.Phone =>
      Json.obj("kind" -> "phone".asJson)
    case FieldConstraint.HexColor =>
      Json.obj("kind" -> "hexColor".asJson)
    case FieldConstraint.LocalTime =>
      Json.obj("kind" -> "localTime".asJson)
    case FieldConstraint.YearMonth =>
      Json.obj("kind" -> "yearMonth".asJson)
    case FieldConstraint.YearWeek =>
      Json.obj("kind" -> "yearWeek".asJson)
  }

  given Decoder[FieldConstraint] = Decoder.instance { c =>
    c.get[String]("kind").flatMap {
      case "nonBlank" => Right(FieldConstraint.NonBlank)
      case "minLength" => c.get[Int]("n").map(FieldConstraint.MinLength.apply)
      case "maxLength" => c.get[Int]("n").map(FieldConstraint.MaxLength.apply)
      case "positive" => Right(FieldConstraint.Positive)
      case "nonNegative" => Right(FieldConstraint.NonNegative)
      case "between" =>
        for
          min <- c.get[Int]("min")
          max <- c.get[Int]("max")
        yield FieldConstraint.Between(min, max)
      case "email" => Right(FieldConstraint.Email)
      case "url" => Right(FieldConstraint.Url)
      case "slug" => Right(FieldConstraint.Slug)
      case "phone" => Right(FieldConstraint.Phone)
      case "hexColor" => Right(FieldConstraint.HexColor)
      case "localTime" => Right(FieldConstraint.LocalTime)
      case "yearMonth" => Right(FieldConstraint.YearMonth)
      case "yearWeek" => Right(FieldConstraint.YearWeek)
      case other =>
        Left(io.circe.DecodingFailure(s"unknown FieldConstraint kind: $other", c.history))
    }
  }

  given Encoder[UniqueKey] =
    Encoder.AsObject.instance { k =>
      val base = JsonObject("fields" -> k.fields.asJson)
      if k.normalized then base.add("normalized", Json.True) else base
    }

  given Decoder[UniqueKey] =
    Decoder.instance { c =>
      for
        fields <- c.get[List[String]]("fields")
        normalized <- c.getOrElse[Boolean]("normalized")(false)
      yield UniqueKey(fields, normalized)
    }

  private def required(c: HCursor): Decoder.Result[Boolean] =
    c.get[Boolean]("required")

  private def defaultedKind[D: Decoder](c: HCursor)(
      build: (Boolean, Option[D]) => FieldDef
  ): Decoder.Result[FieldDef] =
    for
      isRequired <- required(c)
      default <- c.get[Option[D]]("default")
    yield build(isRequired, default)
