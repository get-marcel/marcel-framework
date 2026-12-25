package marcel.contracts

import marcel.core.*
import marcel.forms.*
import marcel.schema.*
import marcel.values.*

import marcel.contracts.{CustomTypeSchemas, MarcelCodecSchemas, WireNames}
import marcel.contracts.ProductSchemas.{
  KindMember,
  field,
  kindTaggedUnion,
  member,
  nullableField,
  optionalField,
  product,
  singletonMember
}
import sttp.tapir.*
import sttp.tapir.Schema.SName
import sttp.tapir.SchemaType.{SProductField, SchemaWithValue}
import sttp.tapir.json.circe.*

import scala.reflect.ClassTag

// Schemas list fields because `SchemaWireCodecs` writes the wire by hand.
object SchemaContract:

  private val entityNameSchema: Schema[EntityName] = Schema.string[EntityName]

  private val versionSchema: Schema[Version] = Schema.schemaForInt.as[Version]

  private val enumNameSchema: Schema[EnumName] = Schema.string[EnumName]

  private val stringListSchema: Schema[List[String]] =
    MarcelCodecSchemas.requiredList(using Schema.schemaForString)

  private def requiredField[T <: FieldDef]: SProductField[T] =
    field[T, Boolean]("required", Schema.schemaForBoolean, _.required)

  given onDeleteRuleSchema: Schema[OnDeleteRule] =
    WireNames
      .schema(OnDeleteRule.values.toList)(OnDeleteRule.wireName)
      .name(SName("marcel.OnDeleteRule"))

  given intervalEndSchema: Schema[IntervalEnd] =
    WireNames
      .schema(IntervalEnd.values.toList)(IntervalEnd.wireName)
      .name(SName("marcel.IntervalEnd"))
      .description("Which end a person names: the last one included, or the one it ends on.")

  private val webhookHandshakeSchema: Schema[SchemaWebhookHandshake] =
    WireNames.schema(SchemaWebhookHandshake.values.toList)(SchemaWebhookHandshake.wireName)

  given fieldDefSchema: Schema[FieldDef] =
    def defaulted[T <: FieldDef: ClassTag, D](
        kind: String,
        defaultSchema: Schema[D],
        default: T => Option[D],
        extraFields: SProductField[T]*
    ): KindMember[FieldDef] =
      val defaultField = nullableField("default", defaultSchema, default)
      member[FieldDef, T](
        kind,
        product[T](
          s"marcel.FieldDefinition${kind.capitalize}",
          (requiredField[T] +: extraFields :+ defaultField)*
        )
      )
    def number(kind: String, numberKind: NumberKind): KindMember[FieldDef] =
      val numberSchema = product[FieldDef.Num](
        s"marcel.FieldDefinition${kind.capitalize}",
        requiredField[FieldDef.Num],
        nullableField("default", Schema.schemaForDouble, _.default)
      )
      KindMember(
        kind,
        numberSchema,
        {
          case value: FieldDef.Num if value.kind == numberKind =>
            Some(SchemaWithValue(numberSchema, value))
          case _ => None
        }
      )
    kindTaggedUnion[FieldDef](
      "marcel.FieldDefinition",
      defaulted[FieldDef.Str, String]("string", Schema.schemaForString, _.default),
      number("integer", NumberKind.Integer),
      number("number", NumberKind.Decimal),
      defaulted[FieldDef.Bool, Boolean]("boolean", Schema.schemaForBoolean, _.default),
      defaulted[FieldDef.DateOnly, String]("date", Schema.schemaForString, _.default),
      defaulted[FieldDef.DateTime, Long]("datetime", Schema.schemaForLong, _.default),
      defaulted[FieldDef.Money, Long](
        "money",
        Schema.schemaForLong,
        _.default,
        field("currency", Schema.schemaForString, _.currency)
      ),
      defaulted[FieldDef.Duration, Long]("duration", Schema.schemaForLong, _.default),
      defaulted[FieldDef.DateTimeInterval, DateTimeInterval](
        "datetimeInterval",
        CustomTypeSchemas.dateTimeIntervalSchema,
        _.default
      ),
      defaulted[FieldDef.DateInterval, DateInterval](
        "dateInterval",
        CustomTypeSchemas.dateIntervalSchema,
        _.default,
        field("end", intervalEndSchema, _.end)
      ),
      defaulted[FieldDef.MonthInterval, MonthInterval](
        "monthInterval",
        CustomTypeSchemas.monthIntervalSchema,
        _.default,
        field("end", intervalEndSchema, _.end)
      ),
      defaulted[FieldDef.TimeOfDayInterval, TimeOfDayInterval](
        "timeOfDayInterval",
        CustomTypeSchemas.timeOfDayIntervalSchema,
        _.default
      ),
      defaulted[FieldDef.Enum, String](
        "enum",
        Schema.schemaForString,
        _.default,
        field("enumName", enumNameSchema.description("The Scala enum's name."), _.enumName),
        field("values", stringListSchema, _.values)
      ),
      member[FieldDef, FieldDef.Ref](
        "ref",
        product[FieldDef.Ref](
          "marcel.FieldDefinitionRef",
          requiredField[FieldDef.Ref],
          field("entity", entityNameSchema, _.entity),
          optionalField("onDelete", onDeleteRuleSchema, explicitOnDelete)
        )
      ),
      member[FieldDef, FieldDef.File](
        "file",
        product[FieldDef.File](
          "marcel.FieldDefinitionFile",
          requiredField[FieldDef.File]
        )
      ),
      member[FieldDef, FieldDef.Json](
        "json",
        product[FieldDef.Json](
          "marcel.FieldDefinitionJson",
          requiredField[FieldDef.Json]
        )
      )
    )

  given fieldConstraintSchema: Schema[FieldConstraint] =
    def bare(kind: String, constraint: FieldConstraint): KindMember[FieldConstraint] =
      singletonMember(
        kind,
        product[FieldConstraint](s"marcel.FieldConstraint${kind.capitalize}"),
        constraint
      )
    def bounded[T <: FieldConstraint: ClassTag](
        kind: String,
        boundFields: SProductField[T]*
    ): KindMember[FieldConstraint] =
      member[FieldConstraint, T](
        kind,
        product[T](s"marcel.FieldConstraint${kind.capitalize}", boundFields*)
      )
    kindTaggedUnion[FieldConstraint](
      "marcel.FieldConstraint",
      bare("nonBlank", FieldConstraint.NonBlank),
      bounded[FieldConstraint.MinLength]("minLength", field("n", Schema.schemaForInt, _.n)),
      bounded[FieldConstraint.MaxLength]("maxLength", field("n", Schema.schemaForInt, _.n)),
      bare("positive", FieldConstraint.Positive),
      bare("nonNegative", FieldConstraint.NonNegative),
      bounded[FieldConstraint.Between](
        "between",
        field("min", Schema.schemaForInt, _.min),
        field("max", Schema.schemaForInt, _.max)
      ),
      bare("email", FieldConstraint.Email),
      bare("url", FieldConstraint.Url),
      bare("slug", FieldConstraint.Slug),
      bare("phone", FieldConstraint.Phone),
      singletonMember(
        "hexColor",
        product[FieldConstraint]("marcel.FieldConstraintHexColor")
          .description(
            "Requires # followed by exactly six ASCII hex digits; uppercase is accepted."
          ),
        FieldConstraint.HexColor
      ),
      bare("localTime", FieldConstraint.LocalTime),
      singletonMember(
        "yearWeek",
        product[FieldConstraint]("marcel.FieldConstraintYearWeek")
          .description("Requires an ISO week from 0001-W01 through 275760-W37."),
        FieldConstraint.YearWeek
      ),
      singletonMember(
        "yearMonth",
        product[FieldConstraint]("marcel.FieldConstraintYearMonth")
          .description("Requires a strict ISO yyyy-MM month; malformed months fail validation."),
        FieldConstraint.YearMonth
      )
    )

  given uniqueKeySchema: Schema[UniqueKey] =
    product[UniqueKey](
      "marcel.UniqueKey",
      field("fields", stringListSchema, _.fields),
      optionalField(
        "normalized",
        Schema.schemaForBoolean.validate(Validator.enumeration(List(true))),
        uniqueKey => Option.when(uniqueKey.normalized)(true)
      )
    )

  given entityDocSchema: Schema[SchemaEntityDoc] =
    product[SchemaEntityDoc](
      "marcel.AppSchemaEntity",
      field("name", entityNameSchema, _.name),
      field("version", versionSchema, _.version),
      field("fields", Schema.schemaForMap[FieldDef], _.fields),
      optionalField(
        "uniqueness",
        MarcelCodecSchemas.requiredList(using uniqueKeySchema),
        entity => Option.when(entity.uniqueness.nonEmpty)(entity.uniqueness)
      ),
      optionalField(
        "fieldConstraints",
        Schema.schemaForMap[List[FieldConstraint]](using
          MarcelCodecSchemas.requiredList(using fieldConstraintSchema)
        ),
        entity => Option.when(entity.fieldConstraints.nonEmpty)(entity.fieldConstraints)
      ),
      optionalField("visibility", Schema.schemaForString, _.visibility)
    ).description("One entity; uniqueness and fieldConstraints are omitted when empty.")

  given commandDocSchema: Schema[SchemaCommandDoc] =
    product[SchemaCommandDoc](
      "marcel.AppSchemaCommand",
      field("name", Schema.schemaForString, _.name)
    )

  given queryDocSchema: Schema[SchemaQueryDoc] =
    product[SchemaQueryDoc](
      "marcel.AppSchemaQuery",
      field("name", Schema.schemaForString, _.name)
    )

  given secretDocSchema: Schema[SchemaSecretDoc] =
    product[SchemaSecretDoc](
      "marcel.AppSchemaSecret",
      field("name", Schema.schemaForString, _.name),
      field("description", Schema.schemaForString, _.description),
      field(
        "present",
        Schema.schemaForBoolean.description("Whether the app booted with a value."),
        _.present
      ),
      field("masked", Schema.schemaForBoolean, _.masked)
    )

  given cronDocSchema: Schema[SchemaCronDoc] =
    product[SchemaCronDoc](
      "marcel.AppSchemaCron",
      field("key", Schema.schemaForString, _.key),
      field("schedule", Schema.schemaForString, _.schedule),
      field("produces", stringListSchema, _.produces),
      field("priority", Schema.schemaForInt, _.priority),
      nullableField("remainingRuns", Schema.schemaForInt, _.remainingRuns)
    )

  given webhookDocSchema: Schema[SchemaWebhookDoc] =
    product[SchemaWebhookDoc](
      "marcel.AppSchemaWebhook",
      field("name", Schema.schemaForString, _.name),
      field("path", Schema.schemaForString, _.path),
      field("handshake", webhookHandshakeSchema, _.handshake)
    )

  given schemaDocSchema: Schema[SchemaDoc] =
    product[SchemaDoc](
      "marcel.AppSchema",
      field("entities", MarcelCodecSchemas.requiredList(using entityDocSchema), _.entities),
      field("commands", MarcelCodecSchemas.requiredList(using commandDocSchema), _.commands),
      field("secrets", MarcelCodecSchemas.requiredList(using secretDocSchema), _.secrets),
      field("crons", MarcelCodecSchemas.requiredList(using cronDocSchema), _.crons),
      field("queries", MarcelCodecSchemas.requiredList(using queryDocSchema), _.queries),
      field("webhooks", MarcelCodecSchemas.requiredList(using webhookDocSchema), _.webhooks),
      field(
        "presenceTimeoutMs",
        Schema.schemaForLong.description("The app's presence timeout in milliseconds."),
        _.presenceTimeoutMs
      )
    )

  val appSchema: PublicEndpoint[Unit, Unit, SchemaDoc, Any] =
    endpoint.get
      .in(stringToPath("__marcel") / "schema")
      .out(jsonBody[SchemaDoc])
      .name("appSchema")
      .description("The app's entities, commands, queries, secrets, crons and webhooks.")

  val endpoints: List[AnyEndpoint] = List(appSchema)

  private def explicitOnDelete(reference: FieldDef.Ref): Option[OnDeleteRule] =
    Option.when(reference.onDelete != OnDeleteRule.defaultFor(reference.required))(
      reference.onDelete
    )
