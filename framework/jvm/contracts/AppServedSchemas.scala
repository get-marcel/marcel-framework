package marcel.contracts

import io.circe.Encoder
import marcel.core.{EntityName, OperationError, Ref}
import marcel.server.{OperationRejectedBody, RenderedOperationError}
import marcel.policy.PermissionScope
import marcel.appaccess.{
  AdmissionRoles,
  EntryOverview,
  InspectedStanding,
  InvitationDelivery,
  ManagementReach,
  PeopleAuthority,
  PeopleGrants,
  ScopeOrigin,
  SignInMethod
}
import marcel.auth.LoginMethod
import marcel.i18n.{Arg, DateFormat, Message}
import sttp.tapir.Schema
import sttp.tapir.Schema.SName
import sttp.tapir.SchemaType.{SProductField, SchemaWithValue}

import java.time.LocalDate
import scala.reflect.ClassTag

import MarcelCodecSchemas.given
import ProductSchemas.{
  KindMember,
  field,
  kindTaggedUnion,
  member,
  optionalField,
  product,
  singletonMember
}

// What apps write; the decoders also read older or looser shapes.
object AppServedSchemas:

  given loginMethodSchema: Schema[LoginMethod] =
    WireNames.schema(LoginMethod.values.toList)(_.wire).name(SName("marcel.auth.LoginMethod"))

  private val entityNameSchema: Schema[EntityName] = Schema.string[EntityName]

  private val refSchema: Schema[Ref] = Schema.string[Ref]

  given argSchema: Schema[Arg] =
    def valueMember[M <: Arg: ClassTag, V](kind: String, valueSchema: Schema[V], value: M => V) =
      member[Arg, M](
        kind,
        product[M](s"marcel.i18n.Arg${kind.capitalize}", field("value", valueSchema, value))
      )
    val textSchema = product[Arg.Text | Arg.Month](
      "marcel.i18n.ArgText",
      field(
        "value",
        Schema.schemaForString,
        {
          case Arg.Text(value) => value
          case Arg.Month(value, _) => Encoder.encodeYearMonth(value).asString.getOrElse("")
        }
      ),
      optionalField(
        "monthFormat",
        WireNames.schema(DateFormat.monthFormats)(_.wireName),
        {
          case _: Arg.Text => None
          case Arg.Month(_, format) => Some(format)
        }
      )
    )
    kindTaggedUnion[Arg](
      "marcel.i18n.Arg",
      KindMember(
        "text",
        textSchema,
        {
          case value: Arg.Text => Some(SchemaWithValue(textSchema, value))
          case value: Arg.Month => Some(SchemaWithValue(textSchema, value))
          case _ => None
        }
      ),
      valueMember[Arg.Translated, String]("translated", Schema.schemaForString, _.source),
      valueMember[Arg.Count, Long]("count", Schema.schemaForLong, _.value),
      valueMember[Arg.Number, BigDecimal]("number", Schema.schemaForBigDecimal, _.value),
      valueMember[Arg.Instant, Long]("instant", Schema.schemaForLong, _.value.toEpochMilli),
      valueMember[Arg.Date, LocalDate]("date", Schema.schemaForLocalDate, _.value),
      member[Arg, Arg.Money](
        "money",
        product[Arg.Money](
          "marcel.i18n.ArgMoney",
          field("cents", Schema.schemaForLong, _.cents),
          field("currency", Schema.schemaForString, _.currency)
        )
      )
    )

  // Message omits empty args and a missing context, so both are optional.
  given messageSchema: Schema[Message] =
    val argsSchema = Schema.schemaForMap[Arg]
    def presentArgs(args: Map[String, Arg]) = Option.when(args.nonEmpty)(args)
    kindTaggedUnion[Message](
      "marcel.i18n.Message",
      member[Message, Message.Text](
        "text",
        product[Message.Text](
          "marcel.i18n.MessageText",
          field("source", Schema.schemaForString, _.source),
          optionalField("args", argsSchema, text => presentArgs(text.args)),
          optionalField("context", Schema.schemaForString, _.context)
        )
      ),
      member[Message, Message.Plural](
        "plural",
        product[Message.Plural](
          "marcel.i18n.MessagePlural",
          field("count", Schema.schemaForLong, _.count),
          field("one", Schema.schemaForString, _.one),
          field("other", Schema.schemaForString, _.other),
          optionalField("args", argsSchema, plural => presentArgs(plural.args)),
          optionalField("context", Schema.schemaForString, _.context)
        )
      )
    )

  // Keep these names: the contract check matches components by name.
  given operationRejectedBodySchema: Schema[OperationRejectedBody] =
    given Schema[RenderedOperationError] = renderedOperationErrorSchema
    Schema.derived[OperationRejectedBody].name(SName("marcel.auth.OperationErrorsResponse"))

  // Bootstrap responses before 107.1.0 omit `text`.
  private val renderedOperationErrorSchema: Schema[RenderedOperationError] =
    val text = optionalField[RenderedOperationError, String](
      "text",
      Schema.schemaForString,
      rendered => Some(rendered.text)
    )
    def errorMember[M <: OperationError: ClassTag](
        kind: String,
        fields: SProductField[M]*
    ): KindMember[RenderedOperationError] =
      val memberSchema = product[RenderedOperationError](
        s"marcel.OperationError${kind.capitalize}",
        (fields.map(renderedField) :+ text)*
      )
      KindMember(
        kind,
        memberSchema,
        rendered =>
          summon[ClassTag[M]]
            .unapply(rendered.error)
            .map(_ => SchemaWithValue(memberSchema, rendered))
      )
    kindTaggedUnion[RenderedOperationError](
      "marcel.OperationError",
      errorMember[OperationError.Field](
        "field",
        field("field", Schema.schemaForString, _.field),
        field("code", Schema.schemaForString, _.code),
        field("message", messageSchema, _.message)
      ),
      errorMember[OperationError.Form](
        "form",
        field("code", Schema.schemaForString, _.code),
        field("message", messageSchema, _.message)
      ),
      errorMember[OperationError.Reference](
        "reference",
        field("entity", entityNameSchema, _.entity),
        field("ref", refSchema, _.ref),
        field("code", Schema.schemaForString, _.code),
        field("message", messageSchema, _.message)
      ),
      errorMember[OperationError.Permission](
        "permission",
        field("code", Schema.schemaForString, _.code),
        field("message", messageSchema, _.message)
      ),
      errorMember[OperationError.Conflict](
        "conflict",
        optionalField("field", Schema.schemaForString, _.field),
        field("code", Schema.schemaForString, _.code),
        field("message", messageSchema, _.message)
      ),
      errorMember[OperationError.Defect](
        "defect",
        field("code", Schema.schemaForString, _.code.wire),
        field("message", messageSchema, OperationError.message)
      )
    )

  private def renderedField[M <: OperationError: ClassTag](
      memberField: SProductField[M]
  ): SProductField[RenderedOperationError] =
    SProductField(
      memberField.name,
      memberField.schema,
      rendered => summon[ClassTag[M]].unapply(rendered.error).flatMap(memberField.get)
    )

  private def enumCodecSchema[E](name: String, values: List[E]): Schema[E] =
    WireNames.schema(values)(_.toString).name(SName(name))

  given invitationDeliverySchema: Schema[InvitationDelivery] =
    enumCodecSchema("marcel.appaccess.InvitationDelivery", InvitationDelivery.values.toList)

  given scopeOriginSchema: Schema[ScopeOrigin] =
    enumCodecSchema("marcel.appaccess.ScopeOrigin", ScopeOrigin.values.toList)

  given managementReachSchema: Schema[ManagementReach] =
    enumCodecSchema("marcel.appaccess.ManagementReach", ManagementReach.values.toList)

  private val scopeListSchema: Schema[List[PermissionScope]] = summon

  given admissionRolesSchema: Schema[AdmissionRoles] =
    scopeListSchema.as[AdmissionRoles]

  given peopleGrantsSchema: Schema[PeopleGrants] = Schema.derived

  given peopleAuthoritySchema: Schema[PeopleAuthority] = Schema.derived

  given inspectedStandingSchema: Schema[InspectedStanding] =
    def settled(standing: InspectedStanding): KindMember[InspectedStanding] =
      singletonMember(
        standing.toString,
        product[InspectedStanding](s"marcel.appaccess.InspectedStanding$standing"),
        standing
      )
    import InspectedStanding.*
    kindTaggedUnion[InspectedStanding](
      "marcel.appaccess.InspectedStanding",
      (List(Active, AwaitingApproval, Removed, Declined, Blocked, NeverAdmitted).map(settled) :+
        member[InspectedStanding, Invited](
          "Invited",
          product[Invited](
            "marcel.appaccess.InspectedStandingInvited",
            field("delivery", invitationDeliverySchema, _.delivery)
          )
        ))*
    )

  given signInMethodSchema: Schema[SignInMethod] =
    kindTaggedUnion[SignInMethod](
      "marcel.appaccess.SignInMethod",
      member[SignInMethod, SignInMethod.Recognized](
        "Recognized",
        product[SignInMethod.Recognized](
          "marcel.appaccess.SignInMethodRecognized",
          field("method", loginMethodSchema, _.method)
        )
      ),
      member[SignInMethod, SignInMethod.Unrecognized](
        "Unrecognized",
        product[SignInMethod.Unrecognized](
          "marcel.appaccess.SignInMethodUnrecognized",
          field("provider", Schema.schemaForString, _.provider)
        )
      )
    )

  given entryOverviewSchema: Schema[EntryOverview] =
    kindTaggedUnion[EntryOverview](
      "marcel.appaccess.EntryOverview",
      singletonMember(
        "InviteOnly",
        product[EntryOverview]("marcel.appaccess.EntryOverviewInviteOnly"),
        EntryOverview.InviteOnly
      ),
      member[EntryOverview, EntryOverview.OpenSignUp](
        "OpenSignUp",
        product[EntryOverview.OpenSignUp](
          "marcel.appaccess.EntryOverviewOpenSignUp",
          field("roles", scopeListSchema, _.roles)
        )
      ),
      member[EntryOverview, EntryOverview.ApprovalRequired](
        "ApprovalRequired",
        product[EntryOverview.ApprovalRequired](
          "marcel.appaccess.EntryOverviewApprovalRequired",
          field("roles", scopeListSchema, _.roles),
          field("deciderRoles", scopeListSchema, _.deciderRoles)
        )
      )
    )
