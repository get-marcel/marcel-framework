package marcel.cli.contract.model

import io.circe.{Codec, Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.appaccess.{EntryMode, ManagementReach}
import marcel.cli.naming.CaseName

/** `marcel.appaccess.AccessPolicy` naming roles by `model.roles` id. */
final case class AccessPolicyDeclaration(
    entry: EntryPolicyDeclaration,
    authorities: List[PeopleAuthorityDeclaration],
    builderRoles: List[String]
) derives Codec.AsObject

object AccessPolicyDeclaration:
  def wireName(value: reflect.Enum): String = CaseName.kebab(value.toString)

  val entryModes: Codec[EntryMode] = kebabCodec(EntryMode.values)
  val managementReaches: Codec[ManagementReach] = kebabCodec(ManagementReach.values)

  private def kebabCodec[Case <: reflect.Enum](cases: Iterable[Case]): Codec[Case] =
    Codec.from(CaseName.decoder(cases)(wireName), Encoder.encodeString.contramap(wireName))

/** No approvers leaves application decisions to `marcel:admin` holders. */
enum EntryPolicyDeclaration:
  case InviteOnly
  case OpenSignUp(initialRoles: List[String])
  case ApprovalRequired(initialRoles: List[String], approvers: List[String])

  def mode: EntryMode = this match
    case InviteOnly => EntryMode.InviteOnly
    case OpenSignUp(_) => EntryMode.OpenSignUp
    case ApprovalRequired(_, _) => EntryMode.ApprovalRequired

object EntryPolicyDeclaration:
  private val entryModes = AccessPolicyDeclaration.entryModes

  given Encoder[EntryPolicyDeclaration] = Encoder.instance { entry =>
    val roles = entry match
      case InviteOnly => Json.obj()
      case OpenSignUp(initialRoles) => Json.obj("initialRoles" -> initialRoles.asJson)
      case ApprovalRequired(initialRoles, approvers) =>
        Json.obj("initialRoles" -> initialRoles.asJson, "approvers" -> approvers.asJson)
    Json.obj("kind" -> entryModes(entry.mode)).deepMerge(roles)
  }

  given Decoder[EntryPolicyDeclaration] = Decoder.instance { cursor =>
    cursor.get[EntryMode]("kind")(using entryModes).flatMap {
      case EntryMode.InviteOnly => Right(InviteOnly)
      case EntryMode.OpenSignUp => cursor.get[List[String]]("initialRoles").map(OpenSignUp(_))
      case EntryMode.ApprovalRequired =>
        for
          initialRoles <- cursor.get[List[String]]("initialRoles")
          approvers <- cursor.get[List[String]]("approvers")
        yield ApprovalRequired(initialRoles, approvers)
    }
  }

final case class PeopleAuthorityDeclaration(
    role: String,
    canInvite: Boolean,
    assignableRoles: List[String],
    management: ManagementReach
):
  def isEffective: Boolean =
    canInvite || (management match
      case ManagementReach.Nobody => false
      case ManagementReach.WithinAssignableRoles => assignableRoles.nonEmpty
      case ManagementReach.Everyone => true)

object PeopleAuthorityDeclaration:
  private given Codec[ManagementReach] = AccessPolicyDeclaration.managementReaches
  given Codec.AsObject[PeopleAuthorityDeclaration] = Codec.AsObject.derived
