package marcel.appaccess

import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredCodec}
import marcel.auth.UserCredential
import marcel.codec.{EnumCodec, MarcelCodec}
import marcel.policy.{PermissionScope, ScopeRegistry}
import marcel.read.TypedDb
import marcel.values.Email
import marcel.auth.{LoginMethod, SupervisorProof}
import marcel.contracts.{AppServedSchemas, MarcelCodecSchemas}
import sttp.tapir.Schema
import sttp.tapir.Schema.annotations.description

import scala.annotation.unused

import AppServedSchemas.given
import MarcelCodecSchemas.given

enum ScopeOrigin derives EnumCodec:
  case App, Framework

final case class RegisteredScope(scope: PermissionScope, origin: ScopeOrigin)
    derives MarcelCodec,
      Schema

object RegisteredScope:

  def allOf(registry: ScopeRegistry[?]): List[RegisteredScope] =
    sorted(registry.appScopes).map(RegisteredScope(_, ScopeOrigin.App)) ++
      sorted(PermissionScope.frameworkScopes).map(RegisteredScope(_, ScopeOrigin.Framework))

  private def sorted(scopes: Set[PermissionScope]): List[PermissionScope] =
    scopes.toList.sortBy(_.value)

private object KindTagged:
  given Configuration = Configuration.default.withDiscriminator("kind")

enum InspectedStanding:
  case Active, AwaitingApproval, Removed, Declined, Blocked, NeverAdmitted
  case Invited(delivery: InvitationDelivery)

object InspectedStanding:
  import KindTagged.given

  given Codec.AsObject[InspectedStanding] = ConfiguredCodec.derived

  def of(listedPerson: ListedPerson): InspectedStanding = listedPerson.access.standing match
    case AccessStanding.Active => Active
    case AccessStanding.Invited =>
      Invited(listedPerson.delivery.getOrElse(InvitationDelivery.Failed))
    case AccessStanding.AwaitingApproval => AwaitingApproval
    case AccessStanding.Removed => Removed
    case AccessStanding.Declined => Declined
    case AccessStanding.Blocked => Blocked
    case AccessStanding.NeverAdmitted => NeverAdmitted

enum SignInMethod:
  case Recognized(method: LoginMethod)
  case Unrecognized(provider: String)

object SignInMethod:
  import KindTagged.given

  given Codec.AsObject[SignInMethod] = ConfiguredCodec.derived

  def of(credential: UserCredential): List[SignInMethod] =
    val password = credential.hashedPassword.map(_ => Recognized(LoginMethod.EmailPassword))
    val providers = credential.externalIdentities.map(identity =>
      LoginMethod.fromWire(identity.provider).fold(Unrecognized(identity.provider))(Recognized(_))
    )
    (password.toList ++ providers).distinct.sortBy {
      case Recognized(method) => (0, method.ordinal, "")
      case Unrecognized(provider) => (1, 0, provider)
    }

final case class InspectedPerson(
    email: Email,
    standing: InspectedStanding,
    @description("App roles held, invited with, or held before removal, by scope identifier.")
    roles: List[PermissionScope],
    @description("Every scope on the person's User, reserved ones included; inert unless Active.")
    heldScopes: List[PermissionScope],
    @description("A password, when one is set, and each linked provider.")
    signInMethods: List[SignInMethod]
) derives MarcelCodec,
      Schema

object InspectedPerson:

  def of(listedPerson: ListedPerson, signInMethods: List[SignInMethod]): InspectedPerson =
    InspectedPerson(
      email = listedPerson.access.email,
      standing = InspectedStanding.of(listedPerson),
      roles = listedPerson.shownRoles,
      heldScopes = listedPerson.access.userScopes.toList.sortBy(_.value),
      signInMethods = signInMethods
    )

enum EntryOverview:
  case InviteOnly
  case OpenSignUp(roles: List[PermissionScope])
  case ApprovalRequired(roles: List[PermissionScope], deciderRoles: List[PermissionScope])

object EntryOverview:
  import KindTagged.given

  given Codec.AsObject[EntryOverview] = ConfiguredCodec.derived

  def of(policy: AccessPolicy): EntryOverview = policy.entry match
    case EntryPolicy.InviteOnly => InviteOnly
    case EntryPolicy.OpenSignUp(initialRoles) => OpenSignUp(sortedRoles(initialRoles))
    case EntryPolicy.ApprovalRequired(approvedRoles) =>
      ApprovalRequired(sortedRoles(approvedRoles), policy.approval.deciderRoles.toSortedSet.toList)

  private def sortedRoles(roles: AdmissionRoles): List[PermissionScope] =
    roles.values.toList.sortBy(_.value)

final case class AccessPolicyOverview(
    entry: EntryOverview,
    @description("The people authority each declared role grants while its holder is Active.")
    authorities: List[PeopleAuthority],
    @description("Every scope the app builder receives, marcel:admin included.")
    builderScopes: List[PermissionScope]
) derives MarcelCodec,
      Schema

object AccessPolicyOverview:

  def of(access: DeclaredAccess): AccessPolicyOverview =
    AccessPolicyOverview(
      entry = EntryOverview.of(access.policy),
      authorities = access.policy.authorities,
      builderScopes = access.firstAdminScopes.toList.sortBy(_.value)
    )

@description("Who can use the app, which scopes it knows and its declared access policy.")
final case class AppAccessOverview(
    people: List[InspectedPerson],
    @description("The app's scope registry followed by the framework-reserved scopes.")
    scopes: List[RegisteredScope],
    policy: AccessPolicyOverview
) derives MarcelCodec,
      Schema

object AppAccessOverview:

  def read(@unused supervisor: SupervisorProof, access: DeclaredAccess, registry: ScopeRegistry[?])(
      using db: TypedDb[?]
  ): AppAccessOverview =
    val credentialsByUser =
      db.view[UserCredential].all.map(credential => credential.userId -> credential).toMap
    AppAccessOverview(
      people = AppPeople.everyoneWithInvitationDelivery.map(listedPerson =>
        InspectedPerson.of(
          listedPerson,
          listedPerson.access.userId.flatMap(credentialsByUser.get).toList.flatMap(SignInMethod.of)
        )
      ),
      scopes = RegisteredScope.allOf(registry),
      policy = AccessPolicyOverview.of(access)
    )
