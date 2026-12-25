package marcel.test

import java.time.Instant

import cats.data.NonEmptySet
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.auth.*
import marcel.core.*
import marcel.policy.*
import marcel.appaccess.*
import marcel.auth.LoginMethod
import munit.FunSuite

import AppAccessFixtures.*

class AccessOverviewSpec extends FunSuite:

  private val stewardAuthority = PeopleAuthority(
    owner,
    PeopleGrants(
      canInvite = true,
      assignableRoles = admissionRoles(member),
      management = ManagementReach.WithinAssignableRoles
    )
  )

  private def json(text: String): Json = parse(text).fold(throw _, identity)

  private def credentialWith(
      hashedPassword: Option[String],
      providers: String*
  ): UserCredential =
    UserCredential(
      RefTo("credential-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      RefTo("user-sam"),
      hashedPassword = hashedPassword,
      externalIdentities = providers.toList.zipWithIndex.map((provider, index) =>
        ExternalIdentity(provider, s"subject-$index")
      )
    )

  test("the registry lists app scopes, then the framework-reserved ones"):
    assertEquals(
      RegisteredScope.allOf(registry),
      List(
        RegisteredScope(lead, ScopeOrigin.App),
        RegisteredScope(member, ScopeOrigin.App),
        RegisteredScope(owner, ScopeOrigin.App),
        RegisteredScope(PermissionScope.MarcelAdmin, ScopeOrigin.Framework)
      )
    )

  test("an empty registry still lists marcel:admin"):
    assertEquals(
      RegisteredScope.allOf(ScopeRegistry.empty),
      List(RegisteredScope(PermissionScope.MarcelAdmin, ScopeOrigin.Framework))
    )

  test("an undeclared approval authority falls back to marcel:admin"):
    assertEquals(
      ApprovalAuthority.Undeclared.deciderRoles,
      NonEmptySet.one(PermissionScope.MarcelAdmin)
    )

  test("a declared approval authority names its roles"):
    assertEquals(
      ApprovalAuthority.DeclaredFor(NonEmptySet.of(owner, lead)).deciderRoles,
      NonEmptySet.of(lead, owner)
    )

  test("an approval policy names the roles it grants, its deciders and the builder's scopes"):
    val access = DeclaredAccess(
      AccessPolicy(
        EntryPolicy.ApprovalRequired(admissionRoles(member)),
        ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)),
        List(stewardAuthority)
      ),
      builderRoles = Set(owner, lead)
    )
    assertEquals(
      AccessPolicyOverview.of(access),
      AccessPolicyOverview(
        entry = EntryOverview.ApprovalRequired(roles = List(member), deciderRoles = List(owner)),
        authorities = List(stewardAuthority),
        builderScopes = List(lead, owner, PermissionScope.MarcelAdmin)
      )
    )

  test("open sign-up names the roles it grants and no deciders"):
    val access = DeclaredAccess(
      AccessPolicy(
        EntryPolicy.OpenSignUp(admissionRoles(member)),
        ApprovalAuthority.Undeclared,
        Nil
      ),
      builderRoles = Set.empty
    )
    assertEquals(
      AccessPolicyOverview.of(access),
      AccessPolicyOverview(
        entry = EntryOverview.OpenSignUp(List(member)),
        authorities = Nil,
        builderScopes = List(PermissionScope.MarcelAdmin)
      )
    )

  test("an invite-only policy carries no entry roles"):
    assertEquals(
      AccessPolicyOverview.of(DeclaredAccess.inviteOnly).entry,
      EntryOverview.InviteOnly
    )

  test("the entry is written with its kind and only the fields that kind has"):
    assertEquals(EntryOverview.InviteOnly.asJson, json("""{"kind":"InviteOnly"}"""))
    assertEquals(
      (EntryOverview.ApprovalRequired(List(member), List(owner)): EntryOverview).asJson,
      json("""{"roles":["Member"],"deciderRoles":["Owner"],"kind":"ApprovalRequired"}""")
    )

  test("shown roles hide reserved scopes and follow the membership"):
    val admin = personWith(
      Some(MembershipStatus.Active),
      userScopes = Set(owner, member, PermissionScope.MarcelAdmin)
    )
    assertEquals(ListedPerson(admin, None).shownRoles, List(member, owner))
    assertEquals(ListedPerson(invited, None).shownRoles, List(member))
    assertEquals(ListedPerson(removed, None).shownRoles, List(owner))
    assertEquals(ListedPerson(waiting, None).shownRoles, Nil)

  test("an inspected person keeps every held scope beside the shown roles"):
    val builder = personWith(
      Some(MembershipStatus.Active),
      userScopes = Set(owner, PermissionScope.MarcelAdmin)
    )
    val password = List(SignInMethod.Recognized(LoginMethod.EmailPassword))
    assertEquals(
      InspectedPerson.of(ListedPerson(builder, None), password),
      InspectedPerson(
        email = sam,
        standing = InspectedStanding.Active,
        roles = List(owner),
        heldScopes = List(owner, PermissionScope.MarcelAdmin),
        signInMethods = password
      )
    )

  test("an inspected invitee's standing carries the delivery of their link"):
    val inspected =
      InspectedPerson.of(ListedPerson(invited, Some(InvitationDelivery.Pending)), Nil)
    assertEquals(inspected.standing, InspectedStanding.Invited(InvitationDelivery.Pending))
    assertEquals(inspected.roles, List(member))
    assertEquals(inspected.heldScopes, Nil)

  test("an invitee whose link has no tracked email reads as failed"):
    assertEquals(
      InspectedStanding.of(ListedPerson(invited, None)),
      InspectedStanding.Invited(InvitationDelivery.Failed)
    )

  test("each standing without an invitation maps to its own kind"):
    assertEquals(
      List(waiting, declined, blocked, removed, newcomer).map(person =>
        InspectedStanding.of(ListedPerson(person, None))
      ),
      List(
        InspectedStanding.AwaitingApproval,
        InspectedStanding.Declined,
        InspectedStanding.Blocked,
        InspectedStanding.Removed,
        InspectedStanding.NeverAdmitted
      )
    )

  test("the standing is written with its kind, and an invitation with its delivery"):
    assertEquals(
      (InspectedStanding.Active: InspectedStanding).asJson,
      json("""{"kind":"Active"}""")
    )
    assertEquals(
      (InspectedStanding.Invited(InvitationDelivery.Sent): InspectedStanding).asJson,
      json("""{"delivery":"Sent","kind":"Invited"}""")
    )
    assertEquals(
      json("""{"kind":"Invited","delivery":"Failed"}""").as[InspectedStanding],
      Right(InspectedStanding.Invited(InvitationDelivery.Failed))
    )

  test("sign-in methods list a set password and each linked provider once"):
    assertEquals(
      SignInMethod.of(credentialWith(Some("$2a$12$hash"), "github", "google", "google")),
      List(
        SignInMethod.Recognized(LoginMethod.EmailPassword),
        SignInMethod.Recognized(LoginMethod.Google),
        SignInMethod.Recognized(LoginMethod.GitHub)
      )
    )

  test("a provider the framework does not know stays listed by its stored name"):
    assertEquals(
      SignInMethod.of(credentialWith(None, "okta", "google")),
      List(SignInMethod.Recognized(LoginMethod.Google), SignInMethod.Unrecognized("okta"))
    )
    assertEquals(
      (SignInMethod.Unrecognized("okta"): SignInMethod).asJson,
      json("""{"provider":"okta","kind":"Unrecognized"}""")
    )

  test("a credential without a password or provider has no sign-in method"):
    assertEquals(SignInMethod.of(credentialWith(None)), Nil)
