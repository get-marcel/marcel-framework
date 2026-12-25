package marcel.test

import cats.data.NonEmptySet
import io.circe.Json
import io.circe.syntax.*
import marcel.auth.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{EmailOwnershipProofs, InvitationProofKey, NewAccounts, SignUpAdmission}
import marcel.testkit.{TestDb, TestRow, row}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.time.Instant

import AppAccessFixtures.*

class AdmissionSpec extends FunSuite:

  private val admin = PermissionScope.MarcelAdmin
  private val approvalRequired = EntryPolicy.ApprovalRequired(admissionRoles(member))
  private val approvedByOwner = ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner))
  private val fullGrants = PeopleGrants(
    canInvite = true,
    assignableRoles = admissionRoles(owner, member),
    management = ManagementReach.Everyone
  )
  private val boundedGrants = fullGrants.copy(
    assignableRoles = admissionRoles(member),
    management = ManagementReach.WithinAssignableRoles
  )

  private def actorWith(
      grants: PeopleGrants,
      approval: ApprovalAuthority = approvedByOwner,
      roles: Set[PermissionScope] = Set(owner),
      entry: EntryPolicy = approvalRequired
  ): AccessActor =
    val policy = AccessPolicy(entry, approval, List(PeopleAuthority(owner, grants)))
    val user = User(
      RefTo("user-steward"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      stewardEmail,
      true,
      PermissionScopes(roles)
    )
    val membership =
      AppMembership(
        RefTo("membership-steward"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        None,
        MembershipStatus.Active,
        Some(user.id)
      )
    given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](row(user), row(membership))
    AppPeople.actor(user, policy)

  private val steward = actorWith(fullGrants)
  private val manager = actorWith(boundedGrants)

  private type Outcome =
    (Option[MembershipStatus], Option[ApplicationChange], Option[RoleChange])

  private def outcomeOf(
      result: Either[AccessRefusal, AccessChange]
  ): Either[AccessRefusal, Outcome] =
    result.map(change => (change.resultingStatus, change.application, change.roleChange))

  private def change(
      person: PersonAccess,
      operation: PeopleOperation,
      actor: AccessActor = steward
  ): Either[AccessRefusal, AccessChange] =
    Admission.manage(person, operation, actor, registry, decidedAt)

  private def manage(
      person: PersonAccess,
      operation: PeopleOperation,
      actor: AccessActor = steward
  ): Either[AccessRefusal, Outcome] =
    outcomeOf(change(person, operation, actor))

  private def enter(
      person: PersonAccess,
      request: EntryRequest,
      entry: EntryPolicy = approvalRequired
  ): Either[AccessRefusal, Outcome] =
    outcomeOf(Admission.enter(person, request, entry, registry, appliedAt))

  private def reconcile(person: PersonAccess, from: EntryMode, to: EntryPolicy): Outcome =
    val reconciled = Admission.reconcileEntryMode(person, from, to, decidedAt)
    (reconciled.resultingStatus, reconciled.application, reconciled.roleChange)

  private def conflict(standing: AccessStanding): Either[AccessRefusal, Outcome] =
    Left(AccessRefusal.Conflict(standing))

  private def unauthorized(reason: AuthorityRefusal): Either[AccessRefusal, Outcome] =
    Left(AccessRefusal.Unauthorized(reason))

  private def decidedApplication(outcome: ApplicationOutcome): Option[ApplicationChange] =
    Some(ApplicationChange.Decided(appliedAt, outcome))

  private def granting(roles: PermissionScope*): Option[RoleChange] =
    Some(RoleChange(admissionRoles(roles*), AdmissionRoles.none))

  private def outsideTarget(scope: PermissionScope): AuthorityRefusal =
    AuthorityRefusal.TargetOutsideAuthority(NonEmptySet.one(scope))

  private def outsideGrant(scope: PermissionScope): AuthorityRefusal =
    AuthorityRefusal.RolesOutsideAuthority(NonEmptySet.one(scope))

  private def invitedStatus(
      roles: AdmissionRoles,
      linkCounter: LinkCounter = LinkCounter.first
  ): MembershipStatus.Invited =
    MembershipStatus.Invited(roles, linkCounter, appliedAt)

  private def removedInvitation(roles: PermissionScope*): PersonAccess =
    personWith(
      Some(
        MembershipStatus.Removed(RemovedFrom.Invitation(admissionRoles(roles*), LinkCounter.first))
      )
    )

  private val acceptLink = EntryRequest.AcceptInvitation(
    EmailOwnershipEvidence.InvitationLink(membershipRow(MembershipStatus.Active).id)
  )
  private val admittedAsMember: Outcome = (Some(MembershipStatus.Active), None, granting(member))
  private val approvedAsMember: Outcome =
    (
      Some(MembershipStatus.Active),
      decidedApplication(ApplicationOutcome.Approved(decision)),
      granting(member)
    )
  private val everyStanding: List[(PersonAccess, AccessStanding)] = List(
    newcomer -> AccessStanding.NeverAdmitted,
    waiting -> AccessStanding.AwaitingApproval,
    invited -> AccessStanding.Invited,
    active -> AccessStanding.Active,
    removed -> AccessStanding.Removed,
    declined -> AccessStanding.Declined,
    blocked -> AccessStanding.Blocked
  )

  test("SignUp is closed in an invite-only app, whatever the email's standing"):
    for person <- List(newcomer, active, blocked, removed) do
      assertEquals(
        enter(person, EntryRequest.SignUp, EntryPolicy.InviteOnly),
        Left(AccessRefusal.EntryClosed)
      )

  test("SignUp admits directly with the open sign-up roles"):
    val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(member))
    assertEquals(enter(newcomer, EntryRequest.SignUp, openSignUp), Right(admittedAsMember))
    assertEquals(enter(declined, EntryRequest.SignUp, openSignUp), Right(admittedAsMember))

  test("SignUp in an approval-required app waits from the sign-up time"):
    val expected: Outcome = (Some(MembershipStatus.AwaitingApproval(appliedAt)), None, None)
    assertEquals(enter(newcomer, EntryRequest.SignUp), Right(expected))
    assertEquals(enter(declined, EntryRequest.SignUp), Right(expected))

  test("a provider-verified email accepts its invitation and otherwise signs up"):
    assertEquals(
      EntryRequest.byProvider(invited),
      EntryRequest.AcceptInvitation(EmailOwnershipEvidence.VerifiedProviderIdentity(sam))
    )
    for person <- List(newcomer, declined, waiting, active, removed, blocked) do
      assertEquals(EntryRequest.byProvider(person), EntryRequest.SignUp, s"${person.standing}")

  test("only an invited person has an invitation to accept by provider"):
    assertEquals(
      EntryRequest.acceptingInvitation(invited),
      Some(EntryRequest.AcceptInvitation(EmailOwnershipEvidence.VerifiedProviderIdentity(sam)))
    )
    for person <- List(newcomer, declined, waiting, active, removed, blocked) do
      assertEquals(EntryRequest.acceptingInvitation(person), None, s"${person.standing}")

  test("a provider acceptance of an invitation is never refused, whatever the entry policy"):
    val entryPolicies = List(
      EntryPolicy.InviteOnly,
      EntryPolicy.OpenSignUp(admissionRoles(member)),
      approvalRequired
    )
    for
      entry <- entryPolicies
      request <- EntryRequest.acceptingInvitation(invited)
    do assert(enter(invited, request, entry).isRight, s"$entry")

  test("SignUp refuses blocked, removed, invited, waiting and active people"):
    val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(member))
    assertEquals(enter(blocked, EntryRequest.SignUp, openSignUp), conflict(AccessStanding.Blocked))
    assertEquals(enter(removed, EntryRequest.SignUp, openSignUp), conflict(AccessStanding.Removed))
    assertEquals(enter(invited, EntryRequest.SignUp), conflict(AccessStanding.Invited))
    assertEquals(enter(waiting, EntryRequest.SignUp), conflict(AccessStanding.AwaitingApproval))
    assertEquals(enter(active, EntryRequest.SignUp), conflict(AccessStanding.Active))

  test("AcceptInvitation with link evidence admits with the invited roles"):
    assertEquals(enter(invited, acceptLink), Right(admittedAsMember))

  test("AcceptInvitation accepts the invitee's verified provider identity"):
    val viaProvider =
      EntryRequest.AcceptInvitation(EmailOwnershipEvidence.VerifiedProviderIdentity(sam))
    assertEquals(enter(invited, viaProvider, EntryPolicy.InviteOnly), Right(admittedAsMember))

  test("AcceptInvitation refuses evidence that proves someone else's email"):
    val key = InvitationProofKey
      .derive("app-secret".getBytes(StandardCharsets.UTF_8))
      .getOrElse(fail("a non-empty secret derives a key"))
    val samInvitation = membershipRow(invitedStatus(admissionRoles(member)))
    val token = EmailOwnershipProofs.issue(samInvitation.id, LinkCounter.first, appliedAt, key)
    val samLink = EmailOwnershipProofs
      .verify(token, appliedAt, id => Option.when(id == samInvitation.id)(samInvitation), key)
      .map(verified => EntryRequest.AcceptInvitation(verified.evidence))
      .getOrElse(fail("sam's link verifies"))
    val bia = Email.unsafe("bia@example.com")
    val biaInvited = PersonAccess(
      bia,
      Some(samInvitation.copy(id = RefTo("membership-bia"), email = Some(bia))),
      Nil,
      Set.empty
    )
    assertEquals(enter(invited, samLink), Right(admittedAsMember))
    assertEquals(enter(biaInvited, samLink), Left(AccessRefusal.EmailOwnershipUnproven))
    val samProvider =
      EntryRequest.AcceptInvitation(EmailOwnershipEvidence.VerifiedProviderIdentity(sam))
    assertEquals(enter(biaInvited, samProvider), Left(AccessRefusal.EmailOwnershipUnproven))

  test("AcceptInvitation drops roles the app no longer declares"):
    val retired = PermissionScope("Retired")
    val stale = personWith(Some(invitedStatus(admissionRoles(member, retired))))
    assertEquals(enter(stale, acceptLink), Right(admittedAsMember))

  test("AcceptInvitation refuses people who are not invited, including a removed invitee"):
    assertEquals(enter(active, acceptLink), conflict(AccessStanding.Active))
    assertEquals(enter(removedInvitation(member), acceptLink), conflict(AccessStanding.Removed))

  test("admission leaves the scopes a person already holds outside the app roles alone"):
    val adminInvitee =
      personWith(Some(invitedStatus(admissionRoles(member))), userScopes = Set(admin))
    assertEquals(enter(adminInvitee, acceptLink), Right(admittedAsMember))

  test("Invite records the roles, including none, with the first link"):
    assertEquals(
      manage(newcomer, PeopleOperation.Invite(AdmissionRoles.none)),
      Right(
        (
          Some(MembershipStatus.Invited(AdmissionRoles.none, LinkCounter.first, decidedAt)),
          None,
          None
        )
      )
    )
    assertEquals(
      manage(declined, PeopleOperation.Invite(admissionRoles(member))),
      Right(
        (
          Some(MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, decidedAt)),
          None,
          None
        )
      )
    )

  test("an invitation is issued at the clock reading, expiring on whole seconds"):
    val fractional = decidedAt.plusMillis(789)
    def issuedAt(person: PersonAccess, operation: PeopleOperation): Option[Instant] =
      Admission
        .manage(person, operation, steward, registry, fractional)
        .toOption
        .flatMap(_.resultingStatus)
        .collect { case MembershipStatus.Invited(_, _, time) => time }
    assertEquals(
      List(
        issuedAt(newcomer, PeopleOperation.Invite(AdmissionRoles.none)),
        issuedAt(invited, PeopleOperation.ResendInvitation),
        issuedAt(removedInvitation(member), PeopleOperation.Restore(admissionRoles(member)))
      ),
      List.fill(3)(Some(fractional))
    )

  test("an invitation needs the app's link key, any other change does not"):
    val policy =
      AccessPolicy(approvalRequired, approvedByOwner, List(PeopleAuthority(owner, fullGrants)))
    val withoutKey = AppAccessSettings(policy, registry, linkKey = None)
    val withKey = withoutKey.copy(linkKey = Some(PeopleRuntime.linkKey))
    val invitation = change(newcomer, PeopleOperation.Invite(admissionRoles(member))).toOption
    val approval = change(waiting, PeopleOperation.Approve).toOption
    assertEquals(
      List(invitation, approval).flatten.map(withoutKey.requireLinkKeyFor(_).isRight),
      List(false, true)
    )
    assertEquals(
      List(invitation, approval).flatten.map(withKey.requireLinkKeyFor(_).isRight),
      List(true, true)
    )
    assertEquals(withoutKey.requireLinkKey, Left(AccessRefusal.InvitationsUnavailable))
    assertEquals(withKey.requireLinkKey, Right(PeopleRuntime.linkKey))

  test("Invite refuses anyone already admitted, waiting, invited or blocked"):
    val invite = PeopleOperation.Invite(admissionRoles(member))
    assertEquals(manage(active, invite), conflict(AccessStanding.Active))
    assertEquals(manage(removed, invite), conflict(AccessStanding.Removed))
    assertEquals(manage(invited, invite), conflict(AccessStanding.Invited))
    assertEquals(manage(waiting, invite), conflict(AccessStanding.AwaitingApproval))
    assertEquals(manage(blocked, invite), conflict(AccessStanding.Blocked))

  test("ResendInvitation issues the next link, restarts its lifetime and keeps the roles"):
    assertEquals(
      manage(invited, PeopleOperation.ResendInvitation),
      Right(
        (
          Some(MembershipStatus.Invited(admissionRoles(member), LinkCounter.first.next, decidedAt)),
          None,
          None
        )
      )
    )

  test("ResendInvitation needs an invitation, whatever the person's other standing"):
    for
      (person, standing) <- everyStanding
      if standing != AccessStanding.Invited
    do assertEquals(manage(person, PeopleOperation.ResendInvitation), conflict(standing))

  test("ResendInvitation authorizes only the roles acceptance would still grant"):
    val retired = PermissionScope("Retired")
    val recorded = admissionRoles(member, retired)
    val invitee = personWith(Some(invitedStatus(recorded)))
    assertEquals(
      manage(invitee, PeopleOperation.ResendInvitation, manager),
      Right(
        (
          Some(MembershipStatus.Invited(recorded, LinkCounter.first.next, decidedAt)),
          None,
          None
        )
      )
    )

  test("Approve admits the applicant with the approval roles and records the decision"):
    assertEquals(manage(waiting, PeopleOperation.Approve), Right(approvedAsMember))

  test("Approve grants the roles of the policy behind the actor, trusted without a budget"):
    val ownerApproval = actorWith(
      boundedGrants,
      entry = EntryPolicy.ApprovalRequired(admissionRoles(owner))
    )
    assertEquals(
      manage(waiting, PeopleOperation.Approve, ownerApproval),
      Right(
        (
          Some(MembershipStatus.Active),
          decidedApplication(ApplicationOutcome.Approved(decision)),
          granting(owner)
        )
      )
    )

  test("with approval undeclared, marcel:admin approves with the policy roles and nothing more"):
    val adminActor =
      actorWith(fullGrants, approval = ApprovalAuthority.Undeclared, roles = Set(admin))
    assertEquals(manage(waiting, PeopleOperation.Approve, adminActor), Right(approvedAsMember))
    assertEquals(
      manage(newcomer, PeopleOperation.Invite(AdmissionRoles.none), adminActor),
      unauthorized(AuthorityRefusal.CannotInvite)
    )
    assertEquals(
      manage(active, PeopleOperation.Remove, adminActor),
      unauthorized(AuthorityRefusal.CannotManagePeople)
    )

  test("Decline and Block end the waiting membership and record the attempt"):
    assertEquals(
      manage(waiting, PeopleOperation.Decline),
      Right((None, decidedApplication(ApplicationOutcome.Declined(decision)), None))
    )
    assertEquals(
      manage(waiting, PeopleOperation.Block),
      Right((None, decidedApplication(ApplicationOutcome.Blocked(decision, lifted = None)), None))
    )

  test("application decisions need a waiting applicant"):
    for
      operation <- List(PeopleOperation.Approve, PeopleOperation.Decline, PeopleOperation.Block)
      (person, standing) <- everyStanding
      if standing != AccessStanding.AwaitingApproval
    do assertEquals(manage(person, operation), conflict(standing), s"$operation on $standing")

  test("Unblock lifts the block and keeps the original decision"):
    val lifted = ApplicationOutcome.Blocked(decision, lifted = Some(decision))
    assertEquals(
      manage(blocked, PeopleOperation.Unblock),
      Right((None, Some(ApplicationChange.BlockLifted(blockedApplication, lifted)), None))
    )

  test("Unblock needs declared people-management authority, not approval authority"):
    val approverOnly = actorWith(fullGrants.copy(management = ManagementReach.Nobody))
    val adminFallback = actorWith(
      PeopleGrants.none,
      approval = ApprovalAuthority.Undeclared,
      roles = Set(admin)
    )
    assertEquals(approverOnly.authority.canDecideApplications, true)
    assertEquals(adminFallback.authority.canDecideApplications, true)
    for actor <- List(approverOnly, adminFallback) do
      assertEquals(
        manage(blocked, PeopleOperation.Unblock, actor),
        unauthorized(AuthorityRefusal.CannotManagePeople)
      )
    assert(manage(blocked, PeopleOperation.Unblock, manager).isRight)

  test("Unblock needs a blocked person"):
    for
      (person, standing) <- everyStanding
      if standing != AccessStanding.Blocked
    do assertEquals(manage(person, PeopleOperation.Unblock), conflict(standing), s"$standing")

  test("the marcel:admin approval fallback decides applications but cannot unblock"):
    val fallbackApprover = actorWith(
      PeopleGrants.none,
      approval = ApprovalAuthority.Undeclared,
      roles = Set(admin)
    )
    assertEquals(
      manage(blocked, PeopleOperation.Unblock, fallbackApprover),
      unauthorized(AuthorityRefusal.CannotManagePeople)
    )

  test("ChangeRoles assigns the new roles to an Active member only"):
    assertEquals(
      manage(active, PeopleOperation.ChangeRoles(admissionRoles(owner))),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(admissionRoles(owner), admissionRoles(member)))
        )
      )
    )
    for
      (person, standing) <- everyStanding
      if standing != AccessStanding.Active
    do
      assertEquals(
        manage(person, PeopleOperation.ChangeRoles(admissionRoles(owner))),
        conflict(standing)
      )

  test("ChangeRoles and Restore never revoke a framework-reserved scope"):
    val adminAndMember = personWith(Some(MembershipStatus.Active), userScopes = Set(admin, member))
    assertEquals(
      manage(adminAndMember, PeopleOperation.ChangeRoles(admissionRoles(owner))),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(admissionRoles(owner), admissionRoles(member)))
        )
      )
    )
    assertEquals(
      manage(adminAndMember, PeopleOperation.ChangeRoles(AdmissionRoles.none)),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(AdmissionRoles.none, admissionRoles(member)))
        )
      )
    )
    val removedAdminBuilder =
      personWith(Some(MembershipStatus.Removed(RemovedFrom.Active)), userScopes = Set(admin, owner))
    assertEquals(
      manage(removedAdminBuilder, PeopleOperation.Restore(admissionRoles(member))),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(admissionRoles(member), admissionRoles(owner)))
        )
      )
    )

  test("ChangeRoles leaves the roles outside the actor's budget, marcel:admin included"):
    val builder = personWith(Some(MembershipStatus.Active), userScopes = Set(admin, owner, member))
    assertEquals(
      manage(builder, PeopleOperation.ChangeRoles(admissionRoles(member))),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(AdmissionRoles.none, admissionRoles(owner)))
        )
      )
    )
    val memberBudget = actorWith(fullGrants.copy(assignableRoles = admissionRoles(member)))
    assertEquals(
      manage(builder, PeopleOperation.ChangeRoles(AdmissionRoles.none), memberBudget),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(AdmissionRoles.none, admissionRoles(member)))
        )
      )
    )

  test("Remove keeps roles on the User and remembers what was removed"):
    assertEquals(
      manage(active, PeopleOperation.Remove),
      Right((Some(MembershipStatus.Removed(RemovedFrom.Active)), None, None))
    )
    assertEquals(
      manage(invited, PeopleOperation.Remove),
      Right((removedInvitation(member).membershipStatus, None, None))
    )
    for
      (person, standing) <- everyStanding
      if standing != AccessStanding.Active && standing != AccessStanding.Invited
    do assertEquals(manage(person, PeopleOperation.Remove), conflict(standing))

  test("Restore admits a removed member with exactly the confirmed roles"):
    assertEquals(
      manage(removed, PeopleOperation.Restore(AdmissionRoles.none)),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(AdmissionRoles.none, admissionRoles(owner)))
        )
      )
    )
    for
      (person, standing) <- everyStanding
      if standing != AccessStanding.Removed
    do
      assertEquals(
        manage(person, PeopleOperation.Restore(AdmissionRoles.none)),
        conflict(standing)
      )

  test("Restore re-invites a removed invitee with the confirmed roles and a newer link"):
    assertEquals(
      manage(removedInvitation(owner), PeopleOperation.Restore(admissionRoles(member))),
      Right(
        (
          Some(MembershipStatus.Invited(admissionRoles(member), LinkCounter.first.next, decidedAt)),
          None,
          None
        )
      )
    )

  test("Restore and Approve leave the roles outside the actor's budget, as ChangeRoles does"):
    val memberBudget = actorWith(fullGrants.copy(assignableRoles = admissionRoles(member)))
    assertEquals(
      manage(removed, PeopleOperation.Restore(admissionRoles(member)), memberBudget),
      Right((Some(MembershipStatus.Active), None, granting(member)))
    )
    val removedOwnerMember =
      personWith(
        Some(MembershipStatus.Removed(RemovedFrom.Active)),
        userScopes = Set(owner, member)
      )
    assertEquals(
      manage(removedOwnerMember, PeopleOperation.Restore(AdmissionRoles.none), memberBudget),
      Right(
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange(AdmissionRoles.none, admissionRoles(member)))
        )
      )
    )
    val waitingOwner = personWith(
      Some(MembershipStatus.AwaitingApproval(appliedAt)),
      userScopes = Set(owner)
    )
    assertEquals(
      manage(waitingOwner, PeopleOperation.Approve, memberBudget),
      Right(
        (
          Some(MembershipStatus.Active),
          decidedApplication(ApplicationOutcome.Approved(decision)),
          granting(member)
        )
      )
    )

  test("Self-admission grants the entry roles and revokes nothing the person holds"):
    val holdingOwner = personWith(userScopes = Set(owner))
    val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(member))
    assertEquals(enter(holdingOwner, EntryRequest.SignUp, openSignUp), Right(admittedAsMember))
    val invitedHoldingOwner =
      personWith(Some(invitedStatus(admissionRoles(member))), userScopes = Set(owner))
    assertEquals(enter(invitedHoldingOwner, acceptLink), Right(admittedAsMember))
    val waitingHoldingOwner =
      personWith(Some(MembershipStatus.AwaitingApproval(appliedAt)), userScopes = Set(owner))
    assertEquals(
      reconcile(waitingHoldingOwner, EntryMode.ApprovalRequired, openSignUp)._3,
      granting(member)
    )

  test("bounded managers cannot reach or grant roles outside their budget"):
    val ownerMember = personWith(Some(MembershipStatus.Active), userScopes = Set(owner))
    val adminMember = personWith(Some(MembershipStatus.Active), userScopes = Set(admin))
    val invitedOwner = personWith(Some(invitedStatus(admissionRoles(owner))))
    val memberRole = admissionRoles(member)
    val ownerRole = admissionRoles(owner)
    val cases = List(
      (ownerMember, PeopleOperation.ChangeRoles(memberRole), outsideTarget(owner)),
      (adminMember, PeopleOperation.ChangeRoles(memberRole), outsideTarget(admin)),
      (invitedOwner, PeopleOperation.ChangeRoles(memberRole), outsideTarget(owner)),
      (active, PeopleOperation.ChangeRoles(ownerRole), outsideGrant(owner)),
      (ownerMember, PeopleOperation.Remove, outsideTarget(owner)),
      (adminMember, PeopleOperation.Remove, outsideTarget(admin)),
      (invitedOwner, PeopleOperation.Remove, outsideTarget(owner)),
      (removed, PeopleOperation.Restore(memberRole), outsideTarget(owner)),
      (
        removedInvitation(owner),
        PeopleOperation.Restore(AdmissionRoles.none),
        outsideTarget(owner)
      ),
      (removedInvitation(member), PeopleOperation.Restore(ownerRole), outsideGrant(owner)),
      (newcomer, PeopleOperation.Invite(ownerRole), outsideGrant(owner)),
      (invitedOwner, PeopleOperation.ResendInvitation, outsideGrant(owner))
    )
    for (person, operation, refusal) <- cases do
      assertEquals(manage(person, operation, manager), unauthorized(refusal), s"$operation")
    assertEquals(
      manage(active, PeopleOperation.Remove, manager),
      Right((Some(MembershipStatus.Removed(RemovedFrom.Active)), None, None))
    )

  test("each operation needs its own kind of authority before the standing shows"):
    val noReach = actorWith(fullGrants.copy(management = ManagementReach.Nobody))
    val noInviting = actorWith(fullGrants.copy(canInvite = false))
    val noDeciding = actorWith(fullGrants, approval = ApprovalAuthority.Undeclared)
    import AuthorityRefusal.{CannotDecideApplications, CannotInvite, CannotManagePeople}
    val reachRefusals = for
      (person, _) <- everyStanding
      operation <- List(
        PeopleOperation.ChangeRoles(admissionRoles(member)),
        PeopleOperation.Remove,
        PeopleOperation.Restore(AdmissionRoles.none),
        PeopleOperation.Unblock
      )
    yield (noReach, person, operation, CannotManagePeople)
    val invitingRefusals = for
      (person, _) <- everyStanding
      operation <- List(
        PeopleOperation.Invite(AdmissionRoles.none),
        PeopleOperation.ResendInvitation
      )
    yield (noInviting, person, operation, CannotInvite)
    val decidingRefusals = for
      (person, _) <- everyStanding
      operation <- List(
        PeopleOperation.Approve,
        PeopleOperation.Decline,
        PeopleOperation.Block
      )
    yield (noDeciding, person, operation, CannotDecideApplications)
    for (actor, person, operation, refusal) <- reachRefusals ++ invitingRefusals ++ decidingRefusals
    do
      assertEquals(
        manage(person, operation, actor),
        unauthorized(refusal),
        s"$operation on ${person.standing}"
      )

  test("ApprovalRequired to OpenSignUp admits the waiting with open sign-up roles"):
    val byModeChange = Decision(
      DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.OpenSignUp),
      decidedAt
    )
    assertEquals(
      reconcile(
        waiting,
        EntryMode.ApprovalRequired,
        EntryPolicy.OpenSignUp(admissionRoles(owner))
      ),
      (
        Some(MembershipStatus.Active),
        decidedApplication(ApplicationOutcome.Approved(byModeChange)),
        granting(owner)
      )
    )

  test("ApprovalRequired to InviteOnly declines the waiting and records why"):
    val byModeChange = Decision(
      DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.InviteOnly),
      decidedAt
    )
    assertEquals(
      reconcile(waiting, EntryMode.ApprovalRequired, EntryPolicy.InviteOnly),
      (None, decidedApplication(ApplicationOutcome.Declined(byModeChange)), None)
    )

  test("entry-mode changes touch only the waiting, and only when the mode changed"):
    val policies =
      List(
        EntryPolicy.InviteOnly,
        EntryPolicy.OpenSignUp(admissionRoles(owner)),
        approvalRequired
      )
    for
      person <- List(active, invited, removed, declined, blocked)
      policy <- policies
    do
      assertEquals(
        reconcile(person, EntryMode.ApprovalRequired, policy),
        (person.membershipStatus, None, None),
        s"${person.standing} under $policy"
      )
    for policy <- policies do
      assertEquals(
        reconcile(waiting, policy.mode, policy),
        (waiting.membershipStatus, None, None),
        s"$policy to itself"
      )

  test("RoleChange grants what is missing and revokes held app roles, never reserved ones"):
    assertEquals(
      RoleChange.between(Set(admin, member), admissionRoles(owner)),
      RoleChange(admissionRoles(owner), admissionRoles(member))
    )
    assertEquals(
      RoleChange.between(Set(admin, member), admissionRoles(member)),
      RoleChange(AdmissionRoles.none, AdmissionRoles.none)
    )
    assertEquals(
      RoleChange.between(Set.empty, admissionRoles(member, owner)),
      RoleChange(admissionRoles(member, owner), AdmissionRoles.none)
    )

  test("RoleChange.within replaces only the held app roles inside the budget"):
    val held = Set(admin, owner, member)
    assertEquals(
      RoleChange.within(admissionRoles(member), held, AdmissionRoles.none),
      RoleChange(AdmissionRoles.none, admissionRoles(member))
    )
    assertEquals(
      RoleChange.within(admissionRoles(owner, member), held, admissionRoles(member)),
      RoleChange(AdmissionRoles.none, admissionRoles(owner))
    )
    assertEquals(
      RoleChange.within(AdmissionRoles.none, Set(owner), admissionRoles(member)),
      RoleChange(admissionRoles(member), AdmissionRoles.none)
    )

  test("AdmissionRoles.retainedIn drops roles the registry no longer declares"):
    val retired = PermissionScope("Retired")
    assertEquals(
      admissionRoles(member, retired).retainedIn(registry),
      admissionRoles(member)
    )

  test("AdmissionRoles.appRolesIn leaves out framework-reserved scopes"):
    assertEquals(AdmissionRoles.appRolesIn(Set(admin, owner)), admissionRoles(owner))

  test("AppPeople.actor derives authority and approval roles only from an Active membership"):
    val user = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(owner))
    )
    val policy =
      AccessPolicy(approvalRequired, approvedByOwner, List(PeopleAuthority(owner, boundedGrants)))
    def actorAt(status: Option[MembershipStatus]): AccessActor =
      val rows = row(user) :: status.map(current => row(membershipRow(current))).toList
      given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](rows*)
      AppPeople.actor(user, policy)
    val active = actorAt(Some(MembershipStatus.Active))
    assertEquals(active.authority, policy.authorityOf(Set(owner)))
    assertEquals(active.authority.people, boundedGrants)
    assertEquals(active.approvalRoles, admissionRoles(member))
    for status <- List(
        None,
        Some(MembershipStatus.AwaitingApproval(appliedAt)),
        Some(invitedStatus(AdmissionRoles.none)),
        Some(MembershipStatus.Removed(RemovedFrom.Active))
      )
    do assertEquals(actorAt(status).authority, ActorAuthority.none, s"$status")

  private val ben = Email.unsafe("ben@example.com")
  private val ownerPolicy =
    AccessPolicy(approvalRequired, approvedByOwner, List(PeopleAuthority(owner, fullGrants)))

  private def activeOwner(email: Email): PersonAccess =
    PersonAccess(
      email,
      Some(
        AppMembership(
          RefTo(s"membership-$email"),
          Instant.ofEpochMilli(1L),
          Instant.ofEpochMilli(1L),
          None,
          MembershipStatus.Active,
          Some(RefTo[User](s"user-$email"))
        )
      ),
      Nil,
      Set(owner)
    )

  private def stewardAmong(others: Email*): AccessActor =
    val people = (stewardEmail +: others).map(activeOwner)
    val rows = people.flatMap(person =>
      List(
        row(
          User(
            RefTo(s"user-${person.email}"),
            Instant.ofEpochMilli(1L),
            Instant.ofEpochMilli(1L),
            person.email,
            true,
            PermissionScopes(Set(owner))
          )
        ),
        row(person.membership.get)
      )
    )
    given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](rows*)
    AppPeople.actor(
      User(
        RefTo(s"user-$stewardEmail"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        stewardEmail,
        true,
        PermissionScopes(Set(owner))
      ),
      ownerPolicy
    )

  test("ManagerRoster lists the Active people whose roles carry management authority"):
    val second = activeOwner(ben)
    val removedOwner = activeOwner(sam).copy(membership =
      Some(membershipRow(MembershipStatus.Removed(RemovedFrom.Active)))
    )
    val bystander = activeOwner(Email.unsafe("zoe@example.com")).copy(userScopes = Set(member))
    assertEquals(
      ManagerRoster
        .of(List(activeOwner(stewardEmail), second, removedOwner, bystander), ownerPolicy)
        .holders,
      Set(stewardEmail, ben)
    )

  test("a roster is emptied only by the sole manager losing management authority"):
    val sole = ManagerRoster.of(List(activeOwner(stewardEmail)), ownerPolicy)
    assertEquals(sole.wouldBeEmptiedBy(stewardEmail, Set.empty), true)
    assertEquals(sole.wouldBeEmptiedBy(stewardEmail, Set(member)), true)
    assertEquals(sole.wouldBeEmptiedBy(stewardEmail, Set(owner, member)), false)
    assertEquals(sole.wouldBeEmptiedBy(sam, Set.empty), false)
    val shared = ManagerRoster.of(List(activeOwner(stewardEmail), activeOwner(ben)), ownerPolicy)
    assertEquals(shared.wouldBeEmptiedBy(stewardEmail, Set.empty), false)

  test("the only manager cannot remove or demote themselves"):
    val sole = stewardAmong()
    val self = activeOwner(stewardEmail)
    assertEquals(
      change(self, PeopleOperation.Remove, sole).left.toOption,
      Some(AccessRefusal.WouldLeaveNoManager)
    )
    assertEquals(
      change(self, PeopleOperation.ChangeRoles(AdmissionRoles.none), sole).left.toOption,
      Some(AccessRefusal.WouldLeaveNoManager)
    )
    assertEquals(
      change(self, PeopleOperation.ChangeRoles(admissionRoles(member)), sole).left.toOption,
      Some(AccessRefusal.WouldLeaveNoManager)
    )
    assert(change(self, PeopleOperation.ChangeRoles(admissionRoles(owner, member)), sole).isRight)

  test("a manager may leave or step down while another manager remains"):
    val shared = stewardAmong(ben)
    val self = activeOwner(stewardEmail)
    assert(change(self, PeopleOperation.Remove, shared).isRight)
    assert(change(self, PeopleOperation.ChangeRoles(AdmissionRoles.none), shared).isRight)

  private val membershipEntity = MarcelEntity.of[AppMembership].name
  private val applicationEntity = MarcelEntity.of[AccessApplication].name

  private def draftsOf(
      result: Either[AccessRefusal, AccessChange],
      rows: TestRow*
  ): AccessDrafts =
    given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](rows*)
    result.fold(refusal => fail(s"unexpected refusal: $refusal"), AppPeople.drafts(_, Set.empty))

  private def statusJson(status: MembershipStatus): Json = status.asJson

  private def outcomeAsJson(outcome: ApplicationOutcome): Json = outcome.asJson

  private def membershipWrites(drafts: AccessDrafts): List[EventDraft] =
    drafts.drafts.filterNot(_.isInstanceOf[EventDraft.EffectRequested])

  private def statusOf(draft: EventDraft): Option[Json] =
    draft match
      case EventDraft.EntityCreated(`membershipEntity`, data, _) => data.get("status")
      case EventDraft.FieldUpdated(`membershipEntity`, _, data, _) => data.get("status")
      case other => fail(s"not a membership write: $other")

  private def outcomeJson(draft: EventDraft): Option[Json] =
    draft match
      case EventDraft.EntityCreated(`applicationEntity`, data, _) => data.get("outcome")
      case EventDraft.FieldUpdated(`applicationEntity`, _, data, _) => data.get("outcome")
      case other => fail(s"not an application write: $other")

  test("AppPeople.drafts writes the membership status and the decided outcome"):
    val invitation = draftsOf(change(newcomer, PeopleOperation.Invite(AdmissionRoles.none)))
    assertEquals(
      membershipWrites(invitation).map(statusOf),
      List(
        Some(
          statusJson(MembershipStatus.Invited(AdmissionRoles.none, LinkCounter.first, decidedAt))
        )
      )
    )
    val resend = draftsOf(change(invited, PeopleOperation.ResendInvitation))
    assertEquals(
      membershipWrites(resend).map(statusOf),
      List(
        Some(
          statusJson(
            MembershipStatus.Invited(admissionRoles(member), LinkCounter.first.next, decidedAt)
          )
        )
      )
    )
    val decline = draftsOf(change(waiting, PeopleOperation.Decline))
    assertEquals(
      decline.drafts.collect { case EventDraft.EntityDeleted(entity, _) => entity },
      List(membershipEntity)
    )
    assertEquals(
      decline.drafts.collect { case created: EventDraft.EntityCreated => created }.map(outcomeJson),
      List(Some(outcomeAsJson(ApplicationOutcome.Declined(decision))))
    )
    val unblock = draftsOf(change(blocked, PeopleOperation.Unblock))
    assertEquals(
      unblock.drafts.map(outcomeJson),
      List(Some(outcomeAsJson(ApplicationOutcome.Blocked(decision, lifted = Some(decision)))))
    )
    assertEquals(
      List(invitation, resend, decline, unblock).map(_.userId),
      List(None, None, Some(RefTo[User]("user-sam")), Some(RefTo[User]("user-sam")))
    )

  test("AppPeople.drafts creates the User with its roles and returns its handle"):
    val accepted =
      draftsOf(Admission.enter(invited, acceptLink, approvalRequired, registry, appliedAt))
    val userCreations = accepted.drafts.collect {
      case EventDraft.EntityCreated(entity, data, Some(target))
          if entity == MarcelEntity.of[User].name =>
        (data.get("scopes"), RefTarget.toPreviewRefTo(target))
    }
    assertEquals(
      userCreations.map(_._1),
      List(Some(PermissionScopes(Set(member)).asJson))
    )
    assertEquals(accepted.userId, userCreations.headOption.map(_._2))

  test("AppPeople.drafts grants and revokes only the role delta on an existing User"):
    val samUser = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(member, admin))
    )
    def roleDrafts(operation: PeopleOperation) =
      val holder = personWith(Some(MembershipStatus.Active), userScopes = Set(member, admin))
      val result = draftsOf(change(holder, operation), row(samUser))
      (
        result.userId,
        result.drafts.collect:
          case EventDraft.ScopesGranted(_, scopes, _) => ("granted", scopes)
          case EventDraft.ScopesRevoked(_, scopes, _) => ("revoked", scopes)
      )
    assertEquals(
      roleDrafts(PeopleOperation.ChangeRoles(admissionRoles(owner))),
      (Some(samUser.id), List(("revoked", Set(member)), ("granted", Set(owner))))
    )
    assertEquals(
      roleDrafts(PeopleOperation.ChangeRoles(admissionRoles(member))),
      (Some(samUser.id), Nil)
    )
    val restoredInvitation =
      draftsOf(change(removedInvitation(owner), PeopleOperation.Restore(admissionRoles(owner))))
    assertEquals(restoredInvitation.userId, None)

  private def createdUserScopes(drafts: List[EventDraft]): List[Option[Json]] =
    drafts.collect {
      case EventDraft.EntityCreated(entity, data, _) if entity == MarcelEntity.of[User].name =>
        data.get("scopes")
    }

  private val openSignUpEntry = EntryPolicy.OpenSignUp(admissionRoles(member))
  private val createdByOpenSignUp =
    Admission.enter(newcomer, EntryRequest.SignUp, openSignUpEntry, registry, appliedAt)

  test("AppPeople.drafts adds reserved scopes to a new or existing User"):
    def draftsWith(accessChange: AccessChange, rows: TestRow*): List[EventDraft] =
      given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](rows*)
      AppPeople.drafts(accessChange, Set(admin)).drafts
    val created = createdByOpenSignUp.fold(refusal => fail(s"$refusal"), identity)
    assertEquals(
      createdUserScopes(draftsWith(created)),
      List(Some(PermissionScopes(Set(member, admin)).asJson))
    )
    val samUser = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(member))
    )
    val holder = personWith(Some(MembershipStatus.Active), userScopes = Set(member))
    val existing = change(holder, PeopleOperation.ChangeRoles(admissionRoles(member)))
    assertEquals(
      draftsWith(existing.fold(refusal => fail(s"$refusal"), identity), row(samUser)).collect {
        case EventDraft.ScopesGranted(_, scopes, _) => scopes
      },
      List(Set(admin))
    )

  test("AppPeople.draftsWithNewUser creates the User with the roles and reserved scopes"):
    val created = createdByOpenSignUp.fold(refusal => fail(s"$refusal"), identity)
    val (userId, drafts) = AppPeople.draftsWithNewUser(created, Set(admin))
    assertEquals(
      createdUserScopes(drafts),
      List(Some(PermissionScopes(Set(member, admin)).asJson))
    )
    val creation = drafts.collectFirst {
      case EventDraft.EntityCreated(entity, _, Some(target))
          if entity == MarcelEntity.of[User].name =>
        RefTarget.toPreviewRefTo(target)
    }
    assertEquals(creation, Some(userId))
    assert(drafts.size > 1, "the membership drafts follow the User")

  private def settingsFor(entry: EntryPolicy) = AppAccessSettings(
    AccessPolicy(entry, approvedByOwner, Nil),
    registry,
    linkKey = None
  )

  test("SignUpAdmission.admitted refuses a closed entry as registration closed"):
    def settings(entry: EntryPolicy) = settingsFor(entry)
    def codeOf(entry: EntryPolicy, request: EntryRequest, person: PersonAccess = newcomer) =
      SignUpAdmission
        .admitted(person, request, settings(entry), appliedAt)
        .fold(error => OperationError.code(error), _ => "admitted")
    assertEquals(
      List(
        codeOf(EntryPolicy.InviteOnly, EntryRequest.SignUp),
        codeOf(approvalRequired, EntryRequest.UnprovenSignUp),
        codeOf(openSignUpEntry, EntryRequest.UnprovenSignUp),
        codeOf(approvalRequired, EntryRequest.SignUp),
        codeOf(openSignUpEntry, EntryRequest.UnprovenSignUp, active)
      ),
      List(
        "REGISTRATION_CLOSED",
        "REGISTRATION_CLOSED",
        "admitted",
        "admitted",
        "ACCESS_NOT_AVAILABLE"
      )
    )

  test("an anonymous sign-up probe cannot tell one standing from another"):
    def codeOf(person: PersonAccess) =
      SignUpAdmission
        .admitted(person, EntryRequest.UnprovenSignUp, settingsFor(openSignUpEntry), appliedAt)
        .fold(error => OperationError.code(error), _ => "admitted")
    val refused = everyStanding.map(_._1).map(codeOf).filterNot(_ == "admitted")
    assertEquals(refused.distinct, List("ACCESS_NOT_AVAILABLE"))

  test("an applicant is told their own standing once the email is proven"):
    def codeOf(person: PersonAccess) =
      SignUpAdmission
        .admitted(person, EntryRequest.SignUp, settingsFor(openSignUpEntry), appliedAt)
        .fold(error => OperationError.code(error), _ => "admitted")
    assertEquals(codeOf(active), "ALREADY_A_MEMBER")
    assertEquals(codeOf(waiting), "REQUEST_AWAITING_APPROVAL")

  test("NewAccounts.drafts ends the batch with the account's credential"):
    val created = createdByOpenSignUp.fold(refusal => fail(s"$refusal"), identity)
    val drafts = NewAccounts.drafts(created, Some("bcrypt-hash"), Nil, Set(admin))
    assertEquals(createdUserScopes(drafts).size, 1)
    drafts.last match
      case EventDraft.EntityCreated(entity, data, _) =>
        assertEquals(entity, MarcelEntity.of[UserCredential].name)
        assertEquals(data.get("hashedPassword"), Some("bcrypt-hash".asJson))
      case other => fail(s"unexpected $other")

  test("a newly issued invitation link is emailed in the batch that issues it"):
    def requestsOf(
        admission: Either[AccessRefusal, AccessChange]
    ): List[MarcelInvitationEmailRequested] =
      draftsOf(admission).drafts
        .collect { case requested: EventDraft.EffectRequested => requested.payload }
        .map(_.as[MarcelInvitationEmailRequested].fold(failure => fail(failure.message), identity))
    val samMembership = membershipRow(MembershipStatus.Active).id
    assertEquals(
      requestsOf(change(newcomer, PeopleOperation.Invite(admissionRoles(member)))).map(request =>
        (request.to, request.linkCounter)
      ),
      List((sam, LinkCounter.first))
    )
    assertEquals(
      requestsOf(change(invited, PeopleOperation.ResendInvitation)),
      List(MarcelInvitationEmailRequested(sam, samMembership, LinkCounter.first.next, decidedAt))
    )
    assertEquals(
      requestsOf(
        change(removedInvitation(member), PeopleOperation.Restore(admissionRoles(member)))
      ),
      List(MarcelInvitationEmailRequested(sam, samMembership, LinkCounter.first.next, decidedAt))
    )
    assertEquals(requestsOf(change(invited, PeopleOperation.Remove)), Nil)
    assertEquals(
      requestsOf(Admission.enter(invited, acceptLink, approvalRequired, registry, appliedAt)),
      Nil
    )

  test("AppPeople.directory lists everyone, with history, only to people authority"):
    val samUser = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(member))
    )
    val declinedRow = applicationRow("a1", ApplicationOutcome.Declined(decision))
    given TypedDb[EmptyTuple] =
      TestDb
        .of[EmptyTuple](row(samUser), row(membershipRow(MembershipStatus.Active)), row(declinedRow))
    assertEquals(
      AppPeople.directory(steward),
      Right(
        List(
          ListedPerson(
            PersonAccess(
              sam,
              Some(membershipRow(MembershipStatus.Active)),
              List(declinedRow),
              Set(member),
              Some(samUser.id)
            ),
            delivery = None
          )
        )
      )
    )
    val bystander = actorWith(PeopleGrants.none, approval = ApprovalAuthority.Undeclared)
    assertEquals(
      AppPeople.directory(bystander),
      Left(AccessRefusal.Unauthorized(AuthorityRefusal.CannotViewPeople))
    )

  test("refusals render as operation errors that name the operation to use instead"):
    def rendered(refusal: AccessRefusal): (String, String) =
      val error = refusal.toOperationError
      (OperationError.code(error), OperationError.sourceText(error))
    assertEquals(
      rendered(AccessRefusal.Conflict(AccessStanding.Invited)),
      ("PERSON_INVITED", "This person already has an invitation. Resend it instead.")
    )
    assertEquals(
      rendered(AccessRefusal.Conflict(AccessStanding.Removed)),
      ("PERSON_REMOVED", "This person was removed. Restore their access instead.")
    )
    assertEquals(
      rendered(AccessRefusal.Unauthorized(outsideGrant(owner))),
      ("ROLES_OUTSIDE_AUTHORITY", "You can't assign these roles: Owner.")
    )
    assertEquals(
      rendered(
        AccessRefusal.Unauthorized(
          AuthorityRefusal.RolesOutsideAuthority(NonEmptySet.of(owner, admin))
        )
      ),
      ("ROLES_OUTSIDE_AUTHORITY", "You can't assign these roles: Owner, marcel:admin.")
    )
    assertEquals(
      rendered(AccessRefusal.EntryClosed),
      ("ENTRY_CLOSED", "This app only admits invited people.")
    )
    assert(
      AccessRefusal
        .Conflict(AccessStanding.Active)
        .toOperationError
        .isInstanceOf[OperationError.Conflict]
    )
    assert(
      AccessRefusal
        .Unauthorized(AuthorityRefusal.CannotInvite)
        .toOperationError
        .isInstanceOf[OperationError.Permission]
    )

  test("every refusal has its own stable code"):
    import AuthorityRefusal.*
    val codes = List(
      AccessRefusal.Unauthorized(CannotInvite) -> "CANNOT_INVITE",
      AccessRefusal.Unauthorized(CannotDecideApplications) -> "CANNOT_DECIDE_APPLICATIONS",
      AccessRefusal.Unauthorized(CannotManagePeople) -> "CANNOT_MANAGE_PEOPLE",
      AccessRefusal.Unauthorized(CannotViewPeople) -> "CANNOT_VIEW_PEOPLE",
      AccessRefusal.Unauthorized(outsideTarget(owner)) -> "PERSON_OUTSIDE_AUTHORITY",
      AccessRefusal.Unauthorized(outsideGrant(owner)) -> "ROLES_OUTSIDE_AUTHORITY",
      AccessRefusal.Conflict(AccessStanding.Active) -> "PERSON_ACTIVE",
      AccessRefusal.Conflict(AccessStanding.Invited) -> "PERSON_INVITED",
      AccessRefusal.Conflict(AccessStanding.AwaitingApproval) -> "PERSON_AWAITING_APPROVAL",
      AccessRefusal.Conflict(AccessStanding.Removed) -> "PERSON_REMOVED",
      AccessRefusal.Conflict(AccessStanding.Declined) -> "PERSON_DECLINED",
      AccessRefusal.Conflict(AccessStanding.Blocked) -> "PERSON_BLOCKED",
      AccessRefusal.Conflict(AccessStanding.NeverAdmitted) -> "PERSON_NEVER_ADMITTED",
      AccessRefusal.EntryClosed -> "ENTRY_CLOSED",
      AccessRefusal.EmailOwnershipUnproven -> "INVITATION_LINK_INVALID"
    )
    for (refusal, code) <- codes do
      assertEquals(OperationError.code(refusal.toOperationError), code, s"$refusal")
    assertEquals(
      OperationError.sourceText(AccessRefusal.Conflict(AccessStanding.Declined).toOperationError),
      "This person's last request was declined."
    )

  private def kindOf(error: OperationError): String = error match
    case _: OperationError.Permission => "permission"
    case _: OperationError.Conflict => "conflict"
    case other => fail(s"unexpected $other")

  test("each refusal renders its code, kind and copy for the actor managing people"):
    val rendered = AccessStanding.values.toList.map { standing =>
      val error = AccessRefusal.Conflict(standing).toOperationError
      standing -> (OperationError.code(error), kindOf(error), OperationError.sourceText(error))
    }
    assertEquals(
      rendered,
      List(
        AccessStanding.Active -> (
          "PERSON_ACTIVE",
          "conflict",
          "This person already has access. Change their roles instead."
        ),
        AccessStanding.Invited -> (
          "PERSON_INVITED",
          "conflict",
          "This person already has an invitation. Resend it instead."
        ),
        AccessStanding.AwaitingApproval -> (
          "PERSON_AWAITING_APPROVAL",
          "conflict",
          "This person is waiting for approval. Approve or decline their request instead."
        ),
        AccessStanding.Removed -> (
          "PERSON_REMOVED",
          "conflict",
          "This person was removed. Restore their access instead."
        ),
        AccessStanding.Declined -> (
          "PERSON_DECLINED",
          "conflict",
          "This person's last request was declined."
        ),
        AccessStanding.Blocked -> (
          "PERSON_BLOCKED",
          "conflict",
          "This person is blocked. Unblock them first."
        ),
        AccessStanding.NeverAdmitted -> (
          "PERSON_NEVER_ADMITTED",
          "conflict",
          "This person has no access to this app."
        )
      )
    )
    val others = List(
      AccessRefusal.EntryClosed -> (
        "ENTRY_CLOSED",
        "permission",
        "This app only admits invited people."
      ),
      AccessRefusal.EmailOwnershipUnproven -> (
        "INVITATION_LINK_INVALID",
        "permission",
        "This invitation link is not valid. Ask for a new invitation."
      ),
      AccessRefusal.InvitationsUnavailable -> (
        "INVITATIONS_UNAVAILABLE",
        "conflict",
        "Invitations are not available for this app right now."
      ),
      AccessRefusal.Unauthorized(AuthorityRefusal.CannotInvite) -> (
        "CANNOT_INVITE",
        "permission",
        "You can't invite people to this app."
      )
    )
    for (refusal, (code, kind, copy)) <- others do
      val error = refusal.toOperationError
      assertEquals(
        (OperationError.code(error), kindOf(error), OperationError.sourceText(error)),
        (code, kind, copy),
        s"$refusal"
      )

  test("an applicant is refused in the words of the person acting on themselves"):
    val rendered = AccessStanding.values.toList.map { standing =>
      val error = AccessRefusal.Conflict(standing).toApplicantError
      standing -> (OperationError.code(error), kindOf(error), OperationError.sourceText(error))
    }
    assertEquals(
      rendered,
      List(
        AccessStanding.Active -> (
          "ALREADY_A_MEMBER",
          "conflict",
          "You already have access to this app."
        ),
        AccessStanding.Invited -> (
          "INVITATION_PENDING",
          "conflict",
          "You were invited. Use the link in your invitation email."
        ),
        AccessStanding.AwaitingApproval -> (
          "REQUEST_AWAITING_APPROVAL",
          "conflict",
          "Your request is waiting for approval."
        ),
        AccessStanding.Removed -> (
          "ACCESS_NOT_AVAILABLE",
          "conflict",
          "This app is not open to you."
        ),
        AccessStanding.Declined -> (
          "ACCESS_NOT_AVAILABLE",
          "conflict",
          "This app is not open to you."
        ),
        AccessStanding.Blocked -> (
          "ACCESS_NOT_AVAILABLE",
          "conflict",
          "This app is not open to you."
        ),
        AccessStanding.NeverAdmitted -> (
          "ACCESS_NOT_AVAILABLE",
          "conflict",
          "This app is not open to you."
        )
      )
    )
    assertEquals(
      OperationError.code(AccessRefusal.EntryClosed.toApplicantError),
      "ENTRY_CLOSED"
    )
