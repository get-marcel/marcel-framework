package marcel.test

import java.time.Instant

import cats.data.NonEmptySet
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.InvitationProofKey
import marcel.i18n.{Catalog, CopyCatalog, LocaleFormat, Locale, Messages}
import marcel.testkit.{TestDb, row}
import munit.FunSuite

import AppAccessFixtures.*

class PeopleDirectorySpec extends FunSuite:

  private val ownerGrants = PeopleGrants(
    canInvite = true,
    assignableRoles = admissionRoles(owner, lead, member),
    management = ManagementReach.Everyone
  )
  private val leadGrants = PeopleGrants(
    canInvite = true,
    assignableRoles = admissionRoles(member),
    management = ManagementReach.WithinAssignableRoles
  )
  private val policy = AccessPolicy(
    EntryPolicy.ApprovalRequired(admissionRoles(member)),
    ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)),
    List(PeopleAuthority(owner, ownerGrants), PeopleAuthority(lead, leadGrants))
  )

  private def actorHolding(roles: PermissionScope*): AccessActor =
    val user =
      User(
        RefTo("user-actor"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        stewardEmail,
        true,
        PermissionScopes(roles.toSet)
      )
    val membership =
      AppMembership(
        RefTo("membership-actor"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        None,
        MembershipStatus.Active,
        Some(user.id)
      )
    given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](row(user), row(membership))
    AppPeople.actor(user, policy)

  private val portuguese = new Messages(
    Locale.PtBr,
    Catalog(
      Locale.PtBr,
      Map.empty,
      Map(EnumName("AppRole") -> Map("Owner" -> "Dona", "Lead" -> "Líder", "Member" -> "Membro"))
    ),
    LocaleFormat.of(Locale.PtBr),
    CopyCatalog.empty
  )

  private val ownerActor = actorHolding(owner)
  private val leadActor = actorHolding(lead)

  private def issuedTo(recipient: Email) =
    IssuedEmail(
      membershipRow(MembershipStatus.Active).id,
      LinkCounter.first,
      recipient,
      decidedAt.minusSeconds(60),
      InvitationDelivery.Sent
    )

  private def decisionFor(
      actor: AccessActor,
      accessPolicy: AccessPolicy = policy,
      linkKey: Option[InvitationProofKey] = Some(PeopleRuntime.linkKey),
      issued: List[IssuedEmail] = Nil
  ): PeopleDecision =
    PeopleDecision(
      AppAccessSettings(accessPolicy, registry, linkKey),
      actor,
      decidedAt,
      issued
    )

  private def actionsFor(person: PersonAccess, actor: AccessActor): List[PersonAction] =
    PersonAction.offered(person, decisionFor(actor))

  test("an owner is offered every action that fits the person's standing"):
    import PersonAction.*
    assertEquals(actionsFor(waiting, ownerActor), List(Approve, Decline, Block))
    assertEquals(actionsFor(blocked, ownerActor), List(Unblock))
    assertEquals(actionsFor(invited, ownerActor), List(ResendInvitation, Remove))
    assertEquals(actionsFor(active, ownerActor), List(ChangeRoles, Remove))
    assertEquals(actionsFor(removed, ownerActor), List(Restore))
    assertEquals(actionsFor(declined, ownerActor), Nil)

  test("a lead is offered nothing for a person holding a role beyond the lead's authority"):
    import PersonAction.*
    val activeOwner = personWith(Some(MembershipStatus.Active), userScopes = Set(owner))
    assertEquals(actionsFor(active, leadActor), List(ChangeRoles, Remove))
    assertEquals(actionsFor(activeOwner, leadActor), Nil)
    assertEquals(actionsFor(removed, leadActor), Nil)

  test("a lead without approval authority is not offered application decisions"):
    assertEquals(actionsFor(waiting, leadActor), Nil)
    assertEquals(actionsFor(blocked, leadActor), List(PersonAction.Unblock))

  test("the marcel:admin fallback approver can decide but is not offered unblock"):
    val undeclared = policy.copy(approval = ApprovalAuthority.Undeclared, authorities = Nil)
    val user = User(
      RefTo("user-admin"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      stewardEmail,
      true,
      PermissionScopes(Set(PermissionScope.MarcelAdmin))
    )
    val membership =
      AppMembership(
        RefTo("membership-admin"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        None,
        MembershipStatus.Active,
        Some(user.id)
      )
    val fallback =
      given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](row(user), row(membership))
      AppPeople.actor(user, undeclared)
    val fallbackDecision = decisionFor(fallback, undeclared)
    assertEquals(
      PersonAction.offered(waiting, fallbackDecision),
      List(PersonAction.Approve, PersonAction.Decline, PersonAction.Block)
    )
    assertEquals(PersonAction.offered(blocked, fallbackDecision), Nil)

  test("an exhausted invitation budget or a missing link key withdraws the resend offer"):
    val spent = List.fill(3)(issuedTo(sam))
    assertEquals(
      PersonAction.offered(invited, decisionFor(ownerActor, issued = spent)),
      List(PersonAction.Remove)
    )
    assertEquals(
      PersonAction.offered(invited, decisionFor(ownerActor, linkKey = None)),
      List(PersonAction.Remove)
    )

  test("the sole manager is offered neither removal nor a role change on themselves"):
    val soleOwner = personWith(
      Some(MembershipStatus.Active),
      userScopes = Set(owner)
    ).copy(email = stewardEmail)
    assertEquals(actionsFor(soleOwner, ownerActor), Nil)

  test("an application record names who decided and an entry-mode change as nobody"):
    val modeChange = Decision(
      DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.OpenSignUp),
      decidedAt
    )
    assertEquals(
      ApplicationRecord.of(applicationRow("a1", ApplicationOutcome.Declined(decision))),
      List(ApplicationRecord(appliedAt, ApplicationResult.Declined, Some(stewardEmail), decidedAt))
    )
    assertEquals(
      ApplicationRecord.of(applicationRow("a2", ApplicationOutcome.Approved(modeChange))),
      List(ApplicationRecord(appliedAt, ApplicationResult.Approved, None, decidedAt))
    )
    assertEquals(
      ApplicationRecord.of(applicationRow("a3", ApplicationOutcome.Blocked(decision, None))),
      List(ApplicationRecord(appliedAt, ApplicationResult.Blocked, Some(stewardEmail), decidedAt))
    )

  test("a lifted block keeps who blocked and when, then who lifted it"):
    val liftedAt = decidedAt.plusSeconds(60)
    assertEquals(
      ApplicationRecord.of(
        applicationRow(
          "a4",
          ApplicationOutcome.Blocked(decision, Some(Decision(DecidedBy.Person(sam), liftedAt)))
        )
      ),
      List(
        ApplicationRecord(appliedAt, ApplicationResult.Blocked, Some(stewardEmail), decidedAt),
        ApplicationRecord(appliedAt, ApplicationResult.BlockLifted, Some(sam), liftedAt)
      )
    )

  test("an entry shows the roles each standing keeps, app roles only and sorted"):
    val activeWithReserved = personWith(
      Some(MembershipStatus.Active),
      userScopes = Set(member, owner, PermissionScope.MarcelAdmin)
    )
    def rolesOf(person: PersonAccess): List[PermissionScope] =
      PersonEntry
        .of(ListedPerson(person, None), decisionFor(ownerActor), registry.labels(Messages.source))
        .roles
        .map(_.scope)
    assertEquals(rolesOf(activeWithReserved), List(owner, member))
    assertEquals(rolesOf(invited), List(member))
    assertEquals(rolesOf(removed), List(owner))
    assertEquals(rolesOf(waiting), Nil)

  test("an invited entry carries its delivery and its actions"):
    val entry = PersonEntry.of(
      ListedPerson(invited, Some(InvitationDelivery.Failed)),
      decisionFor(ownerActor),
      registry.labels(Messages.source)
    )
    assertEquals(entry.standing, AccessStanding.Invited)
    assertEquals(entry.delivery, Some(InvitationDelivery.Failed))
    assertEquals(entry.actions, List(PersonAction.ResendInvitation, PersonAction.Remove))

  test("the directory offers invitation and role choices only within the actor's authority"):
    val listed = List(ListedPerson(active, None))
    def directoryFor(actor: AccessActor) =
      PeopleDirectory.of(listed, decisionFor(actor), registry.labels(Messages.source))
    val forOwner = directoryFor(ownerActor)
    assertEquals(forOwner.canInvite, true)
    assertEquals(forOwner.assignableRoles.map(_.scope), List(owner, lead, member))
    val forLead = directoryFor(leadActor)
    assertEquals(forLead.canInvite, true)
    assertEquals(forLead.assignableRoles.map(_.scope), List(member))
    val forBystander = directoryFor(actorHolding())
    assertEquals(forBystander.canInvite, false)
    assertEquals(forBystander.assignableRoles, Nil)

  test("role labels come from the app catalog in the page's locale, in enum order"):
    val directory = PeopleDirectory.of(
      List(ListedPerson(active, None)),
      decisionFor(ownerActor),
      registry.labels(portuguese)
    )
    assertEquals(
      directory.assignableRoles,
      List(
        LabeledRole(owner, "Dona"),
        LabeledRole(lead, "Líder"),
        LabeledRole(member, "Membro")
      )
    )
    assertEquals(directory.people.map(_.roles), List(List(LabeledRole(member, "Membro"))))

  test("an untranslated role falls back to its English source label"):
    val directory =
      PeopleDirectory.of(Nil, decisionFor(leadActor), registry.labels(Messages.source))
    assertEquals(directory.assignableRoles, List(LabeledRole(member, "Member")))

  test("a held scope the app enum no longer declares is left out of the entry"):
    val renamed = PermissionScope("Retired")
    val person = personWith(Some(MembershipStatus.Active), userScopes = Set(member, renamed))
    val entry =
      PersonEntry.of(
        ListedPerson(person, None),
        decisionFor(ownerActor),
        registry.labels(portuguese)
      )
    assertEquals(entry.roles, List(LabeledRole(member, "Membro")))

  test("a person action maps to the operation it is offered as"):
    assertEquals(PersonAction.Restore.operation, PeopleOperation.Restore(AdmissionRoles.none))
    assertEquals(
      PersonAction.ChangeRoles.operation,
      PeopleOperation.ChangeRoles(AdmissionRoles.none)
    )
    assertEquals(PersonAction.Remove.operation, PeopleOperation.Remove)

  test("an application decision maps to its operation"):
    assertEquals(ApplicationDecision.Approve.operation, PeopleOperation.Approve)
    assertEquals(ApplicationDecision.Decline.operation, PeopleOperation.Decline)
    assertEquals(ApplicationDecision.Block.operation, PeopleOperation.Block)
