package marcel.test

import java.time.Instant

import marcel.core.*
import marcel.entity.*
import marcel.values.*
import marcel.appaccess.*
import munit.FunSuite

import AppAccessFixtures.*

class AccessReconciliationSpec extends FunSuite:

  private val ana = Email.unsafe("ana@example.com")
  private val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(member))
  private val approvalRequired = EntryPolicy.ApprovalRequired(admissionRoles(member))

  private type Outcome =
    (Email, Option[MembershipStatus], Option[ApplicationChange], Option[RoleChange])

  private def reconciled(people: List[PersonAccess], entry: EntryPolicy): List[Outcome] =
    AccessReconciliation
      .atBoot(people, entry, decidedAt)
      .map(change =>
        (change.person.email, change.resultingStatus, change.application, change.roleChange)
      )

  private val unadmittedSam =
    PersonAccess(sam, None, Nil, Set(member), Some(RefTo[User]("user-sam")))
  private val activeAna = PersonAccess(
    ana,
    Some(
      AppMembership(
        RefTo("membership-ana"),
        Instant.ofEpochMilli(1L),
        Instant.ofEpochMilli(1L),
        None,
        MembershipStatus.Active,
        Some(RefTo[User]("user-ana"))
      )
    ),
    Nil,
    Set(owner)
  )

  test("boot leaves accounts without membership unadmitted in every entry mode"):
    for entry <- List(EntryPolicy.InviteOnly, openSignUp, approvalRequired) do
      assertEquals(reconciled(List(unadmittedSam), entry), Nil, s"$entry")
    assertEquals(reconciled(List(activeAna, declined), openSignUp), Nil)

  test("open sign-up admits each waiting applicant with the open sign-up roles"):
    val byModeChange =
      Decision(
        DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.OpenSignUp),
        decidedAt
      )
    assertEquals(
      reconciled(List(activeAna, waiting), openSignUp),
      List(
        (
          sam,
          Some(MembershipStatus.Active),
          Some(ApplicationChange.Decided(appliedAt, ApplicationOutcome.Approved(byModeChange))),
          Some(RoleChange(admissionRoles(member), AdmissionRoles.none))
        )
      )
    )

  test("invite-only declines each waiting applicant and records the mode change"):
    val byModeChange =
      Decision(
        DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.InviteOnly),
        decidedAt
      )
    assertEquals(
      reconciled(List(activeAna, waiting), EntryPolicy.InviteOnly),
      List(
        (
          sam,
          None,
          Some(ApplicationChange.Decided(appliedAt, ApplicationOutcome.Declined(byModeChange))),
          None
        )
      )
    )

  test("approval-required leaves waiting applicants waiting"):
    assertEquals(reconciled(List(activeAna, waiting), approvalRequired), Nil)

  test("admitByFramework makes any standing Active and grants the given roles"):
    for person <- List(newcomer, removed, invited, waiting, declined) do
      val change = Admission.admitByFramework(person, admissionRoles(owner))
      assertEquals(
        (change.resultingStatus, change.application, change.roleChange),
        (
          Some(MembershipStatus.Active),
          None,
          Some(RoleChange.between(person.userScopes, admissionRoles(owner)))
        ),
        s"${person.standing}"
      )
