package marcel.test

import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.appaccess.*
import marcel.testkit.{TestDb, TestRow, row}
import munit.FunSuite

import java.time.Instant

import AppAccessFixtures.*

class PersonAccessSpec extends FunSuite:

  test("standing reports the membership status when there is one"):
    assertEquals(invited.standing, AccessStanding.Invited)
    assertEquals(waiting.standing, AccessStanding.AwaitingApproval)
    assertEquals(active.standing, AccessStanding.Active)
    assertEquals(removed.standing, AccessStanding.Removed)

  test("standing without membership comes from the decided attempts"):
    assertEquals(newcomer.standing, AccessStanding.NeverAdmitted)
    assertEquals(declined.standing, AccessStanding.Declined)
    assertEquals(blocked.standing, AccessStanding.Blocked)
    val lifted = ApplicationOutcome.Blocked(decision, lifted = Some(decision))
    assertEquals(
      personWith(applications = List(applicationRow("a1", lifted))).standing,
      AccessStanding.NeverAdmitted
    )

  test("standing and blocked do not depend on the order of the history"):
    val declinedEarlier = applicationRow(
      "a-declined",
      ApplicationOutcome.Declined(decision),
      applied = Instant.ofEpochMilli(2L)
    )
    val blockedLater = applicationRow(
      "a-blocked",
      ApplicationOutcome.Blocked(decision, lifted = None),
      applied = Instant.ofEpochMilli(9L)
    )
    val liftedLater = applicationRow(
      "a-lifted",
      ApplicationOutcome.Blocked(decision, lifted = Some(decision)),
      applied = Instant.ofEpochMilli(9L)
    )
    List(List(declinedEarlier, blockedLater), List(blockedLater, declinedEarlier)).foreach {
      history =>
        val person = personWith(applications = history)
        assertEquals(person.standing, AccessStanding.Blocked)
        assertEquals(person.blocked.map(_.application), Some(blockedLater))
    }
    List(List(declinedEarlier, liftedLater), List(liftedLater, declinedEarlier)).foreach {
      history =>
        assertEquals(personWith(applications = history).standing, AccessStanding.NeverAdmitted)
    }
    val declinedLater = declinedEarlier.copy(appliedAt = Instant.ofEpochMilli(20L))
    List(List(liftedLater, declinedLater), List(declinedLater, liftedLater)).foreach { history =>
      assertEquals(personWith(applications = history).standing, AccessStanding.Declined)
    }

  test("attemptOrder sorts by application time, then by id"):
    val first =
      applicationRow("a-b", ApplicationOutcome.Declined(decision), Instant.ofEpochMilli(1L))
    val tied =
      applicationRow("a-a", ApplicationOutcome.Declined(decision), Instant.ofEpochMilli(5L))
    val tiedLater = tied.copy(id = RefTo("a-c"))
    assertEquals(
      List(tiedLater, tied, first).sorted(using AccessApplication.attemptOrder),
      List(first, tied, tiedLater)
    )

  test("blocked ignores declined and lifted attempts"):
    assertEquals(blocked.blocked, Some(BlockedApplication(blockedApplication, decision)))
    assertEquals(declined.blocked, None)
    val lifted = applicationRow("a1", ApplicationOutcome.Blocked(decision, Some(decision)))
    assertEquals(personWith(applications = List(lifted)).blocked, None)

  test("blocked is empty while a membership exists"):
    assertEquals(waiting.copy(applications = List(blockedApplication)).blocked, None)

  test("lifting a block keeps the original decision and records who lifted it"):
    val lifter = Decision(DecidedBy.Person(sam), decidedAt.plusSeconds(60))
    assertEquals(
      BlockedApplication(blockedApplication, decision).lifted(by = lifter),
      ApplicationChange.BlockLifted(
        blockedApplication,
        ApplicationOutcome.Blocked(decision, lifted = Some(lifter))
      )
    )

  test("membershipStatus is the status of the membership row, if there is one"):
    assertEquals(newcomer.membershipStatus, None)
    assertEquals(active.membershipStatus, Some(MembershipStatus.Active))
    assertEquals(waiting.membershipStatus, Some(MembershipStatus.AwaitingApproval(appliedAt)))

  test("restorableRoles shows the removed person's previous roles"):
    assertEquals(removed.restorableRoles, Set(owner))
    val removedInvitation = RemovedFrom.Invitation(admissionRoles(member), LinkCounter.first)
    assertEquals(
      personWith(Some(MembershipStatus.Removed(removedInvitation))).restorableRoles,
      Set(member)
    )
    assertEquals(active.restorableRoles, Set.empty[PermissionScope])

  test("AppPeople.access reads one email's rows in attempt order and its User scopes"):
    val later = applicationRow(
      "a-later",
      ApplicationOutcome.Approved(decision),
      applied = Instant.ofEpochMilli(9L)
    )
    val earlier = applicationRow(
      "a-earlier",
      ApplicationOutcome.Declined(decision),
      applied = Instant.ofEpochMilli(2L)
    )
    val user = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(member))
    )
    given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](
      row(user),
      row(membershipRow(MembershipStatus.Active)),
      row(later),
      row(earlier)
    )
    val expected =
      PersonAccess(
        sam,
        Some(membershipRow(MembershipStatus.Active)),
        List(earlier, later),
        Set(member),
        Some(user.id)
      )
    assertEquals(AppPeople.access(sam), expected)
    assertEquals(AppPeople.everyone, List(expected))

  test("the managers an actor sees are the Active holders of a role that manages people"):
    def userWith(name: String, roles: PermissionScope*) = User(
      RefTo(s"user-$name"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      Email.unsafe(s"$name@example.com"),
      true,
      PermissionScopes(roles.toSet)
    )
    val steward = userWith("ana", owner)
    val people =
      List(
        steward,
        userWith("ben", lead),
        userWith("cleo", lead, owner),
        userWith("dan", member),
        userWith("eve")
      )
    val withoutMembership = userWith("finn", owner)
    val users = TestDb.of[EmptyTuple]((withoutMembership :: people).map(row(_))*).rawDb
    given db: TypedDb[Any] = TypedDb.detached[Any](
      people.foldLeft(users)((rows, user) => withActiveMember(rows, user.email))
    )
    def managersUnder(authorities: (PermissionScope, ManagementReach)*): Set[String] =
      val policy = AccessPolicy(
        EntryPolicy.InviteOnly,
        ApprovalAuthority.Undeclared,
        authorities.toList.map((role, reach) =>
          PeopleAuthority(role, PeopleGrants.none.copy(management = reach))
        )
      )
      val managers = AppPeople.actor(steward, policy).managers
      assertEquals(managers, ManagerRoster.of(AppPeople.everyone, policy))
      managers.holders.map(_.value.takeWhile(_ != '@'))
    import ManagementReach.{Everyone, Nobody, WithinAssignableRoles}
    assertEquals(managersUnder(), Set.empty[String])
    assertEquals(managersUnder(owner -> Nobody), Set.empty[String])
    assertEquals(managersUnder(owner -> Everyone), Set("ana", "cleo"))
    assertEquals(managersUnder(owner -> Nobody, owner -> Everyone), Set("ana", "cleo"))
    assertEquals(managersUnder(lead -> WithinAssignableRoles, owner -> Nobody), Set("ben", "cleo"))
    assertEquals(
      managersUnder(lead -> WithinAssignableRoles, owner -> Everyone),
      Set("ana", "ben", "cleo")
    )

  test("AppPeople.everyone lists users, members and applicants once, by email"):
    val bob = Email.unsafe("bob@example.com")
    val cleo = Email.unsafe("cleo@example.com")
    val bobUser = User(
      RefTo("user-bob"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      bob,
      true,
      PermissionScopes(Set(owner))
    )
    val samUser = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes.empty
    )
    val cleoUser = User(
      RefTo("user-cleo"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      cleo,
      true,
      PermissionScopes.empty
    )
    val cleoApplication = applicationRow("a-cleo", ApplicationOutcome.Declined(decision))
      .copy(email = cleo, userId = Some(cleoUser.id))
    given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](
      row(bobUser),
      row(samUser),
      row(cleoUser),
      row(membershipRow(MembershipStatus.AwaitingApproval(appliedAt))),
      row(cleoApplication)
    )
    assertEquals(
      AppPeople.everyone,
      List(
        PersonAccess(bob, None, Nil, Set(owner), Some(bobUser.id)),
        PersonAccess(cleo, None, List(cleoApplication), Set.empty, Some(cleoUser.id)),
        PersonAccess(
          sam,
          Some(membershipRow(MembershipStatus.AwaitingApproval(appliedAt))),
          Nil,
          Set.empty,
          Some(samUser.id)
        )
      )
    )

  test("AccessStanding.of names the standing of each membership status"):
    assertEquals(
      List(
        MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, appliedAt),
        MembershipStatus.AwaitingApproval(appliedAt),
        MembershipStatus.Active,
        MembershipStatus.Removed(RemovedFrom.Active)
      ).map(AccessStanding.of),
      List(
        AccessStanding.Invited,
        AccessStanding.AwaitingApproval,
        AccessStanding.Active,
        AccessStanding.Removed
      )
    )

  test("AppPeople.access reads one email's standing from the rows"):
    val user = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(member))
    )
    def canActWith(rows: Seq[TestRow]): Boolean =
      given TypedDb[EmptyTuple] = TestDb.of[EmptyTuple](rows*)
      AppPeople.access(sam).canAct
    assertEquals(canActWith(List(row(user))), false)
    assertEquals(canActWith(List(row(user), row(membershipRow(MembershipStatus.Active)))), true)
    assertEquals(
      canActWith(List(row(user), row(membershipRow(MembershipStatus.Removed(RemovedFrom.Active))))),
      false
    )
    assertEquals(
      canActWith(List(row(user), row(applicationRow("a1", ApplicationOutcome.Declined(decision))))),
      false
    )
    assertEquals(canActWith(List(row(user), row(blockedApplication))), false)

  test("canAct admits only Active people"):
    assertEquals(
      List(active, newcomer, waiting, invited, removed, declined, blocked).map(_.canAct),
      List(true, false, false, false, false, false, false)
    )

  test("canAct and canResetPassword are decided by standing alone"):
    assertEquals(
      AccessStanding.values.toList.filter(_.canAct),
      List(AccessStanding.Active)
    )
    assertEquals(
      AccessStanding.values.toList.filter(_.canResetPassword),
      List(AccessStanding.Active, AccessStanding.Invited, AccessStanding.AwaitingApproval)
    )

  test("PersonAccess round-trips through its codec"):
    val person = personWith(
      Some(MembershipStatus.AwaitingApproval(appliedAt)),
      List(applicationRow("a1", ApplicationOutcome.Declined(decision)), blockedApplication)
    )
    assertEquals(decode[PersonAccess](person.asJson.noSpaces), Right(person))
