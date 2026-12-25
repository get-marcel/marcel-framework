package marcel.test

import java.time.Instant

import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.appaccess.*
import marcel.testkit.{TestDb, row}
import munit.FunSuite

import AppAccessFixtures.*

class AdmittedUsersSpec extends FunSuite:

  private val user = User(
    RefTo("user-sam"),
    Instant.ofEpochMilli(1L),
    Instant.ofEpochMilli(1L),
    sam,
    true,
    PermissionScopes(Set(member))
  )

  private def dbWith(status: Option[MembershipStatus]): TypedDb[EmptyTuple] =
    TestDb.of[EmptyTuple]((row(user) :: status.toList.map(s => row(membershipRow(s))))*)

  private val everyStatus = List(
    MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, appliedAt),
    MembershipStatus.AwaitingApproval(appliedAt),
    MembershipStatus.Removed(RemovedFrom.Active)
  )

  test("a User with an Active membership is found and is admitted"):
    given TypedDb[EmptyTuple] = dbWith(Some(MembershipStatus.Active))
    assertEquals(AdmittedUsers.find(user.id), Some(user))
    assert(AdmittedUsers.isAdmitted(user.id))

  test("a User whose membership is not Active is not found"):
    everyStatus.foreach { status =>
      given TypedDb[EmptyTuple] = dbWith(Some(status))
      assertEquals(AdmittedUsers.find(user.id), None, status.toString)
      assert(!AdmittedUsers.isAdmitted(user.id), status.toString)
    }

  test("a User without any membership is not found"):
    given TypedDb[EmptyTuple] = dbWith(None)
    assertEquals(AdmittedUsers.find(user.id), None)
    assert(!AdmittedUsers.isAdmitted(user.id))

  test("a missing User never inherits another User's membership"):
    given TypedDb[EmptyTuple] = dbWith(Some(MembershipStatus.Active))
    val ghost = RefTo[User]("ghost")
    assertEquals(AdmittedUsers.find(ghost), None)
    assert(!AdmittedUsers.isAdmitted(ghost))
    assertEquals(AdmittedUsers.find(user.id), Some(user))

  test("a User with only an application on record is not found"):
    given TypedDb[EmptyTuple] =
      TestDb
        .of[EmptyTuple](row(user), row(applicationRow("a1", ApplicationOutcome.Declined(decision))))
    assertEquals(AdmittedUsers.find(user.id), None)
    assert(!AdmittedUsers.isAdmitted(user.id))

  test("AppMembership.of finds the membership of a User ID and nothing else"):
    given TypedDb[EmptyTuple] = dbWith(Some(MembershipStatus.Active))
    assertEquals(AppMembership.of(user.id).map(_.status), Some(MembershipStatus.Active))
    assertEquals(AppMembership.of(RefTo[User]("other-user")), None)
