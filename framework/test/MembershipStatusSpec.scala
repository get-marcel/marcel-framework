package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.policy.*
import marcel.appaccess.*
import munit.FunSuite

import java.time.Instant

import AppAccessFixtures.*

class MembershipStatusSpec extends FunSuite:

  private val invited =
    MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, appliedAt)
  private val removedInvitation =
    MembershipStatus.Removed(RemovedFrom.Invitation(admissionRoles(member), LinkCounter.first))

  test("an invitation status round-trips with its roles, counter and issue time"):
    List(invited, removedInvitation).foreach { status =>
      assertEquals(status.asJson.as[MembershipStatus], Right(status))
    }

  test("an invitation never decodes with marcel:admin among its roles"):
    val roles = Json.arr(member.asJson, PermissionScope.MarcelAdmin.asJson)
    val invitedWithAdmin = invited.asJson.hcursor
      .downField("Invited")
      .downField("roles")
      .set(roles)
      .top
      .getOrElse(fail("no Invited roles field"))
    val removedWithAdmin = removedInvitation.asJson.hcursor
      .downField("Removed")
      .downField("from")
      .downField("Invitation")
      .downField("roles")
      .set(roles)
      .top
      .getOrElse(fail("no Invitation roles field"))
    assert(invitedWithAdmin.as[MembershipStatus].isLeft)
    assert(removedWithAdmin.as[MembershipStatus].isLeft)

  test("an invitation expires seven days after it was issued"):
    assertEquals(
      MembershipStatus.invitationExpiry(Instant.parse("2026-10-01T12:00:00Z")),
      Instant.parse("2026-10-08T12:00:00Z")
    )

  test("an invitation issued at a fractional second expires on a whole second"):
    assertEquals(
      MembershipStatus.invitationExpiry(Instant.parse("2026-10-01T12:00:00.789Z")),
      Instant.parse("2026-10-08T12:00:00Z")
    )
