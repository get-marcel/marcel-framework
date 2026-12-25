package marcel.test

import cats.data.NonEmptySet
import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import marcel.policy.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.LoginMethod
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.implicits.*

import scala.concurrent.duration.*

import AppAccessFixtures.*

class PeopleRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val lia = Email.unsafe("lia@example.com")
  private val rae = Email.unsafe("rae@example.com")
  private val bia = Email.unsafe("bia@example.com")
  private val peopleUri = uri"/__marcel/auth/api/people"

  private val access = DeclaredAccess(
    AccessPolicy(
      EntryPolicy.ApprovalRequired(admissionRoles(member)),
      ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)),
      List(
        PeopleAuthority(
          owner,
          PeopleGrants(
            canInvite = true,
            assignableRoles = admissionRoles(owner, lead, member),
            management = ManagementReach.Everyone
          )
        ),
        PeopleAuthority(
          lead,
          PeopleGrants(
            canInvite = true,
            assignableRoles = admissionRoles(member),
            management = ManagementReach.WithinAssignableRoles
          )
        )
      )
    ),
    builderRoles = Set.empty
  )

  private val app =
    AccessRoutesStand.resource(access, Set(LoginMethod.EmailPassword, LoginMethod.Google))

  private def personUri(email: Email, resource: String): Uri =
    peopleUri / email.value / resource

  private def crew(stand: AccessRoutesStand): IO[Unit] =
    stand.seed(SeedPerson(lia, Set(lead), isMember = true, isActive = true)) *>
      stand.seed(SeedPerson(rae, Set.empty, isMember = true, isActive = true))

  private def directoryOf(stand: AccessRoutesStand, who: Email): IO[PeopleDirectory] =
    for
      session <- stand.sessionOf(who)
      response <- stand.get(peopleUri, Some(session))
      directory <- response.as[PeopleDirectory]
    yield directory

  private def entryOf(directory: PeopleDirectory, who: Email): PersonEntry =
    directory.people
      .find(_.email == who)
      .getOrElse(fail(s"${who.value} is not listed: ${directory.people.map(_.email)}"))

  private def call(
      stand: AccessRoutesStand,
      who: Email,
      method: Method,
      uri: Uri,
      body: Option[Json] = None
  ): IO[Response[IO]] =
    stand.sessionOf(who).flatMap(session => stand.send(method, uri, Some(session), body))

  private def errorCodeOf(response: Response[IO]): IO[Option[String]] =
    response
      .as[Json]
      .map(_.hcursor.downField("errors").downN(0).downField("code").as[String].toOption)

  private def signInWithProvider(stand: AccessRoutesStand): IO[ResponseCookie] =
    stand
      .post(
        uri"/__marcel/auth/oauth/complete",
        Json.obj(
          "assertion" -> AuthTestSupport
            .brokerAssertion("google", "google-bia", bia.value)
            .asJson
        )
      )
      .map(_.cookies.find(_.name == "marcel-jwt").getOrElse(fail("no session")))

  test("the directory lists everyone with standing, roles and the actions on offer"):
    app.use { stand =>
      for
        _ <- crew(stand)
        directory <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(directory.canInvite, true)
        assertEquals(
          directory.assignableRoles,
          List(
            LabeledRole(owner, "Owner"),
            LabeledRole(lead, "Lead"),
            LabeledRole(member, "Member")
          )
        )
        assertEquals(directory.people.map(_.email), List(stewardEmail, lia, rae))
        val liaEntry = entryOf(directory, lia)
        assertEquals(liaEntry.standing, AccessStanding.Active)
        assertEquals(liaEntry.roles, List(LabeledRole(lead, "Lead")))
        assertEquals(liaEntry.actions, List(PersonAction.ChangeRoles, PersonAction.Remove))
        assertEquals(entryOf(directory, rae).roles.map(_.scope), Nil)
    }

  test("the directory labels every role from the app's pt-BR catalog"):
    val catalog =
      """{"locale":"pt-BR","messages":{},"enums":{"AppRole":""" +
        """{"Owner":"Dona","Lead":"Líder","Member":"Membro"}}}"""
    AccessRoutesStand.resource(access, appPtBrCatalog = Some(catalog)).use { stand =>
      for
        _ <- crew(stand)
        directory <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(
          directory.assignableRoles,
          List(
            LabeledRole(owner, "Dona"),
            LabeledRole(lead, "Líder"),
            LabeledRole(member, "Membro")
          )
        )
        assertEquals(entryOf(directory, lia).roles, List(LabeledRole(lead, "Líder")))
    }

  test("an invitation shows pending, then delivered, and a resend mails a new link"):
    app.use { stand =>
      for
        steward <- stand.sessionOf(stewardEmail)
        invited <- stand.send(
          Method.POST,
          peopleUri,
          Some(steward),
          Some(InvitePersonRequest(bia, admissionRoles(member)).asJson)
        )
        pending <- directoryOf(stand, stewardEmail)
        _ <- stand.deliverMail
        delivered <- directoryOf(stand, stewardEmail)
        resent <- stand.send(Method.POST, personUri(bia, "invitation"), Some(steward))
        _ <- stand.deliverMail
        mailCount = stand.sender.sent.size
      yield
        assertEquals(invited.status, Status.NoContent)
        assertEquals(entryOf(pending, bia).standing, AccessStanding.Invited)
        assertEquals(entryOf(pending, bia).roles.map(_.scope), List(member))
        assertEquals(entryOf(pending, bia).delivery, Some(InvitationDelivery.Pending))
        assertEquals(entryOf(delivered, bia).delivery, Some(InvitationDelivery.Sent))
        assertEquals(resent.status, Status.NoContent)
        assertEquals(mailCount, 2)
    }

  test("an invitation to an existing person is refused with the operation to use instead"):
    app.use { stand =>
      for
        _ <- crew(stand)
        invitedActive <- call(
          stand,
          stewardEmail,
          Method.POST,
          peopleUri,
          Some(InvitePersonRequest(lia, AdmissionRoles.none).asJson)
        )
        activeCode <- errorCodeOf(invitedActive)
        _ <- call(stand, stewardEmail, Method.DELETE, peopleUri / lia.value)
        invitedRemoved <- call(
          stand,
          stewardEmail,
          Method.POST,
          peopleUri,
          Some(InvitePersonRequest(lia, AdmissionRoles.none).asJson)
        )
        removedCode <- errorCodeOf(invitedRemoved)
      yield
        assertEquals(invitedActive.status, Status.UnprocessableContent)
        assertEquals(activeCode, Some("PERSON_ACTIVE"))
        assertEquals(removedCode, Some("PERSON_REMOVED"))
    }

  test("a waiting applicant is approved and later removed"):
    app.use { stand =>
      for
        applicantSession <- signInWithProvider(stand)
        waiting <- directoryOf(stand, stewardEmail)
        approved <- call(
          stand,
          stewardEmail,
          Method.POST,
          personUri(bia, "application-decision"),
          Some(ApplicationDecisionRequest(ApplicationDecision.Approve).asJson)
        )
        me <- stand.get(uri"/__marcel/auth/me", Some(applicantSession))
        removed <- call(stand, stewardEmail, Method.DELETE, peopleUri / bia.value)
        afterRemoval <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(entryOf(waiting, bia).standing, AccessStanding.AwaitingApproval)
        assertEquals(
          entryOf(waiting, bia).actions,
          List(PersonAction.Approve, PersonAction.Decline, PersonAction.Block)
        )
        assertEquals(approved.status, Status.NoContent)
        assertEquals(me.status, Status.Ok)
        assertEquals(removed.status, Status.NoContent)
        assertEquals(entryOf(afterRemoval, bia).standing, AccessStanding.Removed)
        assertEquals(entryOf(afterRemoval, bia).actions, List(PersonAction.Restore))
    }

  test("blocking and unblocking go through the application and the block resources"):
    app.use { stand =>
      for
        _ <- signInWithProvider(stand)
        blocked <- call(
          stand,
          stewardEmail,
          Method.POST,
          personUri(bia, "application-decision"),
          Some(ApplicationDecisionRequest(ApplicationDecision.Block).asJson)
        )
        whileBlocked <- directoryOf(stand, stewardEmail)
        unblocked <- call(stand, stewardEmail, Method.DELETE, personUri(bia, "block"))
        afterUnblock <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(blocked.status, Status.NoContent)
        assertEquals(entryOf(whileBlocked, bia).standing, AccessStanding.Blocked)
        assertEquals(entryOf(whileBlocked, bia).actions, List(PersonAction.Unblock))
        assertEquals(unblocked.status, Status.NoContent)
        assertEquals(entryOf(afterUnblock, bia).standing, AccessStanding.NeverAdmitted)
        assertEquals(
          entryOf(afterUnblock, bia).applications.map(_.result),
          List(ApplicationResult.Blocked, ApplicationResult.BlockLifted)
        )
    }

  test("a removed person is listed with the roles they held, for the restore confirmation"):
    app.use { stand =>
      for
        _ <- crew(stand)
        _ <- call(stand, stewardEmail, Method.DELETE, peopleUri / lia.value)
        removed <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(entryOf(removed, lia).standing, AccessStanding.Removed)
        assertEquals(entryOf(removed, lia).roles.map(_.scope), List(lead))
    }

  test("restoration makes the person Active with exactly the confirmed roles"):
    app.use { stand =>
      for
        _ <- crew(stand)
        _ <- call(stand, stewardEmail, Method.DELETE, peopleUri / lia.value)
        restored <- call(
          stand,
          stewardEmail,
          Method.POST,
          personUri(lia, "restoration"),
          Some(RestorePersonRequest(admissionRoles(lead)).asJson)
        )
        after <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(restored.status, Status.NoContent)
        assertEquals(entryOf(after, lia).standing, AccessStanding.Active)
        assertEquals(entryOf(after, lia).roles.map(_.scope), List(lead))
    }

  test("roles change through the roles resource"):
    app.use { stand =>
      for
        _ <- crew(stand)
        changed <- call(
          stand,
          stewardEmail,
          Method.PUT,
          personUri(rae, "roles"),
          Some(ChangeRolesRequest(admissionRoles(member)).asJson)
        )
        after <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(changed.status, Status.NoContent)
        assertEquals(entryOf(after, rae).roles.map(_.scope), List(member))
    }

  test("a lead manages within the lead's authority and no further"):
    app.use { stand =>
      for
        _ <- crew(stand)
        inviteMember <- call(
          stand,
          lia,
          Method.POST,
          peopleUri,
          Some(InvitePersonRequest(bia, admissionRoles(member)).asJson)
        )
        inviteOwner <- call(
          stand,
          lia,
          Method.POST,
          peopleUri,
          Some(InvitePersonRequest(Email.unsafe("cy@example.com"), admissionRoles(owner)).asJson)
        )
        ownerCode <- errorCodeOf(inviteOwner)
        removeSteward <- call(stand, lia, Method.DELETE, peopleUri / stewardEmail.value)
        stewardCode <- errorCodeOf(removeSteward)
        decide <- call(
          stand,
          lia,
          Method.POST,
          personUri(rae, "application-decision"),
          Some(ApplicationDecisionRequest(ApplicationDecision.Approve).asJson)
        )
        decideCode <- errorCodeOf(decide)
        directory <- directoryOf(stand, lia)
      yield
        assertEquals(inviteMember.status, Status.NoContent)
        assertEquals(inviteOwner.status, Status.Forbidden)
        assertEquals(ownerCode, Some("ROLES_OUTSIDE_AUTHORITY"))
        assertEquals(removeSteward.status, Status.Forbidden)
        assertEquals(stewardCode, Some("PERSON_OUTSIDE_AUTHORITY"))
        assertEquals(decide.status, Status.Forbidden)
        assertEquals(decideCode, Some("CANNOT_DECIDE_APPLICATIONS"))
        assertEquals(directory.assignableRoles, List(LabeledRole(member, "Member")))
        assertEquals(entryOf(directory, stewardEmail).actions, Nil)
    }

  test("an Active person without people authority learns nothing about anyone"):
    app.use { stand =>
      for
        _ <- crew(stand)
        listed <- call(stand, rae, Method.GET, peopleUri)
        listedCode <- errorCodeOf(listed)
        headBefore <- stand.eventLogHead
        removeKnown <- call(stand, rae, Method.DELETE, peopleUri / stewardEmail.value)
        removeUnknown <- call(stand, rae, Method.DELETE, peopleUri / "nobody@example.com")
        headAfter <- stand.eventLogHead
        knownBody <- removeKnown.as[Json]
        unknownBody <- removeUnknown.as[Json]
      yield
        assertEquals(headAfter, headBefore)
        assertEquals(listed.status, Status.Forbidden)
        assertEquals(listedCode, Some("CANNOT_VIEW_PEOPLE"))
        assertEquals(removeKnown.status, Status.Forbidden)
        assertEquals(removeUnknown.status, Status.Forbidden)
        assertEquals(knownBody, unknownBody)
    }

  test("callers without an Active session are anonymous"):
    app.use { stand =>
      for
        applicantSession <- signInWithProvider(stand)
        anonymous <- stand.get(peopleUri)
        waiting <- stand.get(peopleUri, Some(applicantSession))
        waitingRemoval <- stand.send(
          Method.DELETE,
          peopleUri / stewardEmail.value,
          Some(applicantSession)
        )
      yield
        assertEquals(anonymous.status, Status.Unauthorized)
        assertEquals(waiting.status, Status.Unauthorized)
        assertEquals(waitingRemoval.status, Status.Unauthorized)
    }

  test("a reserved scope in a request body is a malformed request"):
    app.use { stand =>
      for response <- call(
          stand,
          stewardEmail,
          Method.POST,
          peopleUri,
          Some(
            Json.obj(
              "email" -> bia.value.asJson,
              "roles" -> List(PermissionScope.MarcelAdmin.value).asJson
            )
          )
        )
      yield assertEquals(response.status, Status.BadRequest)
    }

  test("the only manager cannot remove or demote themselves and nothing is recorded"):
    app.use { stand =>
      for
        headBefore <- stand.eventLogHead
        removeSelf <- call(stand, stewardEmail, Method.DELETE, peopleUri / stewardEmail.value)
        removeCode <- errorCodeOf(removeSelf)
        demoteSelf <- call(
          stand,
          stewardEmail,
          Method.PUT,
          personUri(stewardEmail, "roles"),
          Some(ChangeRolesRequest(AdmissionRoles.none).asJson)
        )
        demoteCode <- errorCodeOf(demoteSelf)
        headAfter <- stand.eventLogHead
        directory <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(removeSelf.status, Status.UnprocessableContent)
        assertEquals(removeCode, Some("WOULD_LEAVE_NO_MANAGER"))
        assertEquals(demoteSelf.status, Status.UnprocessableContent)
        assertEquals(demoteCode, Some("WOULD_LEAVE_NO_MANAGER"))
        assertEquals(headAfter, headBefore)
        assertEquals(entryOf(directory, stewardEmail).actions, Nil)
    }

  test("a manager may remove themselves once another manager exists"):
    app.use { stand =>
      for
        _ <- crew(stand)
        removed <- call(stand, stewardEmail, Method.DELETE, peopleUri / stewardEmail.value)
      yield assertEquals(removed.status, Status.NoContent)
    }

  test("a resend past the invitation budget is refused, offered no more and appends nothing"):
    app.use { stand =>
      for
        steward <- stand.sessionOf(stewardEmail)
        _ <- stand.send(
          Method.POST,
          peopleUri,
          Some(steward),
          Some(InvitePersonRequest(bia, admissionRoles(member)).asJson)
        )
        _ <- stand.send(Method.POST, personUri(bia, "invitation"), Some(steward))
        _ <- stand.send(Method.POST, personUri(bia, "invitation"), Some(steward))
        headBefore <- stand.eventLogHead
        refused <- stand.send(Method.POST, personUri(bia, "invitation"), Some(steward))
        refusedCode <- errorCodeOf(refused)
        headAfter <- stand.eventLogHead
        directory <- directoryOf(stand, stewardEmail)
      yield
        assertEquals(refused.status, Status.UnprocessableContent)
        assertEquals(refusedCode, Some("INVITATION_LIMIT_REACHED"))
        assertEquals(headAfter, headBefore)
        assertEquals(entryOf(directory, bia).actions, List(PersonAction.Remove))
    }

  test("an address that is not an email is a bad request, after the caller is known"):
    app.use { stand =>
      for
        anonymous <- stand.send(Method.DELETE, peopleUri / "not-an-email", None)
        signedIn <- call(stand, stewardEmail, Method.DELETE, peopleUri / "not-an-email")
      yield
        assertEquals(anonymous.status, Status.Unauthorized)
        assertEquals(signedIn.status, Status.BadRequest)
    }
