package marcel.test

import cats.effect.{IO, Resource}
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.auth.*
import marcel.core.*
import marcel.policy.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{
  AuthMiddleware,
  EmailOwnershipProofs,
  EmailProofToken,
  InvitationProofKey,
  InvitationAcceptanceRejection,
  InvitationLinkError,
  LoginMethod,
  Password
}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.implicits.*

import scala.concurrent.duration.*

import AppAccessFixtures.*

class InvitationAcceptanceRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val invitee = Email.unsafe("bia@example.com")
  private val firstPassword = "first-password"

  private val access = DeclaredAccess(
    AccessPolicy(
      EntryPolicy.InviteOnly,
      ApprovalAuthority.Undeclared,
      List(
        PeopleAuthority(
          owner,
          PeopleGrants(
            canInvite = true,
            assignableRoles = admissionRoles(owner, member),
            management = ManagementReach.Everyone
          )
        )
      )
    ),
    builderRoles = Set.empty
  )

  private val passwordApp: Resource[IO, AccessRoutesStand] = AccessRoutesStand.resource(access)

  private def accept(
      stand: AccessRoutesStand,
      token: String,
      password: Option[String] = Some(firstPassword)
  ): IO[Response[IO]] =
    stand.post(
      uri"/__marcel/auth/accept-invitation",
      Json.obj("token" -> token.asJson, "newPassword" -> password.asJson)
    )

  private def signIn(stand: AccessRoutesStand, password: String): IO[Response[IO]] =
    stand.post(
      uri"/__marcel/auth/login",
      Json.obj("email" -> invitee.value.asJson, "password" -> password.asJson)
    )

  private def errorCodeOf(response: Response[IO]): IO[Option[String]] =
    response
      .as[Json]
      .map(_.hcursor.downField("errors").downN(0).downField("code").as[String].toOption)

  private def invited(stand: AccessRoutesStand, roles: PermissionScope*): IO[String] =
    stand.manage(invitee, PeopleOperation.Invite(admissionRoles(roles*))) *>
      stand.deliverMail.map(_ => stand.mailedToken)

  test("the emailed link sets a first password, admits the person and signs them in"):
    passwordApp.use { stand =>
      for
        token <- invited(stand, member)
        response <- accept(stand, token)
        accepted <- stand.person(invitee)
        user <- stand.user(invitee)
        login <- signIn(stand, firstPassword)
      yield
        assertEquals(response.status, Status.Ok)
        assert(response.cookies.exists(_.name == AuthMiddleware.SessionCookieName))
        assertEquals(accepted.standing, AccessStanding.Active)
        assertEquals(user.map(_.scopes.values), Some(Set(member)))
        assertEquals(login.status, Status.Ok)
    }

  test("a spent link is refused and neither it nor the password reaches the event log"):
    passwordApp.use { stand =>
      for
        token <- invited(stand, member)
        _ <- accept(stand, token)
        reuse <- accept(stand, token, Some("another-password"))
        reuseCode <- errorCodeOf(reuse)
        log <- stand.rawEventLog
        wrongPassword <- signIn(stand, "another-password")
      yield
        assertEquals(reuse.status, Status.UnprocessableContent)
        assertEquals(reuseCode, Some("INVITATION_LINK_INVALID"))
        assert(!log.contains(token), "raw invitation token reached the log")
        assert(!log.contains(firstPassword), "plaintext password reached the log")
        assertEquals(wrongPassword.status, Status.Unauthorized)
    }

  test("a resent link replaces the earlier one"):
    passwordApp.use { stand =>
      for
        firstToken <- invited(stand, member)
        _ <- stand.manage(invitee, PeopleOperation.ResendInvitation) *> stand.deliverMail
        secondToken = stand.mailedToken
        stale <- accept(stand, firstToken)
        staleCode <- errorCodeOf(stale)
        fresh <- accept(stand, secondToken)
      yield
        assertEquals(staleCode, Some("INVITATION_LINK_STALE"))
        assertEquals(fresh.status, Status.Ok)
    }

  test("a link older than seven days has expired"):
    passwordApp.use { stand =>
      for
        token <- invited(stand, member)
        _ <- IO(stand.clock.moveTo(stand.startedAt.plus(MembershipStatus.InvitationLifetime)))
        response <- accept(stand, token)
        code <- errorCodeOf(response)
        accepted <- stand.person(invitee)
      yield
        assertEquals(code, Some("INVITATION_LINK_EXPIRED"))
        assertEquals(accepted.standing, AccessStanding.Invited)
    }

  test("removing the invitation cancels the link"):
    passwordApp.use { stand =>
      for
        token <- invited(stand, member)
        _ <- stand.manage(invitee, PeopleOperation.Remove)
        response <- accept(stand, token)
        code <- errorCodeOf(response)
        user <- stand.user(invitee)
      yield
        assertEquals(code, Some("INVITATION_LINK_INVALID"))
        assertEquals(user, None)
    }

  test("a short password is refused and leaves the link usable"):
    passwordApp.use { stand =>
      for
        token <- invited(stand, member)
        short <- accept(stand, token, Some("short"))
        missing <- accept(stand, token, None)
        shortBody <- short.as[Json]
        missingBody <- missing.as[Json]
        fine <- accept(stand, token)
      yield
        assertEquals(short.status, Status.UnprocessableContent)
        assertEquals(missing.status, Status.UnprocessableContent)
        assertEquals(shortBody.hcursor.get[String]("error"), Right("PASSWORD_TOO_SHORT"))
        assertEquals(missingBody.hcursor.get[String]("error"), Right("PASSWORD_TOO_SHORT"))
        assertEquals(fine.status, Status.Ok)
    }

  test("a garbled or foreign token is refused before anything is written"):
    passwordApp.use { stand =>
      for
        _ <- invited(stand, member)
        membership <- stand.person(invitee).map(PeopleRuntime.membershipOf)
        foreignKey = InvitationProofKey.derive(Array.fill[Byte](32)(1)).get
        foreign = EmailOwnershipProofs
          .issue(membership, LinkCounter.first, appliedAt, foreignKey)
          .value
        headBefore <- stand.eventLogHead
        garbled <- accept(stand, "not-a-token")
        forged <- accept(stand, foreign)
        garbledCode <- errorCodeOf(garbled)
        forgedCode <- errorCodeOf(forged)
        headAfter <- stand.eventLogHead
      yield
        assertEquals(garbledCode, Some("INVITATION_LINK_INVALID"))
        assertEquals(forgedCode, Some("INVITATION_LINK_INVALID"))
        assertEquals(headAfter, headBefore)
    }

  test("an invitee who already has a User keeps linked identities and gets the new password"):
    val googleIdentity = ExternalIdentity("google", "sub-bia")
    passwordApp.use { stand =>
      for
        _ <- stand.seedUser(invitee, isActive = true)
        existing <- stand.user(invitee)
        _ <- stand.seedCredential(invitee, Password.hashUnsafe("old-password-1"), googleIdentity)
        token <- invited(stand, member)
        response <- accept(stand, token)
        user <- stand.user(invitee)
        credential <- stand.credential(invitee)
        oldLogin <- signIn(stand, "old-password-1")
        newLogin <- signIn(stand, firstPassword)
      yield
        assertEquals(response.status, Status.Ok)
        assertEquals(user.map(_.id), existing.map(_.id))
        assertEquals(credential.map(_.externalIdentities), Some(List(googleIdentity)))
        assertEquals(oldLogin.status, Status.Unauthorized)
        assertEquals(newLogin.status, Status.Ok)
    }

  test("an old-address invitation cannot authorize its User after the address is reused"):
    val changedEmail = Email.unsafe("bia-changed@example.com")
    val originalIdentity = ExternalIdentity("google", "original-bia")
    val successorIdentity = ExternalIdentity("google", "successor-bia")
    passwordApp
      .use { stand =>
        for
          _ <- stand.seedUser(invitee, isActive = true)
          original <- stand.user(invitee).map(_.get)
          _ <- stand.seedCredential(
            invitee,
            Password.hashUnsafe("original-password"),
            originalIdentity
          )
          token <- invited(stand, member)
          membershipBefore <- stand.person(invitee).map(_.membership.get)
          _ <- stand.changeEmail(original.id, changedEmail)
          _ <- stand.seedUser(invitee, isActive = true)
          _ <- stand.seedCredential(
            invitee,
            Password.hashUnsafe("successor-password"),
            successorIdentity
          )
          successor <- stand.user(invitee).map(_.get)
          originalBefore <- stand.credential(changedEmail)
          successorBefore <- stand.credential(invitee)
          headBefore <- stand.eventLogHead
          response <- accept(stand, token)
          staleCode <- errorCodeOf(response)
          headAfter <- stand.eventLogHead
          lockedRejection <- stand.runtime
            .invokeByName(
              AcceptInvitationCommand.name,
              AcceptInvitationCommand(EmailProofToken(token), None).asJson,
              clientReqId = ClientReqId.fresh()
            )
            .attempt
          beforeResend <- stand.person(changedEmail)
          unchangedOriginal <- stand.credential(changedEmail)
          unchangedSuccessor <- stand.credential(invitee)
          _ <- stand.manage(changedEmail, PeopleOperation.ResendInvitation) *> stand.deliverMail
          resentRecipient = stand.sender.sent.last.to
          fresh <- accept(stand, stand.mailedToken)
          originalAccess <- stand.person(changedEmail)
          successorAccess <- stand.person(invitee)
          originalCredential <- stand.credential(changedEmail)
          successorCredential <- stand.credential(invitee)
          originalLogin <- stand.passwordLogin(changedEmail, firstPassword)
          successorLogin <- stand.passwordLogin(invitee, "successor-password")
        yield
          assertEquals(response.status, Status.UnprocessableContent)
          assertEquals(staleCode, Some("INVITATION_LINK_STALE"))
          assertEquals(headAfter, headBefore)
          assertEquals(
            lockedRejection.left.toOption.collect { case rejected: CommandRejectedError =>
              rejected.errors.map(OperationError.code)
            },
            Some(List("INVITATION_LINK_STALE"))
          )
          assertEquals(beforeResend.standing, AccessStanding.Invited)
          assertEquals(unchangedOriginal, originalBefore)
          assertEquals(unchangedSuccessor, successorBefore)
          assertEquals(resentRecipient, changedEmail)
          assertEquals(fresh.status, Status.Ok)
          assertEquals(originalAccess.userId, Some(original.id))
          assertEquals(originalAccess.membership.map(_.id), Some(membershipBefore.id))
          assertEquals(originalAccess.standing, AccessStanding.Active)
          assertEquals(originalAccess.userScopes, Set(member))
          assertEquals(successorAccess.userId, Some(successor.id))
          assertEquals(successorAccess.standing, AccessStanding.NeverAdmitted)
          assertEquals(originalCredential.map(_.externalIdentities), Some(List(originalIdentity)))
          assertEquals(successorCredential.map(_.externalIdentities), Some(List(successorIdentity)))
          assertEquals(originalLogin.status, Status.Ok)
          assertEquals(successorLogin.status, Status.Ok)
          (stand, original.id, membershipBefore.id, successor.id)
      }
      .flatMap { (previous, originalId, membershipId, successorId) =>
        AccessRoutesStand.restarted(previous, access).use { restarted =>
          for
            originalAccess <- restarted.person(changedEmail)
            successorAccess <- restarted.person(invitee)
          yield
            assertEquals(originalAccess.userId, Some(originalId))
            assertEquals(originalAccess.membership.map(_.id), Some(membershipId))
            assertEquals(originalAccess.standing, AccessStanding.Active)
            assertEquals(originalAccess.userScopes, Set(member))
            assertEquals(successorAccess.userId, Some(successorId))
            assertEquals(successorAccess.standing, AccessStanding.NeverAdmitted)
        }
      }

  test("queued invitation delivery skips a stale recipient and resends to the current address"):
    val changedEmail = Email.unsafe("bia-changed@example.com")
    passwordApp.use { stand =>
      for
        _ <- stand.seedUser(invitee, isActive = true)
        original <- stand.user(invitee).map(_.get)
        _ <- stand.manage(invitee, PeopleOperation.Invite(admissionRoles(member)))
        _ <- stand.changeEmail(original.id, changedEmail)
        _ <- stand.seedUser(invitee, isActive = true)
        _ <- stand.deliverMail
        skipped <- IO(stand.sender.sent)
        _ <- stand.manage(changedEmail, PeopleOperation.ResendInvitation) *> stand.deliverMail
        accepted <- accept(stand, stand.mailedToken)
        originalAccess <- stand.person(changedEmail)
        successorAccess <- stand.person(invitee)
      yield
        assertEquals(skipped, Nil)
        assertEquals(stand.sender.sent.map(_.to), List(changedEmail))
        assertEquals(accepted.status, Status.Ok)
        assertEquals(originalAccess.userId, Some(original.id))
        assertEquals(originalAccess.standing, AccessStanding.Active)
        assertEquals(successorAccess.standing, AccessStanding.NeverAdmitted)
    }

  test("a conflicting User email update is refused and the unchanged state restarts"):
    val existingEmail = Email.unsafe("existing@example.com")
    passwordApp
      .use { stand =>
        for
          _ <- stand.seedUser(existingEmail, isActive = true)
          existing <- stand.user(existingEmail).map(_.get)
          _ <- stand.manage(invitee, PeopleOperation.Invite(admissionRoles(member)))
          before <- stand.runtime.state
          refused <- stand.changeEmail(existing.id, invitee).attempt
          after <- stand.runtime.state
          userAfter <- stand.user(existingEmail)
          pending <- stand.person(invitee)
        yield
          assertEquals(
            refused.left.toOption.collect { case rejected: CommandRejectedError =>
              rejected.errors.map(OperationError.code)
            },
            Some(List("INVALID_FORM"))
          )
          assertEquals(after, before)
          assertEquals(userAfter.map(_.id), Some(existing.id))
          assertEquals(pending.userId, None)
          assertEquals(pending.standing, AccessStanding.Invited)
          stand
      }
      .flatMap { previous =>
        AccessRoutesStand.restarted(previous, access).use { restarted =>
          for
            existing <- restarted.user(existingEmail)
            pending <- restarted.person(invitee)
          yield
            assertEquals(existing.map(_.email), Some(existingEmail))
            assertEquals(pending.userId, None)
            assertEquals(pending.standing, AccessStanding.Invited)
        }
      }

  test("a disabled User is refused without a session, a password or any event"):
    passwordApp.use { stand =>
      for
        _ <- stand.seedUser(invitee, isActive = false)
        token <- invited(stand, member)
        headBefore <- stand.eventLogHead
        response <- accept(stand, token)
        headAfter <- stand.eventLogHead
        accepted <- stand.person(invitee)
        credential <- stand.credential(invitee)
      yield
        assertEquals(response.status, Status.Forbidden)
        assertEquals(response.cookies, Nil)
        assertEquals(headAfter, headBefore)
        assertEquals(accepted.standing, AccessStanding.Invited)
        assertEquals(credential.flatMap(_.hashedPassword), None)
    }

  test("the command itself refuses a disabled User and writes no credential"):
    passwordApp.use { stand =>
      for
        _ <- stand.seedUser(invitee, isActive = false)
        token <- invited(stand, member)
        proof = EmailProofToken(token)
        outcome <- stand.runtime
          .invokeByName(
            AcceptInvitationCommand.name,
            Encoder[AcceptInvitationCommand].apply(AcceptInvitationCommand(proof, None)),
            clientReqId = ClientReqId.fresh()
          )
          .attempt
        credential <- stand.credential(invitee)
      yield
        assert(outcome.left.exists(_.isInstanceOf[CommandRejectedError]), outcome.toString)
        assertEquals(credential.flatMap(_.hashedPassword), None)
    }

  test("a password posted to an app without password login is refused and the link stays usable"):
    AccessRoutesStand.resource(access, Set(LoginMethod.Google)).use { stand =>
      for
        token <- invited(stand, member)
        refused <- accept(stand, token, Some(firstPassword))
        refusedBody <- refused.as[Json]
        admitted <- accept(stand, token, None)
      yield
        assertEquals(refused.status, Status.Forbidden)
        assertEquals(refusedBody.hcursor.get[String]("error"), Right("METHOD_NOT_ENABLED"))
        assertEquals(admitted.status, Status.Ok)
    }

  test("a link refusal maps the link error to one operation error"):
    assertEquals(
      InvitationAcceptanceRejection.of(InvitationLinkError.Expired),
      InvitationAcceptanceRejection.Refused(List(InvitationLinkError.Expired.toOperationError))
    )

  test("an app without password login admits through the link and sets no password"):
    AccessRoutesStand.resource(access, Set(LoginMethod.Google)).use { stand =>
      for
        token <- invited(stand, member)
        response <- accept(stand, token, password = None)
        accepted <- stand.person(invitee)
        user <- stand.user(invitee)
      yield
        assertEquals(response.status, Status.Ok)
        assert(response.cookies.isEmpty)
        assertEquals(accepted.standing, AccessStanding.Active)
        assert(user.exists(_.scopes.values == Set(member)))
    }

  test("signing in with the invited email's provider accepts the invitation"):
    AccessRoutesStand.resource(access, Set(LoginMethod.EmailPassword, LoginMethod.Google)).use {
      stand =>
        for
          _ <- invited(stand, member)
          response <- stand.post(
            uri"/__marcel/auth/oauth/complete",
            Json.obj(
              "assertion" -> AuthTestSupport
                .brokerAssertion("google", "google-bia", invitee.value)
                .asJson
            )
          )
          session = response.cookies.find(_.name == AuthMiddleware.SessionCookieName)
          me <- stand.get(uri"/__marcel/auth/me", session)
          accepted <- stand.person(invitee)
        yield
          assertEquals(response.status, Status.Ok)
          assertEquals(me.status, Status.Ok)
          assertEquals(accepted.standing, AccessStanding.Active)
    }
