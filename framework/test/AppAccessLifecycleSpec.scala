package marcel.test

import cats.data.NonEmptySet
import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{AuthMiddleware, LoginMethod}
import marcel.effects.{EmailError, PortFailure}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.implicits.*

import scala.concurrent.duration.*

import AppAccessFixtures.*

class AppAccessLifecycleSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 120.seconds

  private val bia = Email.unsafe("bia@example.com")
  private val cleo = Email.unsafe("cleo@example.com")
  private val dan = Email.unsafe("dan@example.com")
  private val peopleUri = uri"/__marcel/auth/api/people"
  private val loginMethods = Set(LoginMethod.EmailPassword, LoginMethod.Google)
  private val firstPassword = "first-password"

  private val stewardAuthority = List(
    PeopleAuthority(
      owner,
      PeopleGrants(
        canInvite = true,
        assignableRoles = admissionRoles(owner, member),
        management = ManagementReach.Everyone
      )
    )
  )

  private def accessWith(entry: EntryPolicy): DeclaredAccess =
    DeclaredAccess(
      AccessPolicy(entry, ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)), stewardAuthority),
      builderRoles = Set.empty
    )

  private val inviteOnly = accessWith(EntryPolicy.InviteOnly)
  private val approvalRequired = accessWith(EntryPolicy.ApprovalRequired(admissionRoles(member)))
  private val openSignUp = accessWith(EntryPolicy.OpenSignUp(admissionRoles(member)))

  private def personUri(email: Email, resource: String): Uri = peopleUri / email.value / resource

  private def asSteward(
      stand: AccessRoutesStand,
      method: Method,
      uri: Uri,
      body: Option[Json] = None
  ): IO[Response[IO]] =
    stand.sessionOf(stewardEmail).flatMap(session => stand.send(method, uri, Some(session), body))

  private def directory(stand: AccessRoutesStand): IO[PeopleDirectory] =
    asSteward(stand, Method.GET, peopleUri).flatMap(_.as[PeopleDirectory])

  private def entryOf(stand: AccessRoutesStand, who: Email): IO[PersonEntry] =
    directory(stand).map(
      _.people.find(_.email == who).getOrElse(fail(s"${who.value} is not listed"))
    )

  private def decide(
      stand: AccessRoutesStand,
      who: Email,
      decision: ApplicationDecision
  ): IO[Status] =
    asSteward(
      stand,
      Method.POST,
      personUri(who, "application-decision"),
      Some(ApplicationDecisionRequest(decision).asJson)
    ).map(_.status)

  private def providerSession(stand: AccessRoutesStand, who: Email): IO[ResponseCookie] =
    stand
      .post(
        uri"/__marcel/auth/oauth/complete",
        Json.obj(
          "assertion" -> AuthTestSupport
            .brokerAssertion("google", s"google-${who.value}", who.value)
            .asJson
        )
      )
      .map(_.cookies.find(_.name == AuthMiddleware.SessionCookieName).getOrElse(fail("no session")))

  private def standingOf(stand: AccessRoutesStand, session: ResponseCookie) =
    stand.get(uri"/__marcel/auth/membership", Some(session)).flatMap(_.as[MembershipStatusResponse])

  private def requestAccess(stand: AccessRoutesStand, session: ResponseCookie) =
    stand.post(uri"/__marcel/auth/request-access", Json.obj(), Some(session))

  private def errorCodeOf(response: Response[IO]): IO[Option[String]] =
    response
      .as[Json]
      .map(_.hcursor.downField("errors").downN(0).downField("code").as[String].toOption)

  private def whoAmI(stand: AccessRoutesStand, session: ResponseCookie): IO[Status] =
    stand.get(uri"/__marcel/auth/me", Some(session)).map(_.status)

  private def acceptLink(stand: AccessRoutesStand, token: String): IO[Response[IO]] =
    stand.post(
      uri"/__marcel/auth/accept-invitation",
      Json.obj("token" -> token.asJson, "newPassword" -> firstPassword.asJson)
    )

  test("an invitation survives a refused email, a resend and restarts, then admits the invitee"):
    val refusedOnce = List(Left(PortFailure.Known(EmailError.Other("validation_error", "refused"))))
    for
      sent <- AccessRoutesStand.resource(inviteOnly, loginMethods, refusedOnce).use { stand =>
        for
          invited <- asSteward(
            stand,
            Method.POST,
            peopleUri,
            Some(InvitePersonRequest(bia, admissionRoles(member)).asJson)
          )
          _ <- stand.deliverMail
          failed <- entryOf(stand, bia)
          resent <- asSteward(stand, Method.POST, personUri(bia, "invitation"))
          _ <- stand.deliverMail
          delivered <- entryOf(stand, bia)
        yield
          assertEquals(invited.status, Status.NoContent)
          assertEquals(failed.standing, AccessStanding.Invited)
          assertEquals(failed.delivery, Some(InvitationDelivery.Failed))
          assertEquals(resent.status, Status.NoContent)
          assertEquals(delivered.delivery, Some(InvitationDelivery.Sent))
          stand
      }
      accepted <- AccessRoutesStand.restarted(sent, inviteOnly, loginMethods).use { stand =>
        for
          response <- acceptLink(stand, stand.mailedToken)
          user <- stand.user(bia)
        yield
          assertEquals(response.status, Status.Ok)
          assertEquals(user.map(_.scopes.values), Some(Set(member)))
          stand
      }
      signedIn <- AccessRoutesStand.restarted(accepted, inviteOnly, loginMethods).use { stand =>
        for
          login <- stand.passwordLogin(bia, firstPassword)
          session = login.cookies
            .find(_.name == AuthMiddleware.SessionCookieName)
            .getOrElse(fail("no session"))
          me <- whoAmI(stand, session)
        yield
          assertEquals(login.status, Status.Ok)
          assertEquals(me, Status.Ok)
          (stand, session)
      }
      (afterSignIn, session) = signedIn
      removed <- AccessRoutesStand.restarted(afterSignIn, inviteOnly, loginMethods).use { stand =>
        for
          usable <- whoAmI(stand, session)
          removal <- asSteward(stand, Method.DELETE, peopleUri / bia.value)
          refused <- whoAmI(stand, session)
          reinvited <- asSteward(
            stand,
            Method.POST,
            peopleUri,
            Some(InvitePersonRequest(bia, AdmissionRoles.none).asJson)
          )
          reinvitedCode <- errorCodeOf(reinvited)
          listed <- entryOf(stand, bia)
        yield
          assertEquals(usable, Status.Ok)
          assertEquals(removal.status, Status.NoContent)
          assertEquals(refused, Status.Unauthorized)
          assertEquals(reinvitedCode, Some("PERSON_REMOVED"))
          assertEquals(listed.standing, AccessStanding.Removed)
          assertEquals(listed.roles.map(_.scope), List(member))
          stand
      }
      _ <- AccessRoutesStand.restarted(removed, inviteOnly, loginMethods).use { stand =>
        for
          stillRefused <- whoAmI(stand, session)
          removedLogin <- stand.passwordLogin(bia, firstPassword)
          removedLoginMe <- whoAmI(
            stand,
            removedLogin.cookies
              .find(_.name == AuthMiddleware.SessionCookieName)
              .getOrElse(fail("no session"))
          )
          restored <- asSteward(
            stand,
            Method.POST,
            personUri(bia, "restoration"),
            Some(RestorePersonRequest(admissionRoles(member)).asJson)
          )
          admittedAgain <- whoAmI(stand, session)
          loginRestored <- stand.passwordLogin(bia, firstPassword)
          listed <- entryOf(stand, bia)
        yield
          assertEquals(stillRefused, Status.Unauthorized)
          assertEquals(removedLogin.status, Status.Ok)
          assertEquals(removedLoginMe, Status.Unauthorized)
          assertEquals(loginRestored.status, Status.Ok)
          assertEquals(restored.status, Status.NoContent)
          assertEquals(admittedAgain, Status.Ok)
          assertEquals(listed.standing, AccessStanding.Active)
          assertEquals(listed.roles.map(_.scope), List(member))
      }
    yield ()

  test("an application waits, is declined, reapplies, is blocked and is finally approved"):
    def reopen(previous: AccessRoutesStand) =
      AccessRoutesStand.restarted(previous, approvalRequired, loginMethods)
    for
      applied <- AccessRoutesStand.resource(approvalRequired, loginMethods).use { stand =>
        for
          session <- providerSession(stand, bia)
          waiting <- standingOf(stand, session)
          waitingMe <- whoAmI(stand, session)
        yield
          assertEquals(waiting, MembershipStatusResponse(AccessStanding.AwaitingApproval, false))
          assertEquals(waitingMe, Status.Unauthorized)
          (stand, session)
      }
      (afterApplying, session) = applied
      declined <- reopen(afterApplying).use { stand =>
        for
          stillWaiting <- standingOf(stand, session)
          decision <- decide(stand, bia, ApplicationDecision.Decline)
        yield
          assertEquals(stillWaiting.standing, AccessStanding.AwaitingApproval)
          assertEquals(decision, Status.NoContent)
          stand
      }
      blocked <- reopen(declined).use { stand =>
        for
          afterDecline <- standingOf(stand, session)
          reapplied <- requestAccess(stand, session)
          decision <- decide(stand, bia, ApplicationDecision.Block)
        yield
          assertEquals(afterDecline, MembershipStatusResponse(AccessStanding.Declined, true))
          assertEquals(reapplied.status, Status.Ok)
          assertEquals(decision, Status.NoContent)
          stand
      }
      unblocked <- reopen(blocked).use { stand =>
        for
          standing <- standingOf(stand, session)
          blockedRequest <- requestAccess(stand, session)
          blockedCode <- errorCodeOf(blockedRequest)
          unblocking <- asSteward(stand, Method.DELETE, personUri(bia, "block"))
          reappliedAfterBlock <- requestAccess(stand, session)
        yield
          assertEquals(standing.standing, AccessStanding.Blocked)
          assertEquals(standing.canRequestAccess, false)
          assertEquals(blockedRequest.status, Status.UnprocessableContent)
          assertEquals(blockedCode, Some("PERSON_BLOCKED"))
          assertEquals(unblocking.status, Status.NoContent)
          assertEquals(reappliedAfterBlock.status, Status.Ok)
          stand
      }
      approved <- reopen(unblocked).use { stand =>
        for
          standing <- standingOf(stand, session)
          decision <- decide(stand, bia, ApplicationDecision.Approve)
        yield
          assertEquals(standing.standing, AccessStanding.AwaitingApproval)
          assertEquals(decision, Status.NoContent)
          stand
      }
      _ <- reopen(approved).use { stand =>
        for
          entry <- entryOf(stand, bia)
          approvedMe <- whoAmI(stand, session)
          user <- stand.user(bia)
        yield
          assertEquals(entry.standing, AccessStanding.Active)
          assertEquals(
            entry.applications.map(_.result),
            List(
              ApplicationResult.Declined,
              ApplicationResult.Blocked,
              ApplicationResult.BlockLifted,
              ApplicationResult.Approved
            )
          )
          assertEquals(approvedMe, Status.Ok)
          assertEquals(user.map(_.scopes.values), Some(Set(member)))
      }
    yield ()

  test("changing the entry mode settles waiting applicants once and keeps Active people"):
    for
      waiting <- AccessRoutesStand.resource(approvalRequired, loginMethods).use { stand =>
        for
          biaSession <- providerSession(stand, bia)
          cleoSession <- providerSession(stand, cleo)
          danSession <- providerSession(stand, dan)
          approved <- decide(stand, bia, ApplicationDecision.Approve)
          cleoStanding <- standingOf(stand, cleoSession)
          danStanding <- standingOf(stand, danSession)
        yield
          assertEquals(approved, Status.NoContent)
          assertEquals(cleoStanding.standing, AccessStanding.AwaitingApproval)
          assertEquals(danStanding.standing, AccessStanding.AwaitingApproval)
          (stand, biaSession, cleoSession, danSession)
      }
      (afterApproval, biaSession, cleoSession, danSession) = waiting
      closed <- AccessRoutesStand.restarted(afterApproval, inviteOnly, loginMethods).use { stand =>
        for
          biaMe <- whoAmI(stand, biaSession)
          cleoStanding <- standingOf(stand, cleoSession)
          danStanding <- standingOf(stand, danSession)
        yield
          assertEquals(biaMe, Status.Ok)
          assertEquals(cleoStanding.standing, AccessStanding.Declined)
          assertEquals(danStanding.standing, AccessStanding.Declined)
          stand
      }
      reopened <- AccessRoutesStand.restarted(closed, inviteOnly, loginMethods).use { stand =>
        for
          head <- stand.eventLogHead
          cleoEntry <- entryOf(stand, cleo)
        yield
          assertEquals(cleoEntry.applications.size, 1)
          (stand, head)
      }
      (afterSecondBoot, headAfterFirstSettling) = reopened
      approvalAgain <- AccessRoutesStand
        .restarted(afterSecondBoot, approvalRequired, loginMethods)
        .use { stand =>
          for
            head <- stand.eventLogHead
            applied <- requestAccess(stand, cleoSession)
            cleoStanding <- standingOf(stand, cleoSession)
          yield
            assertEquals(head, headAfterFirstSettling)
            assertEquals(applied.status, Status.Ok)
            assertEquals(cleoStanding.standing, AccessStanding.AwaitingApproval)
            stand
        }
      admitted <- AccessRoutesStand.restarted(approvalAgain, openSignUp, loginMethods).use {
        stand =>
          for
            cleoMe <- whoAmI(stand, cleoSession)
            danMe <- whoAmI(stand, danSession)
            biaMe <- whoAmI(stand, biaSession)
            cleoUser <- stand.user(cleo)
            headAfterAdmission <- stand.eventLogHead
          yield
            assertEquals(cleoMe, Status.Ok)
            assertEquals(danMe, Status.Unauthorized)
            assertEquals(biaMe, Status.Ok)
            assertEquals(cleoUser.map(_.scopes.values), Some(Set(member)))
            stand -> headAfterAdmission
      }
      (afterAdmission, headAfterAdmission) = admitted
      _ <- AccessRoutesStand.restarted(afterAdmission, openSignUp, loginMethods).use { stand =>
        stand.eventLogHead.map(assertEquals(_, headAfterAdmission))
      }
    yield ()

  test("open sign-up admits a newcomer but never lets a removed person rejoin"):
    AccessRoutesStand.resource(openSignUp, loginMethods).use { stand =>
      def register: IO[Response[IO]] =
        stand.post(
          uri"/__marcel/auth/register",
          Json.obj("email" -> bia.value.asJson, "password" -> firstPassword.asJson)
        )
      for
        joined <- register
        entry <- entryOf(stand, bia)
        removal <- asSteward(stand, Method.DELETE, peopleUri / bia.value)
        rejoined <- register
        rejoinedCode <- errorCodeOf(rejoined)
        afterwards <- entryOf(stand, bia)
      yield
        assertEquals(joined.status, Status.Ok)
        assertEquals(entry.standing, AccessStanding.Active)
        assertEquals(entry.roles.map(_.scope), List(member))
        assertEquals(removal.status, Status.NoContent)
        assertEquals(rejoined.status, Status.UnprocessableContent)
        assertEquals(rejoinedCode, Some("UNIQUENESS_VIOLATION"))
        assertEquals(afterwards.standing, AccessStanding.Removed)
    }
