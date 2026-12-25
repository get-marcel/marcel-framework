package marcel.test

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.auth.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{AuthMiddleware, LoginMethod}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.implicits.*

import scala.concurrent.duration.*

import AppAccessFixtures.*

class AccessStatusRoutesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val applicant = Email.unsafe("bia@example.com")

  private val access = DeclaredAccess(
    AccessPolicy(
      EntryPolicy.ApprovalRequired(admissionRoles(member)),
      ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)),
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

  private val approvalApp =
    AccessRoutesStand.resource(access, Set(LoginMethod.EmailPassword, LoginMethod.Google))

  private def signInWithProvider(stand: AccessRoutesStand): IO[ResponseCookie] =
    stand
      .post(
        uri"/__marcel/auth/oauth/complete",
        Json.obj(
          "assertion" -> AuthTestSupport
            .brokerAssertion("google", "google-bia", applicant.value)
            .asJson
        )
      )
      .map(_.cookies.find(_.name == AuthMiddleware.SessionCookieName).getOrElse(fail("no session")))

  private def statusOf(stand: AccessRoutesStand, session: ResponseCookie) =
    stand.get(uri"/__marcel/auth/membership", Some(session)).flatMap(_.as[MembershipStatusResponse])

  private def errorCodeOf(response: Response[IO]): IO[Option[String]] =
    response
      .as[Json]
      .map(_.hcursor.downField("errors").downN(0).downField("code").as[String].toOption)

  test("a verified applicant waits, is declined, applies again and is approved"):
    approvalApp.use { stand =>
      for
        session <- signInWithProvider(stand)
        waiting <- statusOf(stand, session)
        waitingMe <- stand.get(uri"/__marcel/auth/me", Some(session))
        _ <- stand.manage(applicant, PeopleOperation.Decline)
        declined <- statusOf(stand, session)
        reapplied <- stand
          .post(uri"/__marcel/auth/request-access", Json.obj(), Some(session))
          .flatMap(_.as[MembershipStatusResponse])
        headBefore <- stand.eventLogHead
        duplicate <- stand.post(uri"/__marcel/auth/request-access", Json.obj(), Some(session))
        duplicateCode <- errorCodeOf(duplicate)
        headAfter <- stand.eventLogHead
        _ <- stand.manage(applicant, PeopleOperation.Approve)
        approved <- statusOf(stand, session)
        approvedMe <- stand.get(uri"/__marcel/auth/me", Some(session))
      yield
        assertEquals(waiting, MembershipStatusResponse(AccessStanding.AwaitingApproval, false))
        assertEquals(waitingMe.status, Status.Unauthorized)
        assertEquals(declined, MembershipStatusResponse(AccessStanding.Declined, true))
        assertEquals(reapplied, MembershipStatusResponse(AccessStanding.AwaitingApproval, false))
        assertEquals(duplicate.status, Status.UnprocessableContent)
        assertEquals(duplicateCode, Some("PERSON_AWAITING_APPROVAL"))
        assertEquals(headAfter, headBefore)
        assertEquals(approved, MembershipStatusResponse(AccessStanding.Active, false))
        assertEquals(approvedMe.status, Status.Ok)
    }

  test("a blocked or removed person sees no way back in"):
    approvalApp.use { stand =>
      for
        session <- signInWithProvider(stand)
        _ <- stand.manage(applicant, PeopleOperation.Block)
        blocked <- statusOf(stand, session)
        blockedRequest <- stand.post(uri"/__marcel/auth/request-access", Json.obj(), Some(session))
        blockedCode <- errorCodeOf(blockedRequest)
        _ <- stand.manage(applicant, PeopleOperation.Unblock)
        _ <- stand.post(uri"/__marcel/auth/request-access", Json.obj(), Some(session))
        _ <- stand.manage(applicant, PeopleOperation.Approve)
        _ <- stand.manage(applicant, PeopleOperation.Remove)
        removed <- statusOf(stand, session)
      yield
        assertEquals(blocked, MembershipStatusResponse(AccessStanding.Blocked, false))
        assertEquals(blockedCode, Some("PERSON_BLOCKED"))
        assertEquals(removed, MembershipStatusResponse(AccessStanding.Removed, false))
    }

  private def rejectionCount(stand: AccessRoutesStand): IO[Int] =
    stand.rawEventLog.map(_.split("CommandRejected", -1).length - 1)

  private def requestAccessCommand(stand: AccessRoutesStand, user: User): IO[List[Event]] =
    stand.runtime.invokeByName(
      RequestAccessCommand.name,
      Encoder[RequestAccessCommand].apply(RequestAccessCommand()),
      actor = Some(user.id),
      clientReqId = ClientReqId.fresh()
    )

  test("a request that lost the race to an identical one converges without a rejection"):
    approvalApp.use { stand =>
      for
        session <- signInWithProvider(stand)
        _ <- stand.manage(applicant, PeopleOperation.Decline)
        user <- stand.user(applicant).map(_.getOrElse(fail("no User")))
        rejectionsBefore <- rejectionCount(stand)
        _ <- requestAccessCommand(stand, user)
        second <- requestAccessCommand(stand, user).attempt
        rejectionsAfter <- rejectionCount(stand)
        status <- statusOf(stand, session)
      yield
        assert(second.isRight, second.toString)
        assertEquals(rejectionsAfter, rejectionsBefore)
        assertEquals(status, MembershipStatusResponse(AccessStanding.AwaitingApproval, false))
    }

  test("two simultaneous requests from a declined person leave no rejection behind"):
    approvalApp.use { stand =>
      for
        session <- signInWithProvider(stand)
        _ <- stand.manage(applicant, PeopleOperation.Decline)
        rejectionsBefore <- rejectionCount(stand)
        responses <- List
          .fill(2)(stand.post(uri"/__marcel/auth/request-access", Json.obj(), Some(session)))
          .parSequence
        rejectionsAfter <- rejectionCount(stand)
        status <- statusOf(stand, session)
      yield
        assert(responses.exists(_.status == Status.Ok), responses.map(_.status).toString)
        assertEquals(rejectionsAfter, rejectionsBefore)
        assertEquals(status, MembershipStatusResponse(AccessStanding.AwaitingApproval, false))
    }

  test("only a linked provider identity makes an entry request verified"):
    approvalApp.use { stand =>
      val passwordPerson = Email.unsafe("pat@example.com")
      def requestOf(email: Email): IO[EntryRequest] =
        stand.runtime.state.map { rawDb =>
          given TypedDb[Any] = TypedDb.detached[Any](rawDb)
          AppPeople.entryRequestOf(Users.findByEmail(email).getOrElse(fail("no User")))
        }
      for
        _ <- signInWithProvider(stand)
        _ <- stand.seedUser(passwordPerson, isActive = true)
        verified <- requestOf(applicant)
        unverified <- requestOf(passwordPerson)
      yield
        assertEquals(verified, EntryRequest.SignUp)
        assertEquals(unverified, EntryRequest.UnprovenSignUp)
    }

  test("a provider account whose email changed signs in as its User and creates no one"):
    approvalApp.use { stand =>
      val changedEmail = Email.unsafe("bia.new@example.com")
      for
        _ <- signInWithProvider(stand)
        relinked <- stand.post(
          uri"/__marcel/auth/oauth/complete",
          Json.obj(
            "assertion" -> AuthTestSupport
              .brokerAssertion("google", "google-bia", changedEmail.value)
              .asJson
          )
        )
        created <- stand.user(changedEmail)
        credential <- stand.credential(applicant)
      yield
        assertEquals(relinked.status, Status.Ok)
        assertEquals(created, None)
        assertEquals(
          credential.map(_.externalIdentities),
          Some(List(ExternalIdentity("google", "google-bia")))
        )
    }

  test("the status routes refuse a caller with no session"):
    approvalApp.use { stand =>
      for
        status <- stand.get(uri"/__marcel/auth/membership")
        request <- stand.post(uri"/__marcel/auth/request-access", Json.obj())
      yield
        assertEquals(status.status, Status.Unauthorized)
        assertEquals(request.status, Status.Unauthorized)
    }
