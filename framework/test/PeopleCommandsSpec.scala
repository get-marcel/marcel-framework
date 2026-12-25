package marcel.test

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import marcel.auth.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{EmailOwnershipProofs, LinkOrCreateOAuthUserCommand}
import munit.CatsEffectSuite

import java.nio.file.Files
import java.time.Instant
import scala.concurrent.duration.*

import AppAccessFixtures.*
import PeopleRuntime.{membershipOf, refusalOf}

class PeopleCommandsSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val approvalRequired = EntryPolicy.ApprovalRequired(admissionRoles(member))
  private val access = DeclaredAccess(
    AccessPolicy(
      approvalRequired,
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
  private val bia = Email.unsafe("bia@example.com")
  private val cleo = Email.unsafe("cleo@example.com")
  private val eve = Email.unsafe("eve@example.com")

  private def attemptAt(attempt: Int): Instant = appliedAt.plusSeconds(60L * attempt)
  private val declinedAt = attemptAt(1).plusSeconds(30)
  private val approvedAt = attemptAt(2).plusSeconds(30)

  private def byStewardOn(at: Instant): Decision = Decision(DecidedBy.Person(stewardEmail), at)

  private def withPeople[A](
      entry: EntryPolicy = approvalRequired,
      secret: Array[Byte] = Array.fill[Byte](32)(7)
  )(test: PeopleRuntime => IO[A]) =
    PeopleRuntime
      .fresh(access.copy(policy = access.policy.copy(entry = entry)), secret)
      .use(test)

  test("an invitation persists with its email, and only its latest link admits"):
    withPeople() { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.manage(stewardEmail, bia, PeopleOperation.Invite(admissionRoles(member)))
        invited <- people.person(bia)
        _ <- people.manage(stewardEmail, bia, PeopleOperation.ResendInvitation)
        emails <- people.invitationEmails
        firstLink <- refusalOf(people.accept(membershipOf(invited), LinkCounter.first))
        _ <- people.accept(membershipOf(invited), LinkCounter.first.next)
        admitted <- people.person(bia)
        secondUse <- refusalOf(people.accept(membershipOf(invited), LinkCounter.first.next))
      yield
        val membership = membershipOf(invited)
        assertEquals(
          invited.membershipStatus,
          Some(MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, decidedAt))
        )
        assertEquals(
          emails,
          List(
            MarcelInvitationEmailRequested(bia, membership, LinkCounter.first, decidedAt),
            MarcelInvitationEmailRequested(bia, membership, LinkCounter.first.next, decidedAt)
          )
        )
        assertEquals(firstLink, "INVITATION_LINK_STALE")
        assertEquals(
          (admitted.membershipStatus, admitted.userScopes),
          (Some(MembershipStatus.Active), Set(member))
        )
        assertEquals(secondUse, "INVITATION_LINK_INVALID")
    }

  test("an invitation refuses every email already in the app and names the operation instead"):
    withPeople() { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seed(sam, isMember = false)
        _ <- people.requestAccess(sam, attemptAt(1))
        _ <- people.manage(stewardEmail, bia, PeopleOperation.Invite(AdmissionRoles.none))
        refusals <- List(stewardEmail, bia, sam).traverse(email =>
          refusalOf(
            people.manage(stewardEmail, email, PeopleOperation.Invite(admissionRoles(member)))
          )
        )
        emails <- people.invitationEmails
      yield
        assertEquals(refusals, List("PERSON_ACTIVE", "PERSON_INVITED", "PERSON_AWAITING_APPROVAL"))
        assertEquals(
          emails.map(email => (email.to, email.linkCounter)),
          List((bia, LinkCounter.first))
        )
    }

  test("a retried invitation is one invitation, and of two concurrent ones only one lands"):
    withPeople() { people =>
      def invite(email: Email, requestId: String) =
        people.manage(
          stewardEmail,
          email,
          PeopleOperation.Invite(admissionRoles(member)),
          ClientReqId(requestId)
        )
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        first <- invite(cleo, "invite-cleo")
        retry <- invite(cleo, "invite-cleo")
        concurrent <- (invite(eve, "eve-1").attempt, invite(eve, "eve-2").attempt).parTupled
        emails <- people.invitationEmails
      yield
        assertEquals(retry.map(_.envelope.id), first.map(_.envelope.id))
        val outcomes = List(concurrent._1, concurrent._2).map {
          case Right(_) => "invited"
          case Left(rejected: CommandRejectedError) =>
            rejected.errors.map(OperationError.code).mkString(",")
          case Left(other) => fail(s"unexpected failure $other")
        }
        assertEquals(outcomes.sorted, List("PERSON_INVITED", "invited"))
        assertEquals(emails.map(_.to).sorted, List(cleo, eve))
    }

  test("a caller cannot set the time an invitation is issued or expires"):
    withPeople() { people =>
      val skewed = Json.obj(
        "email" -> Json.fromString(bia.value),
        "operation" -> Encoder[PeopleOperation].apply(
          PeopleOperation.Invite(admissionRoles(member))
        ),
        "at" -> Json.fromString("2099-01-01T00:00:00Z")
      )
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.clockAt(decidedAt)
        _ <- people.manageWith(stewardEmail, skewed)
        invited <- people.person(bia)
        lateAt = MembershipStatus.invitationExpiry(decidedAt).plusSeconds(1)
        expired <- refusalOf(people.accept(membershipOf(invited), LinkCounter.first, at = lateAt))
      yield
        assertEquals(
          invited.membershipStatus,
          Some(MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, decidedAt))
        )
        assertEquals(expired, "INVITATION_LINK_EXPIRED")
    }

  test("an invitation issued at a fractional second is accepted from its emailed token"):
    val issuedAtFraction = decidedAt.plusMillis(123)
    val expiry = MembershipStatus.invitationExpiry(decidedAt)
    def invite(people: PeopleRuntime, email: Email) =
      people.manage(
        stewardEmail,
        email,
        PeopleOperation.Invite(admissionRoles(member)),
        at = issuedAtFraction
      )
    withPeople() { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- invite(people, bia)
        _ <- invite(people, cleo)
        invited <- people.person(bia)
        _ <- people.acceptEmailedLink(bia, at = expiry.minusSeconds(1))
        atExpiry <- refusalOf(people.acceptEmailedLink(cleo, at = expiry))
        admitted <- people.person(bia)
      yield
        assertEquals(
          invited.membershipStatus,
          Some(
            MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, issuedAtFraction)
          )
        )
        assertEquals(admitted.membershipStatus, Some(MembershipStatus.Active))
        assertEquals(atExpiry, "INVITATION_LINK_EXPIRED")
    }

  test("lifting a block needs people-management authority, not only approval"):
    val approverOnly = access.copy(policy =
      access.policy.copy(authorities =
        access.policy.authorities.map(authority =>
          authority.copy(grants = authority.grants.copy(management = ManagementReach.Nobody))
        )
      )
    )
    def blockSam(people: PeopleRuntime) =
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seed(sam, isMember = false)
        _ <- people.requestAccess(sam, attemptAt(1))
        _ <- people.manage(
          stewardEmail,
          sam,
          PeopleOperation.Block,
          at = attemptAt(1).plusSeconds(5)
        )
      yield ()
    for
      refused <- PeopleRuntime.fresh(approverOnly).use { people =>
        for
          _ <- blockSam(people)
          refusal <- refusalOf(people.manage(stewardEmail, sam, PeopleOperation.Unblock))
          stillBlocked <- people.person(sam)
        yield (refusal, stillBlocked.standing)
      }
      lifted <- PeopleRuntime.fresh(access).use { people =>
        for
          _ <- blockSam(people)
          _ <- people.manage(stewardEmail, sam, PeopleOperation.Unblock)
          person <- people.person(sam)
        yield person.standing
      }
    yield
      assertEquals(refused, ("CANNOT_MANAGE_PEOPLE", AccessStanding.Blocked))
      assertEquals(lifted, AccessStanding.NeverAdmitted)

  test("an applicant is refused in the words of the person acting on themselves"):
    withPeople() { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seed(sam, isMember = false)
        _ <- people.requestAccess(sam, attemptAt(1))
        _ <- people.manage(
          stewardEmail,
          sam,
          PeopleOperation.Block,
          at = attemptAt(2).plusSeconds(5)
        )
        blocked <- refusalOf(people.requestAccess(sam, attemptAt(3)))
      yield assertEquals(
        blocked,
        "ACCESS_NOT_AVAILABLE"
      )
    }

  test("an accepted invitation token is redacted from the persisted command"):
    withPeople() { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.manage(stewardEmail, bia, PeopleOperation.Invite(admissionRoles(member)))
        invited <- people.person(bia)
        events <- people.accept(membershipOf(invited), LinkCounter.first)
      yield
        val token = EmailOwnershipProofs
          .issue(membershipOf(invited), LinkCounter.first, decidedAt, PeopleRuntime.linkKey)
          .value
        val stored = events
          .collectFirst { case invoked: Event.CommandInvoked => invoked.args }
          .getOrElse(fail("no CommandInvoked"))
        val placeholder = stored.get("token").flatMap(_.asString).getOrElse(fail("no token"))
        assert(placeholder.startsWith("<redacted:"), placeholder)
        assert(!stored.values.exists(_.noSpaces.contains(token)))
    }

  test("without a link key no invitation is issued, and other operations still work"):
    withPeople(secret = Array.emptyByteArray) { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seed(sam, isMember = false)
        _ <- people.requestAccess(sam, attemptAt(1))
        invite <- refusalOf(
          people.manage(stewardEmail, bia, PeopleOperation.Invite(admissionRoles(member)))
        )
        _ <- people.manage(stewardEmail, sam, PeopleOperation.Approve)
        emails <- people.invitationEmails
        admitted <- people.person(sam)
      yield
        assertEquals(invite, "INVITATIONS_UNAVAILABLE")
        assertEquals(emails, Nil)
        assertEquals(admitted.membershipStatus, Some(MembershipStatus.Active))
    }

  test("people authority is checked before the target's standing is revealed"):
    withPeople() { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seed(eve, isMember = false, owner)
        _ <- people.seed(bia, isMember = true, member)
        _ <- people.seed(sam, isMember = false)
        _ <- people.requestAccess(sam, attemptAt(1))
        outsider <- List(
          PeopleOperation.Invite(AdmissionRoles.none) -> stewardEmail,
          PeopleOperation.ResendInvitation -> stewardEmail,
          PeopleOperation.Approve -> sam,
          PeopleOperation.Remove -> stewardEmail
        ).traverse((operation, target) => refusalOf(people.manage(eve, target, operation)))
        memberRefusal <- refusalOf(
          people.manage(bia, sam, PeopleOperation.Invite(AdmissionRoles.none))
        )
        listing <- people.directoryFor(eve)
      yield
        assertEquals(
          outsider,
          List(
            "CANNOT_INVITE",
            "CANNOT_INVITE",
            "CANNOT_DECIDE_APPLICATIONS",
            "CANNOT_MANAGE_PEOPLE"
          )
        )
        assertEquals(memberRefusal, "CANNOT_INVITE")
        assertEquals(
          listing,
          Some(Left(AccessRefusal.Unauthorized(AuthorityRefusal.CannotViewPeople)))
        )
    }

  test("decline, reapply and approve keep every attempt, and replay rebuilds them"):
    for
      path <- IO(Files.createTempFile("people-commands-", ".db"))
      written <- PeopleRuntime.at(path, access).use { people =>
        for
          _ <- people.seed(stewardEmail, isMember = true, owner)
          _ <- people.seed(sam, isMember = false)
          _ <- people.requestAccess(sam, attemptAt(1))
          _ <- people.manage(stewardEmail, sam, PeopleOperation.Decline, at = declinedAt)
          _ <- people.requestAccess(sam, attemptAt(2))
          _ <- people.manage(stewardEmail, sam, PeopleOperation.Approve, at = approvedAt)
          again <- refusalOf(people.requestAccess(sam, attemptAt(3)))
          directory <- people.directoryFor(stewardEmail)
        yield (again, directory)
      }
      replayed <- PeopleRuntime.at(path, access).use(_.everyone)
    yield
      val (again, directory) = written
      assertEquals(again, "ALREADY_A_MEMBER")
      assertEquals(directory.map(_.map(_.size)), Some(Right(2)))
      assertEquals(directory.map(_.map(_.map(_.access))), Some(Right(replayed)))
      val samAfter = replayed.find(_.email == sam).getOrElse(fail("sam is not listed"))
      assertEquals(
        (samAfter.membershipStatus, samAfter.userScopes),
        (Some(MembershipStatus.Active), Set(member))
      )
      assertEquals(
        samAfter.applications.map(row => (row.appliedAt, row.outcome)),
        List(
          attemptAt(1) -> ApplicationOutcome.Declined(byStewardOn(declinedAt)),
          attemptAt(2) -> ApplicationOutcome.Approved(byStewardOn(approvedAt))
        )
      )

  private def providerSignIn(people: PeopleRuntime, email: Email, subjectId: String) =
    people.invokeAnonymously(
      LinkOrCreateOAuthUserCommand.name,
      LinkOrCreateOAuthUserCommand(email, "google", subjectId)
    )

  test("a provider sign-in with the invited email accepts the invitation"):
    withPeople(EntryPolicy.InviteOnly) { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.manage(stewardEmail, bia, PeopleOperation.Invite(admissionRoles(member)))
        _ <- providerSignIn(people, bia, "google-bia")
        accepted <- people.person(bia)
        _ <- people.manage(stewardEmail, cleo, PeopleOperation.Invite(admissionRoles(member)))
        mismatch <- refusalOf(providerSignIn(people, eve, "google-eve"))
        stillInvited <- people.person(cleo)
        unknown <- people.person(eve)
      yield
        assertEquals(accepted.membershipStatus, Some(MembershipStatus.Active))
        assertEquals(accepted.userScopes, Set(member))
        assertEquals(mismatch, "REGISTRATION_CLOSED")
        assertEquals(stillInvited.standing, AccessStanding.Invited)
        assertEquals(unknown.membership, None)
    }

  test("a provider sign-in accepts an invitation for a person who already has a User"):
    withPeople(EntryPolicy.InviteOnly) { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seed(bia, isMember = false)
        _ <- people.manage(stewardEmail, bia, PeopleOperation.Invite(admissionRoles(member)))
        _ <- providerSignIn(people, bia, s"google-${bia.value}")
        accepted <- people.person(bia)
      yield
        assertEquals(accepted.membershipStatus, Some(MembershipStatus.Active))
        assertEquals(accepted.userScopes, Set(member))
    }

  private def identitiesOf(people: PeopleRuntime, email: Email): IO[List[ExternalIdentity]] =
    people.runtime.state.map { rawDb =>
      given TypedDb[Any] = TypedDb.detached[Any](rawDb)
      Users.findByEmail(email).toList.flatMap(user => UserCredentials.externalIdentitiesOf(user.id))
    }

  test("a provider account linked to another email accepts no invitation"):
    withPeople(EntryPolicy.InviteOnly) { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seed(bia, isMember = false)
        _ <- people.manage(stewardEmail, cleo, PeopleOperation.Invite(admissionRoles(member)))
        _ <- providerSignIn(people, cleo, s"google-${bia.value}")
        invitee <- people.person(cleo)
        linked <- people.person(bia)
      yield
        assertEquals(invitee.standing, AccessStanding.Invited)
        assertEquals(linked.membership, None)
    }

  test("a provider sign-in of someone already waiting only links the identity"):
    withPeople() { people =>
      for
        _ <- providerSignIn(people, bia, "google-first")
        waiting <- people.person(bia)
        _ <- providerSignIn(people, bia, "google-second")
        stillWaiting <- people.person(bia)
        identities <- identitiesOf(people, bia)
      yield
        assertEquals(waiting.standing, AccessStanding.AwaitingApproval)
        assertEquals(stillWaiting, waiting)
        assertEquals(
          identities,
          List(
            ExternalIdentity("google", "google-first"),
            ExternalIdentity("google", "google-second")
          )
        )
    }

  test("a repeat provider sign-in after acceptance changes nothing"):
    withPeople(EntryPolicy.InviteOnly) { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.manage(stewardEmail, bia, PeopleOperation.Invite(admissionRoles(member)))
        _ <- providerSignIn(people, bia, "google-bia")
        accepted <- people.person(bia)
        _ <- providerSignIn(people, bia, "google-bia")
        again <- people.person(bia)
        identities <- identitiesOf(people, bia)
      yield
        assertEquals(accepted.standing, AccessStanding.Active)
        assertEquals(again, accepted)
        assertEquals(identities, List(ExternalIdentity("google", "google-bia")))
    }

  test("a provider sign-in does not accept the invitation of a disabled User"):
    withPeople(EntryPolicy.InviteOnly) { people =>
      for
        _ <- people.seed(stewardEmail, isMember = true, owner)
        _ <- people.seedDisabled(bia)
        _ <- people.manage(stewardEmail, bia, PeopleOperation.Invite(admissionRoles(member)))
        _ <- providerSignIn(people, bia, s"google-${bia.value}")
        invitee <- people.person(bia)
      yield assertEquals(invitee.standing, AccessStanding.Invited)
    }

  test("an approval-required request is closed to an unproven email"):
    withPeople() { people =>
      for
        _ <- people.seedWithoutProviderIdentity(sam)
        unverified <- refusalOf(people.requestAccess(sam, attemptAt(1)))
        unverifiedPerson <- people.person(sam)
        _ <- people.seed(cleo, isMember = false)
        _ <- people.requestAccess(cleo, attemptAt(1))
        verifiedPerson <- people.person(cleo)
      yield
        assertEquals(unverified, "ENTRY_CLOSED")
        assertEquals(unverifiedPerson.membership, None)
        assertEquals(
          verifiedPerson.membershipStatus,
          Some(MembershipStatus.AwaitingApproval(attemptAt(1)))
        )
    }

  test("a request is refused in an invite-only app and admits directly under open sign-up"):
    for
      closed <- withPeople(EntryPolicy.InviteOnly)(people =>
        people.seed(sam, isMember = false) >> refusalOf(people.requestAccess(sam, attemptAt(1)))
      )
      admitted <- withPeople(EntryPolicy.OpenSignUp(admissionRoles(member)))(people =>
        people.seed(sam, isMember = false) >>
          people.requestAccess(sam, attemptAt(1)) >>
          people.person(sam)
      )
    yield
      assertEquals(closed, "ENTRY_CLOSED")
      assertEquals(
        (admitted.membershipStatus, admitted.userScopes, admitted.applications),
        (Some(MembershipStatus.Active), Set(member), Nil)
      )
