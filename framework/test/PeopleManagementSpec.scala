package marcel.test

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import marcel.core.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.BootstrapFirstAdminCommand
import munit.CatsEffectSuite

import java.nio.file.Files
import java.time.Instant
import scala.concurrent.duration.*

import AppAccessFixtures.*
import PeopleRuntime.{membershipOf, refusalOf}

class PeopleManagementSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val admin = PermissionScope.MarcelAdmin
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
  private val lia = Email.unsafe("lia@example.com")
  private val bia = Email.unsafe("bia@example.com")
  private val cleo = Email.unsafe("cleo@example.com")
  private val dan = Email.unsafe("dan@example.com")

  private def attemptAt(attempt: Int): Instant = appliedAt.plusSeconds(60L * attempt)
  private val blockedAt = attemptAt(1).plusSeconds(30)
  private val unblockedAt = attemptAt(2).plusSeconds(30)

  private val memberManagers = access.policy.copy(authorities =
    access.policy.authorities :+ PeopleAuthority(
      member,
      PeopleGrants(
        canInvite = false,
        assignableRoles = admissionRoles(member),
        management = ManagementReach.Everyone
      )
    )
  )

  private def withPeople[A](
      entry: EntryPolicy = access.policy.entry,
      policy: AccessPolicy = access.policy
  )(test: PeopleRuntime => IO[A]) =
    PeopleRuntime.fresh(access.copy(policy = policy.copy(entry = entry))).use(test)

  private def seedBuilder(people: PeopleRuntime): IO[Unit] =
    people.seed(stewardEmail, isMember = true, owner) >> people.grant(stewardEmail, admin).void

  private def scopesOf(people: PeopleRuntime, emails: Email*): IO[List[Set[PermissionScope]]] =
    emails.toList.traverse(people.person(_).map(_.userScopes))

  test("bounded managers stay within their budget, which counts marcel:admin"):
    withPeople() { people =>
      for
        _ <- seedBuilder(people)
        _ <- people.seed(lia, isMember = true, lead)
        _ <- people.seed(bia, isMember = true, member)
        _ <- people.manage(lia, bia, PeopleOperation.ChangeRoles(AdmissionRoles.none))
        refusals <- List(
          bia -> PeopleOperation.ChangeRoles(admissionRoles(owner)),
          stewardEmail -> PeopleOperation.Remove,
          stewardEmail -> PeopleOperation.ChangeRoles(admissionRoles(member))
        ).traverse((target, operation) => refusalOf(people.manage(lia, target, operation)))
        _ <- people.manage(
          stewardEmail,
          stewardEmail,
          PeopleOperation.ChangeRoles(admissionRoles(member))
        )
        scopes <- scopesOf(people, bia, lia, stewardEmail)
      yield
        assertEquals(
          refusals,
          List("ROLES_OUTSIDE_AUTHORITY", "PERSON_OUTSIDE_AUTHORITY", "PERSON_OUTSIDE_AUTHORITY")
        )
        assertEquals(scopes, List(Set.empty, Set(lead), Set(admin, member)))
    }

  private def bootstrapBuilder(people: PeopleRuntime): IO[List[Event]] =
    people.invokeAnonymously(
      BootstrapFirstAdminCommand.name,
      BootstrapFirstAdminCommand(
        stewardEmail,
        hashedPassword = None,
        PermissionScopes(Set(admin, owner)),
        claimByScopes = true
      )
    )

  private def hasBootstrapCompleted(people: PeopleRuntime): IO[Boolean] =
    people.runtime.state.map(state =>
      BuilderBootstrap.hasCompleted(using TypedDb.detached[Any](state))
    )

  test("a bootstrap is recorded once and only then has completed"):
    withPeople() { people =>
      for
        before <- hasBootstrapCompleted(people)
        _ <- bootstrapBuilder(people)
        after <- hasBootstrapCompleted(people)
      yield assertEquals((before, after), (false, true))
    }

  test("a revoked builder role is not granted back by a second bootstrap"):
    withPeople() { people =>
      for
        _ <- bootstrapBuilder(people)
        _ <- people.seed(lia, isMember = true, owner)
        _ <- people.manage(lia, stewardEmail, PeopleOperation.ChangeRoles(admissionRoles(member)))
        refusal <- refusalOf(bootstrapBuilder(people))
        steward <- people.person(stewardEmail)
      yield
        assertEquals(refusal, "ALREADY_BOOTSTRAPPED")
        assertEquals(steward.userScopes, Set(admin, member))
    }

  test("a removed builder stays removed after a second bootstrap"):
    withPeople() { people =>
      for
        _ <- bootstrapBuilder(people)
        _ <- people.seed(lia, isMember = true, owner)
        _ <- people.manage(lia, stewardEmail, PeopleOperation.Remove)
        refusal <- refusalOf(bootstrapBuilder(people))
        steward <- people.person(stewardEmail)
      yield
        assertEquals(refusal, "ALREADY_BOOTSTRAPPED")
        assertEquals(
          steward.membershipStatus,
          Some(MembershipStatus.Removed(RemovedFrom.Active))
        )
    }

  test("removal keeps roles and blocks re-entry; restore grants exactly the confirmed roles"):
    withPeople(EntryPolicy.OpenSignUp(admissionRoles(member))) { people =>
      def remove(requestId: String) =
        people.manage(stewardEmail, bia, PeopleOperation.Remove, ClientReqId(requestId))
      for
        _ <- seedBuilder(people)
        _ <- people.seed(cleo, isMember = true, member)
        _ <- people.grant(cleo, admin)
        _ <- people.seed(bia, isMember = true, member)
        _ <- people.manage(stewardEmail, cleo, PeopleOperation.Remove)
        removed <- people.person(cleo)
        reentry <- List(
          refusalOf(people.requestAccess(cleo, decidedAt)),
          refusalOf(
            people.manage(stewardEmail, cleo, PeopleOperation.Invite(admissionRoles(member)))
          )
        ).sequence
        _ <- people.manage(stewardEmail, cleo, PeopleOperation.Restore(admissionRoles(member)))
        restored <- people.person(cleo)
        concurrent <- (remove("remove-1").attempt, remove("remove-2").attempt).parTupled
      yield
        assertEquals(
          (removed.membershipStatus, removed.userScopes),
          (Some(MembershipStatus.Removed(RemovedFrom.Active)), Set(admin, member))
        )
        assertEquals(reentry, List("ACCESS_NOT_AVAILABLE", "PERSON_REMOVED"))
        assertEquals(
          (restored.membershipStatus, restored.userScopes),
          (Some(MembershipStatus.Active), Set(admin, member))
        )
        val outcomes = List(concurrent._1, concurrent._2).map {
          case Right(_) => "removed"
          case Left(rejected: CommandRejectedError) =>
            rejected.errors.map(OperationError.code).mkString(",")
          case Left(other) => fail(s"unexpected failure $other")
        }
        assertEquals(outcomes.sorted, List("PERSON_REMOVED", "removed"))
    }

  test("restore by a partly budgeted manager keeps the roles outside the budget"):
    withPeople(policy = memberManagers) { people =>
      for
        _ <- seedBuilder(people)
        _ <- people.seed(bia, isMember = true, member)
        _ <- people.seed(cleo, isMember = true, owner, member)
        _ <- people.manage(stewardEmail, cleo, PeopleOperation.Remove)
        _ <- people.manage(bia, cleo, PeopleOperation.Restore(admissionRoles(member)))
        restored <- people.person(cleo)
      yield assertEquals(
        (restored.membershipStatus, restored.userScopes),
        (Some(MembershipStatus.Active), Set(owner, member))
      )
    }

  test("removing an invitee voids the link, and restore emails a newer one"):
    withPeople() { people =>
      for
        _ <- seedBuilder(people)
        _ <- people.manage(stewardEmail, dan, PeopleOperation.Invite(admissionRoles(member)))
        invited <- people.person(dan)
        _ <- people.manage(stewardEmail, dan, PeopleOperation.Remove)
        whileRemoved <- refusalOf(people.accept(membershipOf(invited), LinkCounter.first))
        _ <- people.manage(stewardEmail, dan, PeopleOperation.Restore(admissionRoles(lead)))
        reinvited <- people.person(dan)
        oldLink <- refusalOf(people.accept(membershipOf(invited), LinkCounter.first))
        _ <- people.accept(membershipOf(invited), LinkCounter.first.next)
        admitted <- people.person(dan)
        emails <- people.invitationEmails
      yield
        assertEquals(whileRemoved, "INVITATION_LINK_INVALID")
        assertEquals(
          reinvited.membershipStatus,
          Some(MembershipStatus.Invited(admissionRoles(lead), LinkCounter.first.next, decidedAt))
        )
        assertEquals(oldLink, "INVITATION_LINK_STALE")
        assertEquals(
          (admitted.membershipStatus, admitted.userScopes),
          (Some(MembershipStatus.Active), Set(lead))
        )
        assertEquals(
          emails.map(email => (email.to, email.linkCounter)),
          List((dan, LinkCounter.first), (dan, LinkCounter.first.next))
        )
    }

  test("a block holds until people-management authority lifts it, and replay keeps the history"):
    for
      path <- IO(Files.createTempFile("people-management-", ".db"))
      written <- PeopleRuntime.at(path, access).use { people =>
        for
          _ <- seedBuilder(people)
          _ <- people.seed(lia, isMember = true, lead)
          _ <- people.seed(bia, isMember = true, member)
          _ <- people.seed(sam, isMember = false)
          _ <- people.requestAccess(sam, attemptAt(1))
          _ <- people.manage(stewardEmail, sam, PeopleOperation.Block, at = blockedAt)
          whileBlocked <- List(
            refusalOf(people.requestAccess(sam, attemptAt(2))),
            refusalOf(
              people.manage(
                stewardEmail,
                sam,
                PeopleOperation.Invite(AdmissionRoles.none),
                at = attemptAt(2)
              )
            ),
            refusalOf(people.manage(bia, sam, PeopleOperation.Unblock, at = attemptAt(2)))
          ).sequence
          _ <- people.manage(stewardEmail, sam, PeopleOperation.Unblock, at = unblockedAt)
          _ <- people.requestAccess(sam, attemptAt(3))
          everyone <- people.everyone
        yield (whileBlocked, everyone)
      }
      replayed <- PeopleRuntime.at(path, access).use(_.everyone)
    yield
      val (whileBlocked, everyone) = written
      val blockDecision = Decision(DecidedBy.Person(stewardEmail), blockedAt)
      val liftDecision = Decision(DecidedBy.Person(stewardEmail), unblockedAt)
      assertEquals(
        whileBlocked,
        List("ACCESS_NOT_AVAILABLE", "PERSON_BLOCKED", "CANNOT_MANAGE_PEOPLE")
      )
      assertEquals(replayed, everyone)
      val samAfter = replayed.find(_.email == sam).getOrElse(fail("sam is not listed"))
      assertEquals(
        samAfter.membershipStatus,
        Some(MembershipStatus.AwaitingApproval(attemptAt(3)))
      )
      assertEquals(
        samAfter.applications.map(row => (row.appliedAt, row.outcome)),
        List(attemptAt(1) -> ApplicationOutcome.Blocked(blockDecision, lifted = Some(liftDecision)))
      )
