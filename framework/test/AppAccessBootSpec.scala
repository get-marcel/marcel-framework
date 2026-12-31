package marcel.test

import cats.data.NonEmptySet
import cats.effect.testkit.TestControl
import cats.effect.{IO, Ref, Resource}
import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.*
import marcel.values.*
import marcel.appaccess.*
import marcel.effects.MovableClock
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.concurrent.duration.*

import AppAccessFixtures.*
import PeopleRuntime.refusalOf

class AppAccessBootSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val approvalRequired = EntryPolicy.ApprovalRequired(admissionRoles(member))
  private val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(member))
  private val policy = AccessPolicy(
    approvalRequired,
    ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)),
    authorities = Nil
  )
  private val access = DeclaredAccess(policy, builderRoles = Set.empty)
  private val cleo = Email.unsafe("cleo@example.com")
  private val dan = Email.unsafe("dan@example.com")

  private def attemptAt(attempt: Int): Instant = appliedAt.plusSeconds(60L * attempt)

  private def boot[A](path: Path, entry: EntryPolicy, startingAt: Instant = appliedAt)(
      test: PeopleRuntime => IO[A]
  ): IO[A] =
    PeopleRuntime
      .at(path, access.copy(policy = policy.copy(entry = entry)), startingAt = startingAt)
      .use(test)

  private def tempLog: IO[Path] = IO(Files.createTempFile("app-access-boot-", ".db"))

  test("restarting a log of users without memberships leaves them unadmitted"):
    for
      path <- tempLog
      eventsBeforeRestart <- boot(path, EntryPolicy.InviteOnly)(people =>
        people.seed(stewardEmail, isMember = false, owner) >>
          people.seedDisabled(dan, member) >> people.eventCount
      )
      result <- boot(path, EntryPolicy.InviteOnly)(people =>
        people.everyone.flatMap(everyone => people.eventCount.map((everyone, _)))
      )
    yield
      val (everyone, eventsAfterRestart) = result
      assertEquals(
        everyone.map(person => (person.email, person.standing, person.userScopes)),
        List(
          (stewardEmail, AccessStanding.NeverAdmitted, Set(owner)),
          (dan, AccessStanding.NeverAdmitted, Set(member))
        )
      )
      assertEquals(eventsAfterRestart, eventsBeforeRestart)

  test("a change to open sign-up admits each waiting applicant once, across restarts"):
    for
      path <- tempLog
      _ <- boot(path, approvalRequired)(people =>
        for
          _ <- people.seed(stewardEmail, isMember = true, owner)
          _ <- people.seed(sam, isMember = false)
          _ <- people.seed(cleo, isMember = false)
          _ <- people.requestAccess(sam, attemptAt(1))
          _ <- people.requestAccess(cleo, attemptAt(2))
        yield ()
      )
      stillWaiting <- boot(path, approvalRequired)(_.person(sam))
      afterChange <- boot(path, openSignUp, decidedAt)(people =>
        people.everyone.flatMap(everyone => people.eventCount.map((everyone, _)))
      )
      afterRestart <- boot(path, openSignUp, decidedAt)(people =>
        people.everyone.flatMap(everyone => people.eventCount.map((everyone, _)))
      )
    yield
      val (admitted, eventsAfterChange) = afterChange
      val (restarted, eventsAfterRestart) = afterRestart
      val byModeChange = Decision(
        DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.OpenSignUp),
        decidedAt
      )
      assertEquals(
        stillWaiting.membershipStatus,
        Some(MembershipStatus.AwaitingApproval(attemptAt(1)))
      )
      assertEquals(
        admitted
          .filter(_.email != stewardEmail)
          .map(person =>
            (
              person.email,
              person.membershipStatus,
              person.userScopes,
              person.applications.map(row => (row.appliedAt, row.outcome))
            )
          ),
        List(
          (
            cleo,
            Some(MembershipStatus.Active),
            Set(member),
            List(attemptAt(2) -> ApplicationOutcome.Approved(byModeChange))
          ),
          (
            sam,
            Some(MembershipStatus.Active),
            Set(member),
            List(attemptAt(1) -> ApplicationOutcome.Approved(byModeChange))
          )
        )
      )
      assertEquals(restarted, admitted)
      assertEquals(eventsAfterRestart, eventsAfterChange)

  private val s3AppId = "33333333-3333-3333-3333-333333333333"

  private def onS3(
      s3log: S3EventLog,
      entry: EntryPolicy,
      promotion: Promotion,
      at: Instant
  ): Resource[IO, PeopleRuntime] =
    for
      path <- Resource.eval(tempLog)
      clock = MovableClock(at)
      options = PeopleRuntime
        .options(path, access.copy(policy = policy.copy(entry = entry)), clock)
        .copy(
          s3EventLog = Some(s3log),
          appId = Some(s3AppId),
          // A failed segment PUT must stop the commit and not the HEAD claim.
          s3LeaseConfig = Some(S3EventLogConfig(headCapacity = NoHeadCapacity))
        )
      people <- PeopleRuntime.started(options, clock, promotion)
    yield people

  private def seedApplicantOnS3(s3log: S3EventLog): IO[List[Event]] =
    onS3(s3log, approvalRequired, Promotion.AtBoot, appliedAt).use(people =>
      people.seed(stewardEmail, isMember = true, owner) >>
        people.seed(sam, isMember = false) >>
        people.requestAccess(sam, attemptAt(1))
    ) >> s3log.readContiguousTail(s3AppId)

  private def segmentPutsRefused(inner: S3Ops): S3EventLog =
    val refused = S3Failure.Rejected(403, "AccessDenied")
    FaultyS3Ops.over(inner)(call =>
      IO.pure(call match
        case FaultyS3Ops.Call.Put(_) if call.isSegment => FaultyS3Ops.Fault.Fail(refused)
        case _ => FaultyS3Ops.Fault.Pass)
    )

  test("a supervised boot reconciles access only once promoted"):
    val appId = s3AppId
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      seeded <- seedApplicantOnS3(s3log)
      promotion <- onS3(s3log, openSignUp, Promotion.OnRequest, decidedAt).use(candidate =>
        for
          samBeforePromote <- candidate.person(sam)
          canonicalBeforePromote <- s3log.readContiguousTail(appId)
          promoted <- candidate.runtime.promote
          samAfterPromote <- candidate.person(sam)
        yield (samBeforePromote, canonicalBeforePromote, promoted, samAfterPromote)
      )
      (samBeforePromote, canonicalBeforePromote, promoted, samAfterPromote) = promotion
      canonical <- s3log.readContiguousTail(appId)
      samAfterRestart <- onS3(s3log, openSignUp, Promotion.AtBoot, decidedAt).use(_.person(sam))
      canonicalAfterRestart <- s3log.readContiguousTail(appId)
    yield
      assertEquals(
        samBeforePromote.membershipStatus,
        Some(MembershipStatus.AwaitingApproval(attemptAt(1)))
      )
      assertEquals(canonicalBeforePromote, seeded)
      assertEquals(promoted, Right(()))
      assertEquals(samAfterPromote.membershipStatus, Some(MembershipStatus.Active))
      assert(canonical.size > seeded.size, "promotion shipped no reconciliation events")
      assertEquals(samAfterRestart.membershipStatus, Some(MembershipStatus.Active))
      assertEquals(canonicalAfterRestart, canonical)

  test("a failed access reconciliation fails every promotion and refuses writes"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      seeded <- seedApplicantOnS3(s3log)
      outcome <- onS3(
        segmentPutsRefused(s3),
        openSignUp,
        Promotion.OnRequest,
        decidedAt
      )
        .use(candidate =>
          for
            first <- candidate.runtime.promote
            second <- candidate.runtime.promote
            write <- candidate.seed(cleo, isMember = false).attempt
          yield (first, second, write)
        )
      (first, second, write) = outcome
      canonical <- s3log.readContiguousTail(s3AppId)
    yield
      first match
        case Left(PromotionFailure.WriterFailed(_)) => ()
        case other => fail(s"expected the writer to fail, got $other")
      second match
        case Left(PromotionFailure.WriterFailed(_: Runtime.WritePoisonedException)) => ()
        case other => fail(s"expected a repeated promote to report the failure, got $other")
      write match
        case Left(_: Runtime.WritePoisonedException) => ()
        case other => fail(s"expected the write to be refused, got $other")
      assertEquals(canonical, seeded)

  test("an access reconciliation that cannot reach S3 fails promotion inside the short budget"):
    TestControl.executeEmbed(
      for
        (s3log, s3) <- InMemoryS3Ops.fresh
        seeded <- seedApplicantOnS3(s3log)
        isDown <- Ref.of[IO, Boolean](true)
        unreachable = FaultyS3Ops.over(s3)(call =>
          isDown.get.map(isStillDown =>
            call match
              case FaultyS3Ops.Call.Put(_) if isStillDown && call.isSegment =>
                FaultyS3Ops.Fault.Fail(FaultyS3Ops.down)
              case _ => FaultyS3Ops.Fault.Pass
          )
        )
        outcome <- onS3(unreachable, openSignUp, Promotion.OnRequest, decidedAt).use(candidate =>
          for
            startedAt <- IO.monotonic
            promoted <- candidate.runtime.promote
            elapsed <- IO.monotonic.map(_ - startedAt)
            _ <- isDown.set(false)
            _ <- IO.sleep(10.minutes)
          yield (promoted.left.map(_.toString), elapsed)
        )
        canonical <- s3log.readContiguousTail(s3AppId)
      yield
        val (promoted, elapsed) = outcome
        assertEquals(
          promoted,
          Left(
            "the boot state is canonical, but the writer failed: " +
              s"[ship] $s3AppId seq 9..12 did not commit: S3 still failed when the 15 seconds retry budget ran out: " +
              "S3 call inconclusive: S3 is down"
          )
        )
        assertEquals(elapsed, 10.seconds)
        assertEquals(canonical, seeded)
    )

  test("a change to invite-only declines each waiting applicant once"):
    for
      path <- tempLog
      _ <- boot(path, approvalRequired)(people =>
        people.seed(stewardEmail, isMember = true, owner) >>
          people.seed(dan, isMember = false) >>
          people.requestAccess(dan, attemptAt(1))
      )
      afterChange <- boot(path, EntryPolicy.InviteOnly, decidedAt)(people =>
        for
          danAfter <- people.person(dan)
          again <- refusalOf(people.requestAccess(dan, decidedAt))
          events <- people.eventCount
        yield (danAfter, again, events)
      )
      eventsAfterRestart <- boot(path, EntryPolicy.InviteOnly, decidedAt)(_.eventCount)
    yield
      val (danAfter, again, eventsAfterChange) = afterChange
      assertEquals(danAfter.membership, None)
      assertEquals(
        danAfter.applications.map(_.outcome).collect { case ApplicationOutcome.Declined(decision) =>
          decision.by
        },
        List(DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.InviteOnly))
      )
      assertEquals(again, "ENTRY_CLOSED")
      assertEquals(eventsAfterRestart, eventsAfterChange)

  test("restoring a persisted Removed membership for a disabled User gives back a working account"):
    val managing = access.copy(policy =
      policy.copy(
        entry = EntryPolicy.InviteOnly,
        authorities = List(
          PeopleAuthority(
            owner,
            PeopleGrants(
              canInvite = false,
              assignableRoles = admissionRoles(owner, member),
              management = ManagementReach.Everyone
            )
          )
        )
      )
    )
    for
      path <- tempLog
      disabled = User(
        RefTo("legacy-disabled-user"),
        appliedAt,
        appliedAt,
        dan,
        isActive = false,
        PermissionScopes(Set(member, owner))
      )
      _ <- seedMember(path, disabled, MembershipStatus.Removed(RemovedFrom.Active))
      _ <- PeopleRuntime.at(path, managing).use(_.seed(stewardEmail, isMember = true, owner))
      outcome <- PeopleRuntime
        .at(path, managing)
        .use(people =>
          for
            removed <- people.person(dan)
            _ <- people.manage(
              stewardEmail,
              dan,
              PeopleOperation.Restore(admissionRoles(owner, member))
            )
            restored <- people.person(dan)
            state <- people.runtime.state
          yield
            given TypedDb[Any] = TypedDb.detached[Any](state)
            val user = Users.findByEmail(dan).getOrElse(fail("dan has no User"))
            (
              removed.standing,
              restored.standing,
              user.isActive,
              Runtime
                .asyncActorValidation(JobPrincipal.Actor(Some(user.id)), TypedDb.detached(state))
            )
        )
    yield assertEquals(
      outcome,
      (AccessStanding.Removed, AccessStanding.Active, true, Right(()))
    )
