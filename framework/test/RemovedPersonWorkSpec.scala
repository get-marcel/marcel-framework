package marcel.test

import java.time.Instant

import cats.data.NonEmptySet
import cats.effect.IO
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.RegisterUserHandler
import marcel.effects.*
import marcel.testkit.{TestDb, row}
import munit.CatsEffectSuite

import java.nio.file.Files
import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import AppAccessFixtures.*

final case class MemberPingRequested(note: String) extends EffectRequested[TestRefusal]
    derives MarcelCodec

object MemberPingRequested:
  given EffectRequestedMeta[MemberPingRequested] =
    EffectRequested.captured[MemberPingRequested](EffectDeliveryMode.ProviderIdempotent)

final class RecordingMemberPing(sent: ConcurrentLinkedQueue[String])
    extends CapturedEffectHandler[Any, Any, MemberPingRequested, TestRefusal, Unit]:
  def execute(req: MemberPingRequested, ctx: EffectCtx, ports: Any)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[TestRefusal], Unit] =
    sent.add(req.note): Unit
    Right(())
  def onSucceeded(req: MemberPingRequested, ctx: EffectCtx, result: Unit)(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onSkipped(req: MemberPingRequested, ctx: EffectCtx, reason: String)(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    Nil
  def onTerminalFailure(
      req: MemberPingRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[TestRefusal]
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil
  def onNeedsManualReconciliation(
      req: MemberPingRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using
      db: TypedDb[Any]
  ): List[EventDraft] = Nil

case class MemberPing(note: String) derives MarcelCodec

object MemberPingSpec extends CommandSpec[Any, Any, MemberPing, User]:
  override val name = CommandName("__test.MemberPing")
  def access: AccessRule[Any, Any, MemberPing, User] = AccessRule.authenticated[Any, MemberPing]
  def validate(args: MemberPing, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: MemberPing, db: TypedDb[Any]): List[EventDraft] = Nil

object MemberPingHandler extends CommandHandler[Any, Any, Any, MemberPing, User](MemberPingSpec):
  def handle(args: MemberPing, actor: User, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(List(EffectRequested.toDraft(MemberPingRequested(args.note))))

class RemovedPersonWorkSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val access = DeclaredAccess(
    AccessPolicy(
      EntryPolicy.InviteOnly,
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
  private val dan = Email.unsafe("dan@example.com")

  private def tickUntilIdle(worker: marcel.jobs.JobWorker[?], remainingTicks: Int = 20): IO[Unit] =
    if remainingTicks == 0 then IO.unit
    else
      worker.tick.flatMap {
        case None => IO.unit
        case Some(_) => tickUntilIdle(worker, remainingTicks - 1)
      }

  test("a removed person's work stops while a committed invitation email still goes out"):
    val pings = new ConcurrentLinkedQueue[String]()
    val invitations = new RecordingProbeSender
    for
      path <- IO(Files.createTempFile("removed-person-work-", ".db"))
      clock = MovableClock(appliedAt)
      options = PeopleRuntime
        .options(path, access, clock)
        .copy(
          handlers = List(MemberPingHandler),
          effectHandlers = List(RecordingMemberPing(pings)),
          frameworkEffects = invitationMail(invitations)
        )
      effects <- PeopleRuntime.started(options, clock).use { people =>
        val workers =
          Runtime.handDrivenWorkers(people.runtime, people.options, WallClock.now)
        for
          _ <- people.seed(stewardEmail, isMember = true, owner)
          _ <- people.seed(bia, isMember = true, member)
          _ <- people.seed(Email.unsafe("zed@example.com"), isMember = true, owner)
          _ <- people.invokeAs(bia, MemberPingSpec.name, MemberPing("from bia"))
          _ <- people.manage(stewardEmail, dan, PeopleOperation.Invite(admissionRoles(member)))
          _ <- people.manage(stewardEmail, bia, PeopleOperation.Remove)
          _ <- people.manage(stewardEmail, stewardEmail, PeopleOperation.Remove)
          _ <- tickUntilIdle(workers.effectsOnly)
          db <- people.runtime.currentDb
        yield db.view[TrackedEffect].all
      }
    yield
      assertEquals(invitations.deliveredMessages, List("dan@example.com#1"))
      assertEquals(pings.asScala.toList, Nil)
      val statuses = effects.map(effect => effect.effectType -> effect.status).toMap
      assert(
        statuses.get("MarcelInvitationEmailRequested").exists(_.isInstanceOf[EffectStatus.Sent])
      )
      statuses.get("MemberPingRequested") match
        case Some(EffectStatus.Failed(reason, _, _)) =>
          assert(reason.contains("ASYNC_ACTOR_NOT_ADMITTED"), reason)
        case other => fail(s"expected the ping to fail, got $other")

  test("queued work of anyone who cannot act stops with ASYNC_ACTOR_NOT_ADMITTED"):
    val user = User(
      RefTo("user-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      sam,
      true,
      PermissionScopes(Set(member))
    )
    def validation(person: PersonAccess): Either[String, Unit] =
      val rows = List(row(user)) ++ person.membership.map(row(_)) ++ person.applications.map(row(_))
      Runtime.asyncActorValidation(
        JobPrincipal.Actor(Some(user.id)),
        TestDb.of[EmptyTuple](rows*)
      )
    val results = List(active, waiting, invited, removed, declined, blocked, newcomer)
      .map(person => person.standing -> validation(person).left.map(_.takeWhile(_ != ':')))
    assertEquals(
      results,
      List(
        AccessStanding.Active -> Right(()),
        AccessStanding.AwaitingApproval -> Left("ASYNC_ACTOR_NOT_ADMITTED"),
        AccessStanding.Invited -> Left("ASYNC_ACTOR_NOT_ADMITTED"),
        AccessStanding.Removed -> Left("ASYNC_ACTOR_NOT_ADMITTED"),
        AccessStanding.Declined -> Left("ASYNC_ACTOR_NOT_ADMITTED"),
        AccessStanding.Blocked -> Left("ASYNC_ACTOR_NOT_ADMITTED"),
        AccessStanding.NeverAdmitted -> Left("ASYNC_ACTOR_NOT_ADMITTED")
      )
    )

  test("only a person command's work outlives the person who issued it"):
    val settings = AppAccessSettings(access.policy, registry.erased, linkKey = None)
    val requester = Some(RefTo[User]("user-requester"))
    val invitationWork = JobPrincipal.System(
      AsyncWriteScope(effects = Set("MarcelInvitationEmailRequested"))
    )
    val principals = (PeopleCommands.handlers(settings) ++ List(RegisterUserHandler))
      .map(handler => handler.name.value -> handler.asyncPrincipal(requester))
      .toMap
    assertEquals(principals("MarcelManagePerson"), invitationWork)
    for name <- List("MarcelRequestAccess", "MarcelAcceptInvitation", "RegisterUser") do
      assertEquals(principals(name), JobPrincipal.Actor(requester), name)

  test("FrameworkAsyncWork hands invitation work to the framework for that command only"):
    val requester = Some(RefTo[User]("user-requester"))
    val invitationWork = JobPrincipal.System(
      AsyncWriteScope(effects = Set("MarcelInvitationEmailRequested"))
    )
    assertEquals(
      FrameworkAsyncWork.principalOf(ManagePersonCommand.name, isSystemCommand = true, requester),
      invitationWork
    )
    assertEquals(
      FrameworkAsyncWork.principalOf(ManagePersonCommand.name, isSystemCommand = false, requester),
      JobPrincipal.Actor(requester)
    )
    assertEquals(
      FrameworkAsyncWork.principalOf(CommandName("Other"), isSystemCommand = true, requester),
      JobPrincipal.Actor(requester)
    )
