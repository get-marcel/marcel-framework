package marcel.test

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import io.circe.Encoder
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{EmailOwnershipProofs, InvitationProofKey, NewAccounts}
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.Instant
import scala.concurrent.duration.*

import AppAccessFixtures.*

class AppAccessReplaySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val approvalRequired = EntryPolicy.ApprovalRequired(admissionRoles(member))
  private val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(member))
  private val policy = AccessPolicy(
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
  )
  private val bia = Email.unsafe("bia@example.com")
  private val bob = Email.unsafe("bob@example.com")
  private val cleo = Email.unsafe("cleo@example.com")
  private val dan = Email.unsafe("dan@example.com")

  private def attemptAt(attempt: Int): Instant = appliedAt.plusSeconds(60L * attempt)

  private type Step = TypedDb[Any] ?=> Either[AccessRefusal, AccessChange]

  private def signUp(email: Email, entry: EntryPolicy, at: Instant): Step =
    Admission.enter(
      AppPeople.access(email),
      EntryRequest.SignUp,
      entry,
      registry,
      at
    )

  private def manage(email: Email, operation: PeopleOperation): Step =
    val steward = Users
      .findByEmail(stewardEmail)
      .map(AppPeople.actor(_, policy))
      .getOrElse(throw IllegalStateException("the steward has no User"))
    Admission.manage(AppPeople.access(email), operation, steward, registry, decidedAt)

  private val linkKey = InvitationProofKey
    .derive("app-secret".getBytes(StandardCharsets.UTF_8))
    .getOrElse(throw IllegalStateException("a non-empty secret derives a key"))

  private def acceptEmailedLink(email: Email): Step =
    val person = AppPeople.access(email)
    val membership = person.membership.getOrElse(throw IllegalStateException("not invited"))
    val token = membership.status match
      case MembershipStatus.Invited(_, linkCounter, issuedAt) =>
        EmailOwnershipProofs.issue(membership.id, linkCounter, issuedAt, linkKey)
      case _ => throw IllegalStateException("no current link")
    val verified = EmailOwnershipProofs
      .verify(token, decidedAt, _ => Some(membership), linkKey)
      .fold(error => throw IllegalStateException(s"$error"), identity)
    Admission.enter(
      person,
      EntryRequest.AcceptInvitation(verified.evidence),
      approvalRequired,
      registry,
      decidedAt
    )

  private val history: List[Step] = List(
    signUp(stewardEmail, EntryPolicy.OpenSignUp(admissionRoles(owner)), attemptAt(0)),
    signUp(sam, approvalRequired, attemptAt(1)),
    manage(sam, PeopleOperation.Decline),
    signUp(sam, approvalRequired, attemptAt(2)),
    manage(sam, PeopleOperation.Block),
    manage(sam, PeopleOperation.Unblock),
    signUp(sam, approvalRequired, attemptAt(3)),
    manage(sam, PeopleOperation.Approve),
    manage(sam, PeopleOperation.ChangeRoles(admissionRoles(owner))),
    manage(bia, PeopleOperation.Invite(admissionRoles(member))),
    manage(bia, PeopleOperation.ResendInvitation),
    acceptEmailedLink(bia),
    manage(bob, PeopleOperation.Invite(admissionRoles(owner))),
    manage(bob, PeopleOperation.Remove),
    manage(bob, PeopleOperation.Restore(admissionRoles(member))),
    acceptEmailedLink(bob),
    manage(sam, PeopleOperation.Remove),
    signUp(cleo, approvalRequired, attemptAt(4)),
    Right(
      Admission.reconcileEntryMode(
        AppPeople.access(cleo),
        EntryMode.ApprovalRequired,
        openSignUp,
        decidedAt
      )
    ),
    signUp(dan, approvalRequired, attemptAt(5))
  )

  case class RunStep(index: Int) derives MarcelCodec

  object RunStepSpec extends CommandSpec[Any, Any, RunStep, Unit]:
    override val name = CommandName("__test.AppAccessReplayStep")
    def access: AccessRule[Any, Any, RunStep, Unit] = AccessRule.public[Any, RunStep]
    def validate(args: RunStep, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: RunStep, db: TypedDb[Any]): List[EventDraft] = Nil

  object RunStepHandler
      extends CommandHandler[Any, Any, Any, RunStep, Unit](RunStepSpec),
        SystemHandlerMarker:
    def handle(args: RunStep, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      history(args.index).fold(
        refusal => throw IllegalStateException(s"step ${args.index}: $refusal"),
        change =>
          val needsAccount = change.person.userId.isEmpty && change.resultingStatus.exists {
            case MembershipStatus.Active | MembershipStatus.AwaitingApproval(_) => true
            case _ => false
          }
          if needsAccount then Right(NewAccounts.drafts(change, Some("hash")))
          else
            val access = AppPeople.drafts(change, Set.empty)
            val credential = access.userId
              .filter(UserCredentials.find(_).isEmpty)
              .map(userId => UserCredential.create(NewUserCredential(userId, Some("hash"))).draft)
            Right(access.drafts ++ credential)
      )

  private def runtimeAt(path: Path) =
    Runtime.create(
      RuntimeOptions[Unit, Unit, Unit](
        commandPorts = CommandPortRegistry(()),
        dbPath = path,
        appPublicUrl = AppPublicUrl.forScenarios,
        entities = Nil,
        ports = (),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        scopeRegistry = registry.erased,
        access = DeclaredAccess(policy, builderRoles = Set.empty),
        frameworkEffects = invitationMail(new RecordingProbeSender),
        startJobWorker = false
      )
    )

  private def peopleIn(state: RawDb): List[PersonAccess] =
    AppPeople.everyone(using TypedDb.detached[Any](state))

  private def credentialOwners(state: RawDb): Set[RefTo[User]] =
    TypedDb.detached[Any](state).view[UserCredential].all.map(_.userId).toSet

  private def userIds(state: RawDb): Set[RefTo[User]] =
    TypedDb.detached[Any](state).view[User].all.map(_.id).toSet

  test("replay rebuilds memberships, decided attempts and roles from the log"):
    for
      path <- IO(Files.createTempFile("app-access-replay-", ".db"))
      written <- runtimeAt(path).use(runtime =>
        history.indices.toList.traverse_(index =>
          runtime.invoke(RunStepHandler, RunStep(index), clientReqId = ClientReqId(s"step-$index"))
        ) >> runtime.state.map(state => (peopleIn(state), credentialOwners(state), userIds(state)))
      )
      replayed <- runtimeAt(path).use(_.state.map(peopleIn))
    yield
      val (writtenPeople, owners, users) = written
      assertEquals(replayed, writtenPeople)
      assertEquals(users.size, 6)
      assertEquals(owners, users)
      assertEquals(
        replayed.map(person => (person.email, person.membershipStatus, person.userScopes)),
        List(
          (stewardEmail, Some(MembershipStatus.Active), Set(owner)),
          (bia, Some(MembershipStatus.Active), Set(member)),
          (bob, Some(MembershipStatus.Active), Set(member)),
          (cleo, Some(MembershipStatus.Active), Set(member)),
          (dan, Some(MembershipStatus.AwaitingApproval(attemptAt(5))), Set.empty),
          (sam, Some(MembershipStatus.Removed(RemovedFrom.Active)), Set(owner))
        )
      )
      val byModeChange = Decision(
        DecidedBy.EntryModeChange(EntryMode.ApprovalRequired, EntryMode.OpenSignUp),
        decidedAt
      )
      assertEquals(
        replayed.flatMap(_.applications.map(row => (row.email, row.appliedAt, row.outcome))),
        List(
          (cleo, attemptAt(4), ApplicationOutcome.Approved(byModeChange)),
          (sam, attemptAt(1), ApplicationOutcome.Declined(decision)),
          (sam, attemptAt(2), ApplicationOutcome.Blocked(decision, lifted = Some(decision))),
          (sam, attemptAt(3), ApplicationOutcome.Approved(decision))
        )
      )
