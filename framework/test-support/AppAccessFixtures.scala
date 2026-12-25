package marcel.test

import cats.effect.IO
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{InvitationProofKey, InvitationLinks}
import marcel.effects.*
import marcel.testkit.{TestDb, row}

import java.nio.file.Path
import java.time.Instant

object AppAccessFixtures:

  export app.ScopeFixtures.AppRole

  val registry: ScopeRegistry[AppRole] = summon[ScopeRegistry[AppRole]]
  val owner: PermissionScope = AppRole.Owner.permission
  val lead: PermissionScope = AppRole.Lead.permission
  val member: PermissionScope = AppRole.Member.permission
  val sam: Email = Email.unsafe("sam@example.com")
  val stewardEmail: Email = Email.unsafe("ana@example.com")
  val invitationLinks: InvitationLinks = InvitationLinks(
    InvitationProofKey
      .derive(Array.fill[Byte](32)(9))
      .getOrElse(throw IllegalStateException("key")),
    AppPublicUrl.forScenarios
  )
  val appliedAt: Instant = Instant.parse("2026-10-01T09:00:00Z")
  val decidedAt: Instant = Instant.parse("2026-10-02T09:00:00Z")
  val decision: Decision = Decision(DecidedBy.Person(stewardEmail), decidedAt)

  val openSignUpPolicy: AccessPolicy =
    AccessPolicy(EntryPolicy.OpenSignUp(AdmissionRoles.none), ApprovalAuthority.Undeclared, Nil)
  val openSignUpAccess: DeclaredAccess = DeclaredAccess(openSignUpPolicy, builderRoles = Set.empty)

  def memberEvents(user: User, status: MembershipStatus = MembershipStatus.Active): List[Event] =
    List(
      createdUserEvent(user),
      createdMembershipEvent(user, status)
    )

  def seedMember(
      path: Path,
      user: User,
      status: MembershipStatus = MembershipStatus.Active
  ): IO[Unit] =
    EventStore.open(path).use(_.append(memberEvents(user, status)).void)

  private def createdUserEvent(user: User): Event =
    val definition = MarcelEntity.of[User]
    Event.EntityCreated(
      EventEnvelope(EventId(s"seed-${user.id.value}"), user.createdAt, TxnId("seed")),
      definition.name,
      user.id.toRef,
      encodeAsMap(user)(using definition.encoder),
      Version(1)
    )

  private def createdMembershipEvent(user: User, status: MembershipStatus): Event =
    val membership = membershipFor(user, status)
    val definition = MarcelEntity.of[AppMembership]
    Event.EntityCreated(
      EventEnvelope(EventId(s"seed-${membership.id.value}"), membership.createdAt, TxnId("seed")),
      definition.name,
      membership.id.toRef,
      encodeAsMap(membership)(using definition.encoder),
      Version(1)
    )

  private def membershipFor(user: User, status: MembershipStatus): AppMembership =
    AppMembership(
      RefTo(s"membership-${user.id.value}"),
      user.createdAt,
      user.createdAt,
      None,
      status,
      Some(user.id)
    )

  /** Adds an Active membership for a User already in the fixture. */
  def withActiveMember(db: RawDb, email: Email): RawDb =
    val user = Users
      .findByEmail(email)(using TypedDb.detached[Any](db))
      .getOrElse(throw AssertionError("missing fixture User"))
    val membership = membershipFor(user, MembershipStatus.Active)
    val name = MarcelEntity.of[AppMembership].name
    val rows = TestDb
      .of[EmptyTuple](row(user), row(membership))
      .rawDb(name)
    db.updated(name, db.getOrElse(name, Map.empty) ++ rows)

  def admissionRoles(roles: PermissionScope*): AdmissionRoles =
    AdmissionRoles
      .of(roles.toSet)
      .fold(reserved => throw AssertionError(reserved.toString), identity)

  def membershipRow(status: MembershipStatus): AppMembership =
    val isInvitation = status match
      case _: MembershipStatus.Invited | MembershipStatus.Removed(_: RemovedFrom.Invitation) => true
      case _ => false
    AppMembership(
      RefTo("membership-sam"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      Option.when(isInvitation)(sam),
      status,
      Option.unless(isInvitation)(RefTo[User]("user-sam"))
    )

  def applicationRow(
      id: String,
      outcome: ApplicationOutcome,
      applied: Instant = appliedAt
  ): AccessApplication =
    AccessApplication(
      RefTo(id),
      decidedAt,
      decidedAt,
      sam,
      applied,
      outcome,
      Some(RefTo[User]("user-sam"))
    )

  def personWith(
      status: Option[MembershipStatus] = None,
      applications: List[AccessApplication] = Nil,
      userScopes: Set[PermissionScope] = Set.empty
  ): PersonAccess =
    PersonAccess(
      sam,
      status.map(membershipRow),
      applications,
      userScopes,
      status.map(membershipRow).flatMap(_.userId).orElse(applications.headOption.flatMap(_.userId))
    )

  val blockedApplication: AccessApplication =
    applicationRow("application-1", ApplicationOutcome.Blocked(decision, lifted = None))
  val newcomer: PersonAccess = personWith()
  val waiting: PersonAccess = personWith(Some(MembershipStatus.AwaitingApproval(appliedAt)))
  val declined: PersonAccess =
    personWith(applications = List(applicationRow("a1", ApplicationOutcome.Declined(decision))))
  val blocked: PersonAccess = personWith(applications = List(blockedApplication))
  val active: PersonAccess = personWith(Some(MembershipStatus.Active), userScopes = Set(member))
  val invited: PersonAccess =
    personWith(Some(MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, appliedAt)))
  val removed: PersonAccess =
    personWith(Some(MembershipStatus.Removed(RemovedFrom.Active)), userScopes = Set(owner))

  final class RecordingInvitationMail
      extends CapturedEffectHandler[
        Any,
        ProbePorts,
        MarcelInvitationEmailRequested,
        FrameworkEmailError,
        String
      ]:
    def execute(req: MarcelInvitationEmailRequested, ctx: EffectCtx, ports: ProbePorts)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[FrameworkEmailError], String] =
      ports.probeSender.send_!(s"${req.to.value}#${req.linkCounter.value.value}")
    def onSucceeded(req: MarcelInvitationEmailRequested, ctx: EffectCtx, result: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onSkipped(req: MarcelInvitationEmailRequested, ctx: EffectCtx, reason: String)(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onTerminalFailure(
        req: MarcelInvitationEmailRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[FrameworkEmailError]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: MarcelInvitationEmailRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  def invitationMail(sender: ProbeSender): FrameworkEffects =
    FrameworkEffects.of(List(new RecordingInvitationMail), ProbePorts(sender))
