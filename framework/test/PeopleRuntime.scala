package marcel.test

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.auth.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{
  AuthConfig,
  EmailOwnershipProofs,
  EmailProofToken,
  InvitationLinks,
  InvitationProofKey
}
import marcel.effects.{
  Clock,
  CommandPortRegistry,
  EmailSender,
  FrameworkEffectPorts,
  FrameworkEffects,
  MovableClock
}

import java.nio.file.{Files, Path}
import java.time.Instant

import AppAccessFixtures.*

case class SeedPerson(
    email: Email,
    roles: Set[PermissionScope],
    isMember: Boolean,
    isActive: Boolean,
    hasProviderIdentity: Boolean = true
) derives MarcelCodec

object SeedPersonSpec extends CommandSpec[Any, Any, SeedPerson, Unit]:
  override val name = CommandName("__test.SeedPerson")
  def access: AccessRule[Any, Any, SeedPerson, Unit] = AccessRule.public[Any, SeedPerson]
  def validate(args: SeedPerson, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: SeedPerson, db: TypedDb[Any]): List[EventDraft] = Nil

object SeedPersonHandler
    extends CommandHandler[Any, Any, Any, SeedPerson, Unit](SeedPersonSpec),
      SystemHandlerMarker:
  def handle(args: SeedPerson, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    if args.isMember then
      val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(args.roles.toSeq*))
      AppPeople.draftsOf(
        Admission.enter(
          AppPeople.access(args.email),
          EntryRequest.SignUp,
          openSignUp,
          registry,
          appliedAt
        )
      )
    else
      val user = User.create(NewUser(args.email, args.isActive, PermissionScopes(args.roles)))
      val identities =
        if args.hasProviderIdentity then
          List(ExternalIdentity("google", s"google-${args.email.value}"))
        else Nil
      Right(
        List(
          user.draft,
          UserCredential.create(NewUserCredential(user.entity.id, None, identities)).draft
        )
      )

case class GrantScopes(email: Email, scopes: Set[PermissionScope]) derives MarcelCodec

object GrantScopesSpec extends CommandSpec[Any, Any, GrantScopes, Unit]:
  override val name = CommandName("__test.GrantScopes")
  def access: AccessRule[Any, Any, GrantScopes, Unit] = AccessRule.public[Any, GrantScopes]
  def validate(args: GrantScopes, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
  def optimisticHint(args: GrantScopes, db: TypedDb[Any]): List[EventDraft] = Nil

object GrantScopesHandler
    extends CommandHandler[Any, Any, Any, GrantScopes, Unit](GrantScopesSpec),
      SystemHandlerMarker:
  def handle(args: GrantScopes, proof: Unit, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(
      Users
        .findByEmail(args.email)
        .toList
        .map(user => EventDraft.ScopesGranted(user.id, args.scopes, ScopeGrantProof()))
    )

final class PeopleRuntime(
    val runtime: Runtime[IO, Unit, ClockPorts, Unit],
    val options: RuntimeOptions[Unit, ClockPorts, Unit],
    clock: MovableClock
):
  private val policy = options.access.policy

  def clockAt(instant: Instant): IO[Unit] = IO(clock.moveTo(instant)).void

  def invokeAs[A: Encoder](actor: Email, name: CommandName, args: A): IO[List[Event]] =
    invoke(name, args, Some(actor))

  def invokeAnonymously[A: Encoder](name: CommandName, args: A): IO[List[Event]] =
    invoke(name, args, actor = None)

  def eventCount: IO[Int] = EventStore.readAll(options.dbPath).map(_.size)

  def seed(email: Email, isMember: Boolean, roles: PermissionScope*): IO[List[Event]] =
    runtime.invoke(
      SeedPersonHandler,
      SeedPerson(email, roles.toSet, isMember, isActive = true),
      clientReqId = ClientReqId.fresh()
    )

  def seedWithoutProviderIdentity(email: Email): IO[List[Event]] =
    runtime.invoke(
      SeedPersonHandler,
      SeedPerson(email, Set.empty, isMember = false, isActive = true, hasProviderIdentity = false),
      clientReqId = ClientReqId.fresh()
    )

  def seedDisabled(email: Email, roles: PermissionScope*): IO[List[Event]] =
    runtime.invoke(
      SeedPersonHandler,
      SeedPerson(email, roles.toSet, isMember = false, isActive = false),
      clientReqId = ClientReqId.fresh()
    )

  def grant(email: Email, scopes: PermissionScope*): IO[List[Event]] =
    runtime.invoke(
      GrantScopesHandler,
      GrantScopes(email, scopes.toSet),
      clientReqId = ClientReqId.fresh()
    )

  def manage(
      actor: Email,
      target: Email,
      operation: PeopleOperation,
      requestId: ClientReqId = ClientReqId.fresh(),
      at: Instant = decidedAt
  ): IO[List[Event]] =
    clockAt(at) *>
      invoke(
        ManagePersonCommand.name,
        ManagePersonCommand(target, operation),
        Some(actor),
        requestId
      )

  def manageWith(actor: Email, args: Json): IO[List[Event]] =
    invokeJson(ManagePersonCommand.name, args, Some(actor), ClientReqId.fresh())

  def requestAccess(applicant: Email, at: Instant): IO[List[Event]] =
    clockAt(at) *> invoke(RequestAccessCommand.name, RequestAccessCommand(), Some(applicant))

  def acceptWith(token: EmailProofToken, at: Instant = decidedAt): IO[List[Event]] =
    clockAt(at) *>
      invoke(
        AcceptInvitationCommand.name,
        AcceptInvitationCommand(token, newPasswordHash = None),
        actor = None
      )

  def accept(
      membership: RefTo[AppMembership],
      counter: LinkCounter,
      issuedAt: Instant = decidedAt,
      at: Instant = decidedAt
  ): IO[List[Event]] =
    acceptWith(EmailOwnershipProofs.issue(membership, counter, issuedAt, PeopleRuntime.linkKey), at)

  def acceptEmailedLink(invitee: Email, at: Instant): IO[List[Event]] =
    runtime.state.flatMap { state =>
      val membership = AppPeople.access(invitee)(using TypedDb.detached[Any](state)).membership
      val token = membership
        .flatMap(held =>
          held.status match
            case MembershipStatus.Invited(_, counter, issuedAt) =>
              Some(EmailOwnershipProofs.issue(held.id, counter, issuedAt, PeopleRuntime.linkKey))
            case _ => None
        )
        .getOrElse(throw AssertionError(s"$invitee holds no invitation"))
      clockAt(at) *> invoke(
        AcceptInvitationCommand.name,
        AcceptInvitationCommand(token, newPasswordHash = None),
        actor = None
      )
    }

  def person(email: Email): IO[PersonAccess] =
    runtime.state.map(state => AppPeople.access(email)(using TypedDb.detached[Any](state)))

  def everyone: IO[List[PersonAccess]] =
    runtime.state.map(state => AppPeople.everyone(using TypedDb.detached[Any](state)))

  def directoryFor(email: Email): IO[Option[Either[AccessRefusal, List[ListedPerson]]]] =
    runtime.state.map { state =>
      given TypedDb[Any] = TypedDb.detached[Any](state)
      Users.findByEmail(email).map(user => AppPeople.directory(AppPeople.actor(user, policy)))
    }

  def invitationEmails: IO[List[MarcelInvitationEmailRequested]] =
    runtime.state.map(state =>
      TypedDb
        .detached[Any](state)
        .view[TrackedEffect]
        .all
        .sortBy(_.createdAt)
        .filter(_.effectType == "MarcelInvitationEmailRequested")
        .map(_.payload.as[MarcelInvitationEmailRequested].fold(throw _, identity))
    )

  private def userOf(email: Email): IO[RefTo[User]] =
    runtime.state.flatMap(state =>
      IO.fromOption(Users.findByEmail(email)(using TypedDb.detached[Any](state)).map(_.id))(
        IllegalStateException(s"$email has no User")
      )
    )

  private def invoke[A: Encoder](
      name: CommandName,
      args: A,
      actor: Option[Email],
      requestId: ClientReqId = ClientReqId.fresh()
  ): IO[List[Event]] = invokeJson(name, args.asJson, actor, requestId)

  private def invokeJson(
      name: CommandName,
      args: Json,
      actor: Option[Email],
      requestId: ClientReqId
  ): IO[List[Event]] =
    actor
      .traverse(userOf)
      .flatMap(actorRef => runtime.invokeByName(name, args, actorRef, clientReqId = requestId))

object PeopleRuntime:
  private val authSecret = Array.fill[Byte](32)(7)
  val linkKey: InvitationProofKey =
    InvitationProofKey
      .derive(authSecret)
      .getOrElse(throw IllegalStateException("empty secret"))
  val invitationLinks: InvitationLinks = InvitationLinks(linkKey, AppPublicUrl.forScenarios)

  def options(
      path: Path,
      access: DeclaredAccess,
      clock: MovableClock,
      secret: Array[Byte] = authSecret
  ): RuntimeOptions[Unit, ClockPorts, Unit] =
    RuntimeOptions[Unit, ClockPorts, Unit](
      commandPorts = CommandPortRegistry(ClockPorts(clock)),
      dbPath = path,
      appPublicUrl = AppPublicUrl.forScenarios,
      entities = Nil,
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = Encoder.encodeUnit,
      scopeRegistry = registry.erased,
      access = access,
      authConfig = AuthConfig(secret = secret),
      frameworkEffects = invitationMail(new RecordingProbeSender),
      startJobWorker = false
    )

  def deliveringOptions(
      path: Path,
      access: DeclaredAccess,
      sender: EmailSender,
      clock: MovableClock
  ): RuntimeOptions[Unit, ClockPorts, Unit] =
    options(path, access, clock).copy(
      frameworkEffects = FrameworkEffects.production(FrameworkEffectPorts(sender), invitationLinks)
    )

  def at(
      path: Path,
      access: DeclaredAccess,
      secret: Array[Byte] = authSecret,
      startingAt: Instant = appliedAt
  ): Resource[IO, PeopleRuntime] =
    val clock = MovableClock(startingAt)
    started(options(path, access, clock, secret), clock)

  def started(
      options: RuntimeOptions[Unit, ClockPorts, Unit],
      clock: MovableClock,
      promotion: Promotion = Promotion.AtBoot
  ): Resource[IO, PeopleRuntime] =
    Runtime.create(options, promotion).map(PeopleRuntime(_, options, clock))

  def fresh(
      access: DeclaredAccess,
      secret: Array[Byte] = authSecret
  ): Resource[IO, PeopleRuntime] =
    Resource.eval(IO(Files.createTempFile("people-runtime-", ".db"))).flatMap(at(_, access, secret))

  def refusalOf(io: IO[?]): IO[String] =
    io.attempt.flatMap {
      case Left(rejected: CommandRejectedError) =>
        IO.pure(rejected.errors.map(OperationError.code).mkString(","))
      case other => IO.raiseError(AssertionError(s"expected a rejection, got $other"))
    }

  def membershipOf(person: PersonAccess): RefTo[AppMembership] =
    person.membership.fold(throw AssertionError(s"${person.email} has no membership"))(_.id)
