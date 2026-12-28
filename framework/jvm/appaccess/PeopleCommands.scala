package marcel.appaccess

import cats.effect.IO
import io.circe.Encoder
import marcel.async.*
import marcel.auth.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.values.*
import marcel.auth.{
  EmailOwnershipProofs,
  InvitationLinkError,
  InvitationProofKey,
  EmailProofToken,
  PasswordHash
}
import marcel.effects.{Clock, ReadEffect}
import marcel.i18n.FrameworkCopy

import java.time.Instant

final case class AppAccessSettings(
    policy: AccessPolicy,
    registry: ScopeRegistry[?],
    linkKey: Option[InvitationProofKey],
    invitationBudget: InvitationBudget = InvitationBudget.standard
):
  def requireLinkKey: Either[AccessRefusal, InvitationProofKey] =
    linkKey.toRight(AccessRefusal.InvitationsUnavailable)

  def requireLinkKeyFor(change: AccessChange): Either[AccessRefusal, AccessChange] =
    if change.issuedInvitation.isEmpty then Right(change) else requireLinkKey.map(_ => change)

private[appaccess] object PeopleCommandInvocation:

  def refusalOf[A: Encoder](
      runtime: Runtime[IO, ?, ?, ?],
      command: CommandName,
      args: A,
      actor: RefTo[User]
  ): IO[Option[List[OperationError]]] =
    runtime
      .invokeByName(
        command,
        Encoder[A].apply(args),
        actor = Some(actor),
        clientReqId = ClientReqId.fresh()
      )
      .attempt
      .flatMap {
        case Right(_) => IO.pure(None)
        case Left(rejection: CommandRejectedError) => IO.pure(Some(rejection.errors))
        case Left(failure) => IO.raiseError(failure)
      }

  def currentInstant(clock: Clock): IO[Instant] =
    given ReadEffect = ReadEffect.grant
    IO.blocking(clock.now_!())

/** The whole decision on a people operation; the command and previews share it. */
final class PeopleDecision private (
    settings: AppAccessSettings,
    val actor: AccessActor,
    at: Instant,
    issuedInvitations: => List[IssuedEmail]
):
  private lazy val issued = issuedInvitations

  def of(person: PersonAccess, operation: PeopleOperation): Either[AccessRefusal, AccessChange] =
    Admission
      .manage(person, operation, actor, settings.registry, at)
      .flatMap(change =>
        if change.issuedInvitation.isEmpty then Right(change)
        else mayInvite(person.email).map(_ => change)
      )

  private def mayInvite(recipient: Email): Either[AccessRefusal, Unit] =
    for
      _ <- settings.requireLinkKey
      _ <- Either.cond(
        settings.invitationBudget.allows(recipient, at, issued),
        (),
        AccessRefusal.InvitationLimitReached
      )
    yield ()

object PeopleDecision:
  def apply(
      settings: AppAccessSettings,
      actor: AccessActor,
      at: Instant,
      issuedInvitations: => List[IssuedEmail]
  ): PeopleDecision = new PeopleDecision(settings, actor, at, issuedInvitations)

private abstract class PeopleHandler[A, P](commandSpec: CommandSpec[Any, Any, A, P])(using
    argsValidator: MarcelValidator[A]
) extends ClockedSystemHandler(commandSpec):
  override private[marcel] final def actorRequirement: ActorRequirement =
    ActorRequirement.SignedInUser

case class ManagePersonCommand(email: Email, operation: PeopleOperation) derives MarcelCodec

object ManagePersonCommand extends CommandSpec[Any, Any, ManagePersonCommand, User]:
  override val name = CommandName("MarcelManagePerson")
  def access: AccessRule[Any, Any, ManagePersonCommand, User] =
    AccessRule.authenticated[Any, ManagePersonCommand]
  def validate(args: ManagePersonCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: ManagePersonCommand, db: TypedDb[Any]): List[EventDraft] = Nil

private final class ManagePersonHandler(settings: AppAccessSettings)
    extends PeopleHandler(ManagePersonCommand):
  protected def decide(args: ManagePersonCommand, actor: User, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val decision = PeopleDecision(
      settings,
      AppPeople.actor(actor, settings.policy),
      now,
      IssuedEmail.scan
    )
    AppPeople.draftsOf(decision.of(AppPeople.access(args.email), args.operation))

case class RequestAccessCommand() derives MarcelCodec

object RequestAccessCommand extends CommandSpec[Any, Any, RequestAccessCommand, User]:
  override val name = CommandName("MarcelRequestAccess")
  def access: AccessRule[Any, Any, RequestAccessCommand, User] =
    AccessRule.authenticated[Any, RequestAccessCommand]
  def validate(args: RequestAccessCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: RequestAccessCommand, db: TypedDb[Any]): List[EventDraft] = Nil

private final class RequestAccessHandler(settings: AppAccessSettings)
    extends PeopleHandler(RequestAccessCommand):
  protected def decide(args: RequestAccessCommand, applicant: User, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    AppPeople.entryDecision(applicant, settings, now) match
      case Left(AccessRefusal.Conflict(AccessStanding.AwaitingApproval)) => Right(Nil)
      case decision => AppPeople.draftsForApplicant(decision)

case class AcceptInvitationCommand(
    token: EmailProofToken,
    newPasswordHash: Option[PasswordHash]
) derives MarcelCodec

object AcceptInvitationCommand extends CommandSpec[Any, Any, AcceptInvitationCommand, Unit]:
  override val name = CommandName("MarcelAcceptInvitation")
  def access: AccessRule[Any, Any, AcceptInvitationCommand, Unit] =
    AccessRule.public[Any, AcceptInvitationCommand]
  def validate(
      args: AcceptInvitationCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: AcceptInvitationCommand, db: TypedDb[Any]): List[EventDraft] = Nil

private final class AcceptInvitationHandler(settings: AppAccessSettings)
    extends PeopleHandler(AcceptInvitationCommand):
  protected def decide(args: AcceptInvitationCommand, proof: Unit, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    for
      key <- settings.requireLinkKey.left.map(_.toApplicantError)
      verified <- EmailOwnershipProofs
        .verifyCurrent(args.token, now, key)
        .left
        .map(_.toOperationError)
      person <- AppPeople
        .forMembership(verified.membership)
        .toRight(InvitationLinkError.Invalid.toOperationError)
      _ <- Either.cond(
        !person.userId.flatMap(Users.find).exists(!_.isActive),
        (),
        OperationError.Permission("ACCOUNT_DISABLED", FrameworkCopy.accountDisabled)
      )
      change <- Admission
        .enter(
          person,
          EntryRequest.AcceptInvitation(verified.evidence),
          settings.policy.entry,
          settings.registry,
          now
        )
        .left
        .map(_.toApplicantError)
      accepted = AppPeople.drafts(change, Set.empty)
    yield accepted.drafts ++ credentialDraft(accepted.userId, args.newPasswordHash)

  private def credentialDraft(
      acceptedUser: Option[RefTo[User]],
      newPasswordHash: Option[PasswordHash]
  )(using TypedDb[Any]): Option[EventDraft] =
    acceptedUser
      .zip(newPasswordHash)
      .map((userId, passwordHash) =>
        UserCredentials.upsertDraft(userId)(_.copy(hashedPassword = Some(passwordHash.value)))
      )

object PeopleCommands:
  def handlers(settings: AppAccessSettings): List[CommandHandler[Any, Any, Any, ?, ?]] =
    List(
      ManagePersonHandler(settings),
      RequestAccessHandler(settings),
      AcceptInvitationHandler(settings),
      ReconcileAccessHandler(settings)
    )

case class ReconcileAccessCommand() derives MarcelCodec

object ReconcileAccessCommand extends CommandSpec[Any, Any, ReconcileAccessCommand, Unit]:
  override val name = CommandName("MarcelReconcileAccess")
  def access: AccessRule[Any, Any, ReconcileAccessCommand, Unit] =
    AccessRule.public[Any, ReconcileAccessCommand]
  def validate(
      args: ReconcileAccessCommand,
      db: TypedDb[Any],
      clock: Clock
  ): List[OperationError] = Nil
  def optimisticHint(args: ReconcileAccessCommand, db: TypedDb[Any]): List[EventDraft] = Nil

final class ReconcileAccessHandler(settings: AppAccessSettings)
    extends ClockedSystemHandler(ReconcileAccessCommand):
  protected def decide(args: ReconcileAccessCommand, proof: Unit, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    Right(
      AccessReconciliation
        .atBoot(AppPeople.awaitingApproval, settings.policy.entry, now)
        .flatMap(AppPeople.drafts(_, Set.empty).drafts)
    )

object AppAccessBoot:
  def reconcile(runtime: Runtime[IO, ?, ?, ?], settings: AppAccessSettings, at: Instant): IO[Unit] =
    runtime.currentDb.flatMap { currentDb =>
      val isPending = AccessReconciliation
        .atBoot(AppPeople.awaitingApproval(using currentDb), settings.policy.entry, at)
        .nonEmpty
      IO.whenA(isPending)(
        runtime
          .invokeByName(
            ReconcileAccessCommand.name,
            Encoder[ReconcileAccessCommand].apply(ReconcileAccessCommand()),
            clientReqId = ClientReqId.fresh()
          )
          .void
      )
    }

private[marcel] object FrameworkAsyncWork:
  private val invitationWork: JobPrincipal = JobPrincipal.System(
    AsyncWriteScope(
      effects = Set(summon[EffectRequestedMeta[MarcelInvitationEmailRequested]].effectType)
    )
  )

  private val principalByCommand: Map[CommandName, JobPrincipal] =
    Map(ManagePersonCommand.name -> invitationWork)

  def principalOf(
      commandName: CommandName,
      isSystemCommand: Boolean,
      actor: Option[RefTo[User]]
  ): JobPrincipal =
    Option
      .when(isSystemCommand)(principalByCommand.get(commandName))
      .flatten
      .getOrElse(JobPrincipal.Actor(actor))
