package marcel.auth

import cats.effect.IO
import io.circe.Encoder
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.runtime.*
import marcel.appaccess.{AcceptInvitationCommand, AppMembership, AppPeople}
import marcel.effects.{Clock, ReadEffect}

import java.time.Instant

enum InvitationAcceptanceRejection:
  case Refused(errors: List[OperationError])
  case PasswordTooShort
  case PasswordNotUsed
  case AccountDisabled

object InvitationAcceptanceRejection:
  def of(linkError: InvitationLinkError): InvitationAcceptanceRejection =
    Refused(List(linkError.toOperationError))

enum InvitationAcceptanceOutcome:
  case SignedIn(user: User)
  case AdmittedWithoutSession

final class InvitationAcceptance private (
    runtime: Runtime[IO, ?, ?, ?],
    linkKey: Option[InvitationProofKey],
    isPasswordRequired: Boolean,
    clock: Clock
):

  def accept(
      token: EmailProofToken,
      newPassword: Option[SubmittedPassword]
  ): IO[Either[InvitationAcceptanceRejection, InvitationAcceptanceOutcome]] =
    verifiedMembership(token).flatMap {
      case Left(rejection) => IO.pure(Left(rejection))
      case Right(membership) =>
        passwordHashing(newPassword) match
          case Left(rejection) => IO.pure(Left(rejection))
          case Right(hashing) => hashing.flatMap(spend(token, membership, _))
    }

  private def verifiedMembership(
      proof: EmailProofToken
  ): IO[Either[InvitationAcceptanceRejection, RefTo[AppMembership]]] =
    linkKey match
      case None => IO.pure(Left(InvitationAcceptanceRejection.of(InvitationLinkError.Invalid)))
      case Some(key) =>
        for
          currentDb <- runtime.currentDb
          now <- currentInstant
        yield
          given db: TypedDb[Any] = currentDb
          for
            verified <- EmailOwnershipProofs
              .verifyCurrent(proof, now, key)
              .left
              .map(InvitationAcceptanceRejection.of)
            person <- AppPeople
              .forMembership(verified.membership)
              .toRight(InvitationAcceptanceRejection.of(InvitationLinkError.Invalid))
            _ <- Either.cond(
              !person.userId.flatMap(Users.find).exists(!_.isActive),
              (),
              InvitationAcceptanceRejection.AccountDisabled
            )
          yield verified.membership

  private def passwordHashing(
      newPassword: Option[SubmittedPassword]
  ): Either[InvitationAcceptanceRejection, IO[Option[PasswordHash]]] =
    if !isPasswordRequired then
      Either.cond(newPassword.isEmpty, IO.pure(None), InvitationAcceptanceRejection.PasswordNotUsed)
    else
      newPassword
        .flatMap(NewPassword.parse(_).toOption)
        .toRight(InvitationAcceptanceRejection.PasswordTooShort)
        .map(validPassword => IO.blocking(Some(Password.hashed(validPassword))))

  private def spend(
      proof: EmailProofToken,
      membership: RefTo[AppMembership],
      newPasswordHash: Option[PasswordHash]
  ): IO[Either[InvitationAcceptanceRejection, InvitationAcceptanceOutcome]] =
    runtime
      .invokeByName(
        AcceptInvitationCommand.name,
        Encoder[AcceptInvitationCommand].apply(AcceptInvitationCommand(proof, newPasswordHash)),
        clientReqId = ClientReqId.fresh()
      )
      .attempt
      .flatMap {
        case Right(_) => acceptedUser(membership).map(user => Right(outcomeFor(user)))
        case Left(rejection: CommandRejectedError) =>
          IO.pure(Left(InvitationAcceptanceRejection.Refused(rejection.errors)))
        case Left(failure) => IO.raiseError(failure)
      }

  private def outcomeFor(user: User): InvitationAcceptanceOutcome =
    if isPasswordRequired then InvitationAcceptanceOutcome.SignedIn(user)
    else InvitationAcceptanceOutcome.AdmittedWithoutSession

  private def acceptedUser(membership: RefTo[AppMembership]): IO[User] =
    runtime.currentDb.flatMap { currentDb =>
      given TypedDb[Any] = currentDb
      AppPeople
        .forMembership(membership)
        .flatMap(_.userId)
        .flatMap(Users.find)
        .fold(IO.raiseError(new IllegalStateException("accepted person has no User")))(IO.pure)
    }

  private def currentInstant: IO[Instant] =
    given ReadEffect = ReadEffect.grant
    IO.blocking(clock.now_!())

object InvitationAcceptance:

  def create[AuthContext, CommandPorts, EffectPorts](
      runtime: Runtime[IO, ?, ?, ?],
      options: RuntimeOptions[AuthContext, CommandPorts, EffectPorts]
  ): InvitationAcceptance =
    new InvitationAcceptance(
      runtime,
      options.appAccessSettings.linkKey,
      options.authConfig.resolvedLoginMethods.contains(LoginMethod.EmailPassword),
      options.commandPorts.transactionClock
    )
