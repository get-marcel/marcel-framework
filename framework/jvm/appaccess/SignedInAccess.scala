package marcel.appaccess

import cats.effect.IO
import cats.syntax.all.*
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.runtime.*
import marcel.effects.Clock

import java.time.Instant

enum SignedInRefusal:
  case UnknownUser
  case Refused(errors: List[OperationError])

final class SignedInAccess private (
    runtime: Runtime[IO, ?, ?, ?],
    settings: AppAccessSettings,
    clock: Clock
):

  def status(subject: RefTo[User]): IO[Option[MembershipStatusResponse]] =
    (runtime.currentDb, PeopleCommandInvocation.currentInstant(clock)).mapN { (currentDb, at) =>
      given TypedDb[Any] = currentDb
      Users.find(subject).map(statusOf(_, at))
    }

  def requestAccess(
      subject: RefTo[User]
  ): IO[Either[SignedInRefusal, MembershipStatusResponse]] =
    (runtime.currentDb, PeopleCommandInvocation.currentInstant(clock)).flatMapN { (currentDb, at) =>
      given TypedDb[Any] = currentDb
      Users.find(subject) match
        case None => IO.pure(Left(SignedInRefusal.UnknownUser))
        case Some(user) =>
          AppPeople.entryDecision(user, settings, at) match
            case Left(refusal) =>
              IO.pure(Left(SignedInRefusal.Refused(List(refusal.toOperationError))))
            case Right(_) =>
              invokeRequest(subject).flatMap {
                case Some(refusal) => IO.pure(Left(refusal))
                case None => status(subject).map(_.toRight(SignedInRefusal.UnknownUser))
              }
    }

  private def statusOf(user: User, at: Instant)(using TypedDb[Any]): MembershipStatusResponse =
    MembershipStatusResponse(
      standing = AppPeople.forUser(user).standing,
      canRequestAccess = AppPeople.entryDecision(user, settings, at).isRight
    )

  private def invokeRequest(subject: RefTo[User]): IO[Option[SignedInRefusal]] =
    PeopleCommandInvocation
      .refusalOf(runtime, RequestAccessCommand.name, RequestAccessCommand(), subject)
      .map(_.map(SignedInRefusal.Refused(_)))

object SignedInAccess:

  def create[AuthContext, CommandPorts, EffectPorts](
      runtime: Runtime[IO, ?, ?, ?],
      options: RuntimeOptions[AuthContext, CommandPorts, EffectPorts]
  ): SignedInAccess =
    new SignedInAccess(
      runtime,
      options.appAccessSettings,
      options.commandPorts.transactionClock
    )
