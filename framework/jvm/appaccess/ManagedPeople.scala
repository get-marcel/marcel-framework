package marcel.appaccess

import cats.effect.IO
import cats.syntax.all.*
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.runtime.*
import marcel.values.*
import marcel.effects.Clock
import marcel.i18n.Messages

import java.time.Instant

/** `Refused` came from current state; `Rejected` from the commit. */
enum PeopleFailure:
  case Refused(refusal: AccessRefusal)
  case Rejected(errors: List[OperationError])

final class ManagedPeople private (
    runtime: Runtime[IO, ?, ?, ?],
    settings: AppAccessSettings,
    clock: Clock
):

  def directory(
      actor: RefTo[User],
      messages: Messages
  ): IO[Either[AccessRefusal, PeopleDirectory]] =
    (runtime.currentDb, PeopleCommandInvocation.currentInstant(clock)).mapN { (currentDb, at) =>
      given TypedDb[Any] = currentDb
      Users
        .find(actor)
        .toRight(AccessRefusal.Unauthorized(AuthorityRefusal.CannotViewPeople))
        .map(decisionFor(_, at))
        .flatMap(decision =>
          AppPeople
            .directory(decision.actor)
            .map(PeopleDirectory.of(_, decision, settings.registry.labels(messages)))
        )
    }

  /** A refusal the current state already shows appends no event. */
  def manage(
      actor: RefTo[User],
      person: Email,
      operation: PeopleOperation
  ): IO[Option[PeopleFailure]] =
    (runtime.currentDb, PeopleCommandInvocation.currentInstant(clock)).flatMapN { (currentDb, at) =>
      given TypedDb[Any] = currentDb
      val preview = Users
        .find(actor)
        .toRight(AccessRefusal.Unauthorized(AuthorityRefusal.CannotManagePeople))
        .flatMap(manager => decisionFor(manager, at).of(AppPeople.access(person), operation))
      preview match
        case Left(refusal) => IO.pure(Some(PeopleFailure.Refused(refusal)))
        case Right(_) =>
          PeopleCommandInvocation
            .refusalOf(
              runtime,
              ManagePersonCommand.name,
              ManagePersonCommand(person, operation),
              actor
            )
            .map(_.map(PeopleFailure.Rejected(_)))
    }

  private def decisionFor(user: User, at: Instant)(using TypedDb[Any]): PeopleDecision =
    PeopleDecision(
      settings,
      AppPeople.actor(user, settings.policy),
      at,
      IssuedEmail.scan
    )

object ManagedPeople:

  def create[AuthContext, CommandPorts, EffectPorts](
      runtime: Runtime[IO, ?, ?, ?],
      options: RuntimeOptions[AuthContext, CommandPorts, EffectPorts]
  ): ManagedPeople =
    new ManagedPeople(
      runtime,
      options.appAccessSettings,
      options.commandPorts.transactionClock
    )
