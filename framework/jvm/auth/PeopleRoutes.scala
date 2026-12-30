package marcel.auth

import cats.effect.IO
import marcel.core.*
import marcel.entity.*
import marcel.runtime.*
import marcel.server.InteractiveWriteRoute
import marcel.values.*
import marcel.appaccess.{
  AccessRefusal,
  ApplicationDecisionRequest,
  ChangeRolesRequest,
  InvitePersonRequest,
  ManagedPeople,
  PeopleFailure,
  PeopleOperation,
  RestorePersonRequest
}
import marcel.contracts.RequestEntityDecoder.given
import marcel.i18n.Messages
import org.http4s.{HttpRoutes, Request, Response}
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.dsl.io.*

object PeopleRoutes:

  def routes(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      managedPeople: ManagedPeople
  ): HttpRoutes[IO] =
    def asManager(req: Request[IO])(use: RefTo[User] => IO[Response[IO]]): IO[Response[IO]] =
      val response = AuthMiddleware.requireActor(req) match
        case Left(unauth) => IO.pure(unauth)
        case Right(actor) =>
          use(actor).handleErrorWith(RouteResponses.internalError(runtime, messages, req, _))
      if req.method == GET then response else InteractiveWriteRoute.answer(response)

    def asManagerOf(req: Request[IO], rawEmail: String)(
        use: (RefTo[User], Email) => IO[Response[IO]]
    ): IO[Response[IO]] =
      asManager(req)(actor =>
        Email.parse(rawEmail) match
          case Right(person) => use(actor, person)
          case Left(failure) => RouteResponses.invalidRequest(failure.code)
      )

    def change(
        actor: RefTo[User],
        person: Email,
        operation: PeopleOperation
    ): IO[Response[IO]] =
      managedPeople.manage(actor, person, operation).flatMap {
        case None => NoContent()
        case Some(failure) => failed(failure, messages)
      }

    HttpRoutes.of[IO] {
      case req @ GET -> Root / "__marcel" / "auth" / "api" / "people" =>
        asManager(req)(actor =>
          managedPeople.directory(actor, messages).flatMap {
            case Right(directory) => Ok(directory)
            case Left(refusal) => refused(refusal, messages)
          }
        )

      case req @ POST -> Root / "__marcel" / "auth" / "api" / "people" =>
        asManager(req)(actor =>
          RouteResponses.decodeBody[InvitePersonRequest](req)(body =>
            change(actor, body.email, PeopleOperation.Invite(body.roles))
          )
        )

      case req @ POST -> Root / "__marcel" / "auth" / "api" / "people" / rawEmail / "invitation" =>
        asManagerOf(req, rawEmail)((actor, person) =>
          change(actor, person, PeopleOperation.ResendInvitation)
        )

      case req @ PUT -> Root / "__marcel" / "auth" / "api" / "people" / rawEmail / "roles" =>
        asManagerOf(req, rawEmail)((actor, person) =>
          RouteResponses.decodeBody[ChangeRolesRequest](req)(body =>
            change(actor, person, PeopleOperation.ChangeRoles(body.roles))
          )
        )

      case req @ POST -> Root / "__marcel" / "auth" / "api" / "people" / rawEmail / "application-decision" =>
        asManagerOf(req, rawEmail)((actor, person) =>
          RouteResponses.decodeBody[ApplicationDecisionRequest](req)(body =>
            change(actor, person, body.decision.operation)
          )
        )

      case req @ DELETE -> Root / "__marcel" / "auth" / "api" / "people" / rawEmail / "block" =>
        asManagerOf(req, rawEmail)((actor, person) =>
          change(actor, person, PeopleOperation.Unblock)
        )

      case req @ POST -> Root / "__marcel" / "auth" / "api" / "people" / rawEmail / "restoration" =>
        asManagerOf(req, rawEmail)((actor, person) =>
          RouteResponses.decodeBody[RestorePersonRequest](req)(body =>
            change(actor, person, PeopleOperation.Restore(body.confirmedRoles))
          )
        )

      case req @ DELETE -> Root / "__marcel" / "auth" / "api" / "people" / rawEmail =>
        asManagerOf(req, rawEmail)((actor, person) => change(actor, person, PeopleOperation.Remove))
    }

  private def failed(failure: PeopleFailure, messages: Messages): IO[Response[IO]] =
    failure match
      case PeopleFailure.Refused(refusal) => refused(refusal, messages)
      case PeopleFailure.Rejected(errors) => RouteResponses.rejected(errors, messages)

  private def refused(refusal: AccessRefusal, messages: Messages): IO[Response[IO]] =
    refusal match
      case AccessRefusal.Unauthorized(_) =>
        RouteResponses.forbidden(List(refusal.toOperationError), messages)
      case _ => RouteResponses.rejected(List(refusal.toOperationError), messages)
