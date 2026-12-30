package marcel.auth

import cats.effect.IO
import io.circe.Decoder
import marcel.core.*
import marcel.runtime.*
import marcel.server.*
import marcel.contracts.InvalidRequestBodyResponse
import marcel.contracts.RequestEntityDecoder.given
import marcel.i18n.Messages
import org.http4s.{Request, Response}
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder
import org.http4s.dsl.io.*

/** The response shapes every framework route set answers with. */
private[auth] object RouteResponses:

  def rejected(errors: List[OperationError], messages: Messages): IO[Response[IO]] =
    UnprocessableContent(OperationRejectedBody.of(errors, messages))

  def forbidden(errors: List[OperationError], messages: Messages): IO[Response[IO]] =
    Forbidden(OperationRejectedBody.of(errors, messages))

  def invalidRequest(message: String): IO[Response[IO]] =
    BadRequest(InvalidRequestBodyResponse(message))

  // The exception names server internals: it goes to the log, not the caller.
  def internalError(
      runtime: Runtime[IO, ?, ?, ?],
      messages: Messages,
      req: Request[IO],
      error: Throwable
  ): IO[Response[IO]] =
    error match
      case WriteRefusal(refusal) => IO.pure(refusal)
      case _ =>
        logInternalError(runtime, s"${req.method} ${req.uri.path}", error) *>
          InternalServerError(internalErrorBody(messages))

  def internalErrorBody(messages: Messages): InternalErrorResponse =
    InternalErrorResponse(
      InternalErrorCode.InternalError,
      messages(ClientFacingErrors.PublicMessage)
    )

  // A decode failure, a malformed Email included, would otherwise be a 500.
  def decodeBody[T: Decoder](req: Request[IO])(use: T => IO[Response[IO]]): IO[Response[IO]] =
    req.attemptAs[T].value.flatMap {
      case Right(body) => use(body)
      case Left(failure) => invalidRequest(failure.message)
    }

  def logInternalError(
      runtime: Runtime[IO, ?, ?, ?],
      requestLabel: String,
      error: Throwable
  ): IO[Unit] =
    MarcelLog.line(runtime.name, s"$requestLabel -> 500 (${ClientFacingErrors.describe(error)})")
