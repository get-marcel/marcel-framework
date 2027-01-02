package marcel.server

import cats.data.Kleisli
import cats.effect.{IO, Ref}
import fs2.Stream
import org.http4s.{HttpApp, Request, Response}

/** Answers `Connection: close` when the app responds without reading a request body to its end, so
  * a client never sends its next request on a connection the server is about to drop. A request
  * without a body, or whose body was read or arrived whole, keeps its connection.
  */
private[marcel] object ConnectionReuse:
  def apply(app: HttpApp[IO]): HttpApp[IO] =
    Kleisli(request =>
      if mayLeaveUnread(request) then closeIfUnread(app, request) else app.run(request)
    )

  private def mayLeaveUnread(request: Request[IO]): Boolean =
    WholeBody.of(request).isEmpty &&
      (request.isChunked || request.contentLength.exists(_ > 0))

  private def closeIfUnread(app: HttpApp[IO], request: Request[IO]): IO[Response[IO]] =
    for
      wasRead <- Ref.of[IO, Boolean](false)
      body = request.body ++ Stream.exec(wasRead.set(true))
      response <- app.run(request.withBodyStream(body))
      canReuse <- wasRead.get
    yield if canReuse then response else response.putHeaders("Connection" -> "close")
