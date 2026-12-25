package marcel.server

import cats.effect.IO
import marcel.codec.*
import marcel.write.*
import org.http4s.{Response, Status}
import org.http4s.circe.CirceEntityCodec.circeEntityEncoder

private final case class WriteOutcomeUnknownResponse(error: WriteOutcomeCode) derives MarcelCodec

/** Bounds a route that writes while a person waits: an answer not ready within
  * [[InteractiveWrite.Deadline]] becomes 504 `OUTCOME_UNKNOWN`. The route is cancelled without
  * being awaited, so a write it already handed to the writer may still apply.
  */
private[marcel] object InteractiveWriteRoute:
  def answer(route: IO[Response[IO]]): IO[Response[IO]] =
    route.attempt
      .timeoutAndForget(InteractiveWrite.Deadline)
      .redeemWith(_ => IO.pure(outcomeUnknown), IO.fromEither)

  private val outcomeUnknown: Response[IO] =
    Response[IO](Status.GatewayTimeout).withEntity(
      WriteOutcomeUnknownResponse(WriteOutcomeCode.OutcomeUnknown)
    )
