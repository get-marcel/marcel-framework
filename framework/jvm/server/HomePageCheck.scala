package marcel.server

import marcel.runtime.{LeaseRequest, MarcelLog}
import marcel.runtime.store.{LeaseBody, MachineAddress}

import cats.effect.IO
import cats.syntax.all.*
import org.http4s.{HttpApp, Request}
import org.http4s.implicits.*

import scala.concurrent.duration.*

/** Keeps a release whose `/` fails from taking the app over from one that still runs. */
private[marcel] final class HomePageCheck(
    appName: Option[String],
    isPreviousMachineUp: IO[Boolean]
):
  import HomePageCheck.*

  /** Raises if `/` fails while the previous machine can take the app back. To run before the first
    * write, which would keep that machine from doing so.
    */
  def requireServing(app: HttpApp[IO]): IO[Unit] =
    failureOf(app).flatMap(_.traverse_ { failure =>
      isPreviousMachineUp.ifM(
        IO.raiseError(
          IllegalStateException(s"$failure, so the previous machine keeps the app")
        ),
        MarcelLog.line(appName, s"WARN $failure; no previous machine can serve the app instead")
      )
    })

private[marcel] object HomePageCheck:
  // Writes wait meanwhile, and fail after 25 seconds.
  private val MaxAnswerTime = 10.seconds

  def of(
      appName: Option[String],
      machine: MachineAddress,
      secret: Array[Byte],
      liveLease: IO[Option[LeaseBody]]
  ): HomePageCheck =
    HomePageCheck(
      appName,
      liveLease.flatMap(_.existsM(LeaseRequest(appName, machine, secret).isPreviousMachineUp))
    )

  /** Why `/` does not answer as `marcel deploy` needs it to, if it does not. */
  def failureOf(app: HttpApp[IO]): IO[Option[String]] =
    app
      .run(Request[IO](uri = uri"/"))
      .flatMap(response => response.body.compile.drain.as(response.status))
      .timeout(MaxAnswerTime)
      .attempt
      .map {
        case Left(error) => Some(s"/ failed with $error")
        case Right(status) if status.code >= 400 => Some(s"/ answered ${status.code}")
        case Right(_) => None
      }
