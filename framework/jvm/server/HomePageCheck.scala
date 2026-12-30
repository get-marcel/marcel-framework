package marcel.server

import marcel.runtime.{LeaseRequest, MarcelLog}
import marcel.runtime.store.{LeaseBody, MachineAddress}

import cats.effect.IO
import cats.syntax.all.*
import org.http4s.{HttpApp, Request, Status}
import org.http4s.implicits.*

import java.util.concurrent.TimeoutException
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
          IllegalStateException(
            s"$failure, so the previous machine keeps the app",
            failure.cause.orNull
          )
        ),
        MarcelLog.line(appName, s"WARN $failure; no previous machine can serve the app instead")
      )
    })

private[marcel] object HomePageCheck:
  // Twice Fly's limit, as a first render is slow; writes wait only 25 seconds.
  private val MaxAnswerTime = 10.seconds

  /** Why `/` does not answer as `marcel deploy` needs it to. */
  enum Failure:
    case Answered(status: Status)
    case Raised(error: Throwable)
    case TookTooLong

    def cause: Option[Throwable] = this match
      case Raised(error) => Some(error)
      case Answered(_) | TookTooLong => None

    override def toString: String = this match
      case Answered(status) => s"/ answered ${status.code}"
      case Raised(error) => s"/ failed with $error"
      case TookTooLong => s"/ took over $MaxAnswerTime"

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

  /** Does not wait for app code that hangs, which nothing can stop. */
  def failureOf(app: HttpApp[IO]): IO[Option[Failure]] =
    app
      .run(Request[IO](uri = uri"/"))
      .flatMap(response => response.body.compile.drain.as(response.status))
      .attempt
      .timeoutAndForget(MaxAnswerTime)
      .map {
        case Left(error) => Some(Failure.Raised(error))
        case Right(status) if status.code >= 400 => Some(Failure.Answered(status))
        case Right(_) => None
      }
      .recover { case _: TimeoutException => Some(Failure.TookTooLong) }
