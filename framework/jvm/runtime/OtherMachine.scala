package marcel.runtime

import marcel.auth.{AuthMiddleware, JwtCodec}
import marcel.contracts.{HandoffStatus, SupervisorControlContract}
import marcel.core.RefTo
import marcel.entity.User
import marcel.runtime.store.{LeaseBody, MachineAddress}

import cats.effect.IO
import cats.syntax.all.*
import io.circe.parser.decode

import java.net.{HttpURLConnection, URI}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import scala.concurrent.duration.*
import scala.util.Using

/** Another machine of this app. The app's auth `secret` signs each call. */
private[marcel] final class OtherMachine(address: MachineAddress, secret: Array[Byte]):
  import OtherMachine.*

  /** Asks the machine for the app. It answers before it gives the lease up. */
  def requestHandoff: IO[Unit] =
    call { connection =>
      connection.setRequestMethod("POST")
      connection.getResponseCode
    }.flatMap(status =>
      IO.raiseUnless(status == HttpURLConnection.HTTP_ACCEPTED)(
        IllegalStateException(s"it answered $status to $HandoffPath")
      )
    )

  /** `None` when the machine does not say. */
  def handoffStatus: IO[Option[HandoffStatus]] =
    call(connection =>
      Using.resource(connection.getInputStream)(body => String(body.readAllBytes, UTF_8))
    ).attempt.map(_.toOption.flatMap(decode[HandoffStatus](_).toOption))

  /** Whether the machine answers a short call at all. */
  def isUp: IO[Boolean] =
    call(_.getResponseCode, connectTimeout = 1.second, readTimeout = 2.seconds).attempt
      .map(_.isRight)

  // An idle connection would delay the stop of the server at its other end.
  private def call[A](
      exchange: HttpURLConnection => A,
      connectTimeout: FiniteDuration = 3.seconds,
      readTimeout: FiniteDuration = 5.seconds
  ): IO[A] =
    IO.blocking {
      val token = JwtCodec.sign(
        secret,
        RefTo[User](AuthMiddleware.InternalAdminSubject),
        Instant.now,
        TokenLifetime,
        withIssuedAt = false
      )
      URI.create(address.url + HandoffPath).toURL.openConnection() match
        case connection: HttpURLConnection =>
          connection.setConnectTimeout(connectTimeout.toMillis.toInt)
          connection.setReadTimeout(readTimeout.toMillis.toInt)
          connection.setRequestProperty("Authorization", s"Bearer $token")
          connection.setRequestProperty("Connection", "close")
          try exchange(connection)
          finally connection.disconnect()
        case other => throw IllegalStateException(s"${other.getURL} is not an HTTP URL")
    }

private[marcel] object OtherMachine:
  private val HandoffPath = SupervisorControlContract.handoff.showPathTemplate()

  private val TokenLifetime = 1.minute

/** How `machine`, which waits for the app's lease, asks for the app. */
private[marcel] final class LeaseRequest(
    appName: Option[String],
    machine: MachineAddress,
    secret: Array[Byte]
):
  /** Asks the holder of `lease`, if it can be asked. A failure is logged. */
  def ask(lease: LeaseBody): IO[Unit] =
    LeaseRequest.holderToAsk(lease, machine).traverse_ { holder =>
      line(s"standby: asking machine ${holder.flyMachineId.value} to hand the app over") *>
        OtherMachine(holder, secret).requestHandoff.handleErrorWith(error =>
          line(s"standby: could not ask machine ${holder.flyMachineId.value} for the app: $error")
        )
    }

  /** Whether `machine` had this `lease` last, and the one before it is up. */
  def isPreviousMachineUp(lease: LeaseBody): IO[Boolean] =
    LeaseRequest.previousMachineOf(lease, machine).existsM(OtherMachine(_, secret).isUp)

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)

private[marcel] object LeaseRequest:
  /** A holder can refuse a request, or take the app back later. */
  val AskEvery: FiniteDuration = 2.seconds

  /** Must outlast `WriterHandoff`'s take-back and a restart of its process. */
  val LeaveToPreviousFor: FiniteDuration = 20.seconds

  /** None for the machine that had the app just before, or two would exchange it. */
  def holderToAsk(lease: LeaseBody, machine: MachineAddress): Option[MachineAddress] =
    lease.machine.filter(holder =>
      holder.flyMachineId != machine.flyMachineId &&
        !lease.previousMachine.exists(_.flyMachineId == machine.flyMachineId)
    )

  /** The machine that had the app before `machine`, if `machine` had `lease` last. */
  def previousMachineOf(lease: LeaseBody, machine: MachineAddress): Option[MachineAddress] =
    lease.previousMachine.filter(previous =>
      previous.flyMachineId != machine.flyMachineId &&
        lease.machine.exists(_.flyMachineId == machine.flyMachineId)
    )
