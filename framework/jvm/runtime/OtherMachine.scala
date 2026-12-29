package marcel.runtime

import marcel.auth.{AuthMiddleware, JwtCodec}
import marcel.contracts.{PromotionResponse, PromotionStatus, SupervisorControlContract}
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

/** Another machine of this app, at `address` on their private network. Both hold the app's auth
  * secret, which signs each call.
  */
private[marcel] final class OtherMachine(address: MachineAddress, secret: Array[Byte]):
  import OtherMachine.*

  /** Asks the machine to hand the app over to the one that takes its lease next. It answers before
    * it gives the lease up. Asking again changes nothing.
    */
  def requestHandoff: IO[Unit] =
    call(HandoffPath) { connection =>
      connection.setRequestMethod("POST")
      connection.getResponseCode
    }.flatMap(status =>
      IO.raiseUnless(status == HttpURLConnection.HTTP_ACCEPTED)(
        IllegalStateException(s"it answered $status to $HandoffPath")
      )
    )

  /** False also when the machine does not answer. */
  def isWriter: IO[Boolean] =
    call(PromotionPath)(connection =>
      Using.resource(connection.getInputStream)(body => String(body.readAllBytes, UTF_8))
    ).attempt.map(
      _.toOption
        .flatMap(decode[PromotionResponse](_).toOption)
        .exists(_.status == PromotionStatus.Promoted)
    )

  // An idle connection would delay the stop of the server at its other end.
  private def call[A](path: String)(exchange: HttpURLConnection => A): IO[A] =
    IO.blocking {
      val token = JwtCodec.sign(
        secret,
        RefTo[User](AuthMiddleware.InternalAdminSubject),
        Instant.now,
        TokenLifetime,
        withIssuedAt = false
      )
      URI.create(address.url + path).toURL.openConnection() match
        case connection: HttpURLConnection =>
          connection.setConnectTimeout(ConnectTimeout.toMillis.toInt)
          connection.setReadTimeout(ReadTimeout.toMillis.toInt)
          connection.setRequestProperty("Authorization", s"Bearer $token")
          connection.setRequestProperty("Connection", "close")
          try exchange(connection)
          finally connection.disconnect()
        case other => throw IllegalStateException(s"${other.getURL} is not an HTTP URL")
    }

private[marcel] object OtherMachine:
  private val HandoffPath = SupervisorControlContract.handoff.showPathTemplate()
  private val PromotionPath = SupervisorControlContract.promotionStatus.showPathTemplate()

  private val TokenLifetime = 1.minute
  private val ConnectTimeout = 3.seconds
  private val ReadTimeout = 5.seconds

/** How `machine`, which waits for the app's lease, asks the lease's holder to hand the app over. */
private[marcel] final class LeaseRequest(
    appName: Option[String],
    machine: MachineAddress,
    secret: Array[Byte]
):
  /** Asks the holder of `lease`, if it can be asked. A failure is logged. */
  def ask(lease: LeaseBody): IO[Unit] =
    LeaseRequest.holderToAsk(lease, machine).traverse_ { holder =>
      line(s"standby: asking machine ${holder.flyMachineId} to hand the app over") *>
        OtherMachine(holder, secret).requestHandoff.handleErrorWith(error =>
          line(s"standby: could not ask machine ${holder.flyMachineId} for the app: $error")
        )
    }

  private def line(text: String): IO[Unit] = MarcelLog.line(appName, text)

private[marcel] object LeaseRequest:
  /** The pause between two requests, since a holder can refuse one or take the app back. */
  val AskEvery: FiniteDuration = 2.seconds

  /** The machine with the `lease`, if it has an address. The machine that had the app just before
    * does not ask for it back.
    */
  def holderToAsk(lease: LeaseBody, machine: MachineAddress): Option[MachineAddress] =
    lease.machine.filter(holder =>
      holder.flyMachineId != machine.flyMachineId &&
        !lease.previousMachine.contains(machine.flyMachineId)
    )
