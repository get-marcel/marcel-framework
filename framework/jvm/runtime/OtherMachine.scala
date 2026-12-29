package marcel.runtime

import marcel.auth.{AuthMiddleware, JwtCodec}
import marcel.contracts.{PromotionResponse, PromotionStatus}
import marcel.core.RefTo
import marcel.entity.User
import marcel.runtime.store.{LeaseBody, MachineAddress}

import cats.effect.IO
import io.circe.parser.decode
import io.circe.syntax.*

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

  /** Asks the machine, which has the app's lease, to hand the app over to `next`. It answers before
    * it gives the lease up. Asking again changes nothing.
    */
  def handOverTo(next: MachineAddress): IO[Unit] =
    call(HandoffPath) { connection =>
      connection.setRequestMethod("POST")
      connection.setDoOutput(true)
      connection.setRequestProperty("Content-Type", "application/json")
      Using.resource(connection.getOutputStream)(_.write(next.asJson.noSpaces.getBytes(UTF_8)))
      connection.getResponseCode
    }.flatMap(status =>
      IO.raiseUnless(status == 202)(IllegalStateException(s"it answered $status to $HandoffPath"))
    )

  /** Whether the machine answers requests as the app's writer. */
  def isWriter: IO[Boolean] =
    call("/__marcel/admin/promotion")(connection =>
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
  val HandoffPath: String = "/__marcel/admin/handoff"

  private val TokenLifetime = 1.minute
  private val ConnectTimeout = 3.seconds
  private val ReadTimeout = 5.seconds

  /** The machine that `next` asks for the app: the one with the `lease`, if both have an address. A
    * machine that restarts after it handed the app over must not take it back.
    */
  def toAsk(lease: LeaseBody, next: MachineAddress): Option[MachineAddress] =
    lease.machine.filter(holder =>
      holder.flyMachineId != next.flyMachineId &&
        !lease.previousMachine.contains(next.flyMachineId)
    )
