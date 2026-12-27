package marcel.cli.dev

import io.circe.Codec
import io.circe.parser.decode
import io.circe.syntax.*

import java.io.IOException
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.time.Duration

/** The local account `marcel dev` creates as the app's first administrator. */
object DevAccount:
  val Email = "dev@example.com"
  val Password = "marcel-dev"
  val signInHint = s"sign in with $Email and the password $Password"

final class DevAppClient(url: String, client: HttpClient):
  import DevAppClient.*

  /** The state that whatever answers at the address serves. */
  def servedState: Option[DevState] =
    send(request(ReloadScript.StatePath)).flatMap(response =>
      decode[DevState](response.body).toOption
    )

  /** Creates the first administrator when the app waits for one; true when it did. */
  def createFirstAdmin(bootstrapToken: String): Boolean =
    val needsAdmin = send(request("__marcel/auth/bootstrap-status"))
      .flatMap(response => decode[BootstrapStatus](response.body).toOption)
      .exists(status => status.needsFirstAdmin && status.emailEnabled)
    needsAdmin && {
      val body = BootstrapRequest(bootstrapToken, DevAccount.Email, DevAccount.Password)
      send(
        request("__marcel/auth/bootstrap")
          .header("Content-Type", "application/json")
          .POST(HttpRequest.BodyPublishers.ofString(body.asJson.noSpaces))
      ).exists(_.statusCode == 200)
    }

  private def request(path: String): HttpRequest.Builder =
    HttpRequest.newBuilder(URI.create(url).resolve(path)).timeout(Duration.ofSeconds(10))

  private def send(request: HttpRequest.Builder): Option[HttpResponse[String]] =
    try Some(client.send(request.build(), HttpResponse.BodyHandlers.ofString()))
    catch case _: IOException => None

object DevAppClient:
  private final case class BootstrapStatus(needsFirstAdmin: Boolean, emailEnabled: Boolean)
      derives Codec.AsObject
  private final case class BootstrapRequest(token: String, email: String, password: String)
      derives Codec.AsObject
