package marcel.server

import cats.effect.{IO, SyncIO}
import fs2.{Chunk, Stream}
import io.circe.Json
import org.http4s.headers.{`Content-Length`, `Content-Type`}
import org.http4s.{EntityBody, Media, MediaType, Message, Request, Response, Status}
import org.typelevel.vault.Key

import java.nio.charset.StandardCharsets.UTF_8

/** Lets a small body be read at once, without running its stream. Only code that holds all the
  * bytes may send a message through here: the server for a request it received whole, and a route
  * for an answer.
  */
private[marcel] object WholeBody:
  private final class Held(val body: EntityBody[IO], val bytes: Chunk[Byte])

  private val HeldKey: Key[Held] = Key.newKey[SyncIO, Held].unsafeRunSync()

  /** The bytes of the body, or `None` when its stream must run. */
  def of(media: Media[IO]): Option[Chunk[Byte]] = media match
    case message: Message[IO] =>
      // A layer that replaced the body left the attribute behind.
      message.attributes.lookup(HeldKey).filter(_.body eq message.body).map(_.bytes)
    case _ => None

  /** The answer that `Response.withEntity` makes of `json`. */
  def json(status: Status, json: Json): Response[IO] =
    val bytes = Chunk.array(json.noSpaces.getBytes(UTF_8))
    Response[IO](status)
      .putHeaders(
        `Content-Type`(MediaType.application.json),
        `Content-Length`.unsafeFromLong(bytes.size.toLong)
      )
      .withWholeBody(bytes)

  extension (request: Request[IO])
    def withWholeBody(bytes: Chunk[Byte]): Request[IO] =
      val held = hold(bytes)
      request.withBodyStream(held.body).withAttribute(HeldKey, held)

  extension (response: Response[IO])
    /** Leaves the headers as they are. */
    def withWholeBody(bytes: Chunk[Byte]): Response[IO] =
      val held = hold(bytes)
      response.withBodyStream(held.body).withAttribute(HeldKey, held)

  private def hold(bytes: Chunk[Byte]): Held = Held(Stream.chunk(bytes), bytes)
