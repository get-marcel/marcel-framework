package marcel.server

import cats.data.Kleisli
import cats.effect.IO
import org.http4s.headers.{ETag, `Content-Encoding`, `Content-Length`, `If-None-Match`}
import org.http4s.server.middleware.GZip
import org.http4s.{EntityTag, Header, Headers, HttpApp, Request, Response, Status}
import org.typelevel.ci.CIStringSyntax

/** Sends text bodies as gzip to clients that accept it. A response that already has a
  * `Content-Encoding`, or whose length is unknown because it streams, passes unchanged.
  *
  * Both encodings of a body share one weak ETag, and a conditional request matches whether its tag
  * is weak or strong.
  */
private[marcel] object ResponseCompression:
  /** Below this a gzip body saves nothing: the response already fits in one network packet. */
  private val MinimumBytes = 1024L

  def apply(app: HttpApp[IO]): HttpApp[IO] =
    val compressing = GZip(app, isZippable = isCompressible)
    Kleisli(request => compressing.run(withStrongTags(request)).map(describeEncoding))

  private def isCompressible(response: Response[IO]): Boolean =
    response.status == Status.Ok &&
      response.headers.get[`Content-Length`].exists(_.length >= MinimumBytes) &&
      GZip.defaultIsZippable(response)

  // StaticFile matches only the strong form of its tag.
  private def withStrongTags(request: Request[IO]): Request[IO] =
    request.headers.get[`If-None-Match`].flatMap(_.tags) match
      case None => request
      case Some(tags) =>
        request.putHeaders(
          `If-None-Match`(Some(tags.map(_.copy(weakness = EntityTag.Strong))))
        )

  private def describeEncoding(response: Response[IO]): Response[IO] =
    val dependsOnEncoding = response.status == Status.NotModified ||
      response.headers.contains[`Content-Encoding`] || isCompressible(response)
    if !dependsOnEncoding then response
    else
      val tagged = response.headers
        .get[ETag]
        .fold(response)(found =>
          response.putHeaders(ETag(found.tag.copy(weakness = EntityTag.Weak)))
        )
      // Append: CORS may have sent its own Vary.
      tagged.withHeaders(
        Headers(tagged.headers.headers :+ Header.Raw(ci"Vary", "Accept-Encoding"))
      )
