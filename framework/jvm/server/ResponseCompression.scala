package marcel.server

import cats.effect.IO
import org.http4s.headers.{
  ETag,
  `Content-Encoding`,
  `Content-Length`,
  `Content-Type`,
  `If-None-Match`
}
import org.http4s.server.middleware.GZip
import org.http4s.{EntityTag, HttpApp, MediaType, Request, Response, Status}

/** Sends the body of a 200 response as gzip to a client that accepts it, when its `Content-Type` is
  * text, JavaScript, JSON or XML and its `Content-Length` is at least 1 KB. A body that already has
  * a `Content-Encoding`, or whose length is unknown because it streams, passes unchanged.
  *
  * Both encodings of a body share one weak ETag, and a conditional request matches whether its tag
  * is weak or strong.
  */
private[marcel] object ResponseCompression:
  // Smaller bodies already fit in one network packet.
  private val MinimumBytes = 1024L

  def apply(app: HttpApp[IO]): HttpApp[IO] =
    GZip(app.map(describeVariants), isZippable = isCompressible).local(withStrongTags)

  private def isCompressible(response: Response[IO]): Boolean =
    response.status == Status.Ok &&
      !response.headers.contains[`Content-Encoding`] &&
      response.headers.get[`Content-Length`].exists(_.length >= MinimumBytes) &&
      response.headers.get[`Content-Type`].exists(contentType => isText(contentType.mediaType))

  private def isText(mediaType: MediaType): Boolean =
    val (main, sub) = (mediaType.mainType, mediaType.subType)
    main == "text" || sub.endsWith("+json") || sub.endsWith("+xml") ||
    (main == "application" && Set("javascript", "json", "xml").contains(sub))

  // StaticFile matches only the strong form of its tag.
  private def withStrongTags(request: Request[IO]): Request[IO] =
    request.headers.get[`If-None-Match`].flatMap(_.tags) match
      case None => request
      case Some(tags) =>
        request.putHeaders(
          `If-None-Match`(Some(tags.map(_.copy(weakness = EntityTag.Strong))))
        )

  private def describeVariants(response: Response[IO]): Response[IO] =
    if response.status != Status.NotModified && !isCompressible(response) then response
    else
      val weakTag = response.headers
        .get[ETag]
        .map(etag => ETag(etag.tag.copy(weakness = EntityTag.Weak)))
      response.putHeaders(weakTag, "Vary" -> "Accept-Encoding")
