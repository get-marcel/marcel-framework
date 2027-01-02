package marcel.server

import cats.effect.{IO, SyncIO}
import fs2.Chunk
import marcel.server.WholeBody.withWholeBody
import org.http4s.headers.{
  ETag,
  `Accept-Encoding`,
  `Content-Encoding`,
  `Content-Length`,
  `Content-Type`,
  `If-None-Match`
}
import org.http4s.server.middleware.GZip
import org.http4s.{ContentCoding, EntityTag, HttpApp, MediaType, Request, Response, Status}
import org.typelevel.vault.Key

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
    HttpApp { request =>
      app.run(withStrongTags(request)).flatMap { response =>
        val described = describeVariants(response)
        if !isCompressible(response) then IO.pure(described)
        else
          response.attributes.lookup(RevisedKey) match
            case Some(revised) if acceptsGzip(request) =>
              IO.pure(compressed(described, revised.gzipped))
            case _ => GZip(HttpApp.pure[IO](described), isZippable = _ => true).run(request)
      }
    }

  private def compressed(response: Response[IO], gzipped: Array[Byte]): Response[IO] =
    response
      .withWholeBody(Chunk.array(gzipped))
      .putHeaders(
        `Content-Encoding`(ContentCoding.gzip),
        `Content-Length`.unsafeFromLong(gzipped.length.toLong)
      )

  /** A 200 response with the whole of `revised`, whose gzip form is then made only once. */
  def sending(revised: RevisedBody, contentType: `Content-Type`): Response[IO] =
    Response[IO](Status.Ok)
      .withEntity(revised.body)
      .withContentType(contentType)
      .withAttribute(RevisedKey, revised)

  private val RevisedKey: Key[RevisedBody] = Key.newKey[SyncIO, RevisedBody].unsafeRunSync()

  private def acceptsGzip(request: Request[IO]): Boolean =
    request.headers.get[`Accept-Encoding`].exists(_.satisfiedBy(ContentCoding.gzip))

  private def isCompressible(response: Response[IO]): Boolean =
    response.status == Status.Ok &&
      !response.headers.contains[`Content-Encoding`] &&
      response.headers.get[`Content-Length`].exists(_.length >= MinimumBytes) &&
      response.headers.get[`Content-Type`].exists(contentType => isText(contentType.mediaType))

  private def isText(mediaType: MediaType): Boolean =
    val (main, sub) = (mediaType.mainType, mediaType.subType)
    main == "text" || sub.endsWith("+json") || sub.endsWith("+xml") ||
    (main == "application" && Set("javascript", "json", "xml").contains(sub))

  // StaticFile and FileResponse match only the strong form of their tag.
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
