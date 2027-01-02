package marcel.server

import cats.data.OptionT
import cats.effect.IO
import fs2.Chunk
import fs2.io.file.Path
import marcel.server.WholeBody.withWholeBody
import org.http4s.headers.{
  ETag,
  `Content-Length`,
  `Content-Type`,
  `If-Modified-Since`,
  `If-None-Match`,
  `Last-Modified`
}
import org.http4s.{Headers, HttpDate, MediaType, Request, Response, StaticFile, Status}

import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Files, NoSuchFileException, Path as JavaPath}
import java.util.concurrent.TimeUnit.SECONDS

/** Answers what http4s's `StaticFile.fromPath` does, conditional requests included, but reads a
  * file that one write can hold in a single step.
  */
private[marcel] object FileResponse:
  private enum Lookup:
    case Answered(response: Response[IO])
    case TooLarge
    case Missing

  def of(path: Path, request: Request[IO]): OptionT[IO, Response[IO]] =
    OptionT(IO.blocking(find(path.toNioPath, request)).flatMap {
      case Lookup.Answered(response) => IO.pure(Some(response))
      case Lookup.TooLarge => StaticFile.fromPath(path, Some(request)).value
      case Lookup.Missing => IO.none
    })

  private def find(path: JavaPath, request: Request[IO]): Lookup =
    try
      val attributes = Files.readAttributes(path, classOf[BasicFileAttributes])
      if !attributes.isRegularFile then Lookup.Missing
      else if attributes.size > HttpConnection.MaxWholeBytes then Lookup.TooLarge
      else Lookup.Answered(small(path, attributes, request))
    catch case _: NoSuchFileException => Lookup.Missing

  private def small(
      path: JavaPath,
      attributes: BasicFileAttributes,
      request: Request[IO]
  ): Response[IO] =
    val modifiedAt = attributes.lastModifiedTime
    val tag = ETag(s"${modifiedAt.toMillis.toHexString}-${attributes.size.toHexString}")
    val lastModified = HttpDate.fromEpochSecond(modifiedAt.to(SECONDS)).toOption
    if isUnchanged(request, tag, lastModified) then Response(Status.NotModified)
    else
      val bytes = Files.readAllBytes(path)
      Response[IO](headers =
        Headers(
          lastModified.map(`Last-Modified`(_)),
          `Content-Length`.fromLong(bytes.length.toLong).toOption,
          contentTypeOf(path),
          tag
        )
      ).withWholeBody(Chunk.array(bytes))

  // Every condition must hold, as in http4s and unlike RFC 9110.
  private def isUnchanged(
      request: Request[IO],
      tag: ETag,
      lastModified: Option[HttpDate]
  ): Boolean =
    val hasTag =
      request.headers.get[`If-None-Match`].map(_.tags.exists(_.exists(_ == tag.tag)))
    val isNotNewer = for
      since <- request.headers.get[`If-Modified-Since`]
      modified <- lastModified
    yield since.date >= modified
    val conditions = List(hasTag, isNotNewer).flatten
    conditions.nonEmpty && conditions.forall(identity)

  private def contentTypeOf(path: JavaPath): Option[`Content-Type`] =
    val name = path.getFileName.toString
    name.lastIndexOf('.') match
      case -1 => None
      case dot => MediaType.forExtension(name.substring(dot + 1)).map(`Content-Type`(_))
