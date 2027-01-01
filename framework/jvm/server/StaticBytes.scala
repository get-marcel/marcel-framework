package marcel.server

import cats.effect.IO
import fs2.{Chunk, Stream}
import org.http4s.*
import org.http4s.headers.*

import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Files, NoSuchFileException, Path as JavaPath}

/** `StaticFile.fromPath` in one blocking step, for a file that one write can hold. */
private[marcel] object StaticBytes:
  def response(
      path: fs2.io.file.Path,
      request: Request[IO]
  ): cats.data.OptionT[IO, Response[IO]] =
    cats.data.OptionT(IO.blocking(read(path.toNioPath, request)).flatMap {
      case Some(found) => IO.pure(found)
      case None => StaticFile.fromPath(path, Some(request)).value
    })

  private def read(path: JavaPath, request: Request[IO]): Option[Option[Response[IO]]] =
    try
      val attributes = Files.readAttributes(path, classOf[BasicFileAttributes])
      if !attributes.isRegularFile then Some(None)
      else
        val modified = attributes.lastModifiedTime
        val tag = ETag(s"${modified.toMillis.toHexString}-${attributes.size.toHexString}")
        val lastModified = HttpDate
          .fromEpochSecond(modified.to(java.util.concurrent.TimeUnit.SECONDS))
          .toOption
        val sameTag = request.headers
          .get[`If-None-Match`]
          .map(_.tags.exists(_.exists(_ == tag.tag)))
        val notNewer = for
          since <- request.headers.get[`If-Modified-Since`]
          last <- lastModified
        yield since.date >= last
        val conditions = sameTag.toList ++ notNewer
        if conditions.nonEmpty && conditions.forall(identity) then
          Some(Some(Response(Status.NotModified)))
        else if attributes.size > HttpConnection.MaxWholeBytes then None
        else
          val bytes = Files.readAllBytes(path)
          val name = path.getFileName.toString
          val kind = name.lastIndexOf('.') match
            case -1 => None
            case dot => MediaType.forExtension(name.substring(dot + 1)).map(`Content-Type`(_))
          Some(
            Some(
              Response(
                headers = Headers(
                  lastModified.map(`Last-Modified`(_)),
                  `Content-Length`.fromLong(bytes.length.toLong).toOption,
                  kind,
                  tag
                ),
                body = Stream.chunk(Chunk.array(bytes))
              )
            )
          )
    catch case _: NoSuchFileException => Some(None)
