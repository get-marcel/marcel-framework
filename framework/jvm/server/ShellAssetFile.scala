package marcel.server

import cats.data.OptionT
import cats.effect.IO
import fs2.io.file.Path
import marcel.runtime.publication.ShellAsset
import org.http4s.headers.{`Accept-Encoding`, `Content-Encoding`, `Content-Type`}
import org.http4s.{ContentCoding, MediaType, Request, Response, StaticFile, Status}

/** Answers a shell asset from the web directory: its Brotli copy, when the build wrote one and the
  * request accepts it, or else the file itself.
  */
private[marcel] object ShellAssetFile:

  def response(asset: ShellAsset, request: Request[IO], webDir: Path): OptionT[IO, Response[IO]] =
    val original = StaticFile.fromPath(webDir / asset.fileName, Some(request))
    if acceptsBrotli(request) then brotliCopy(asset, request, webDir).orElse(original) else original

  private def acceptsBrotli(request: Request[IO]): Boolean =
    request.headers.get[`Accept-Encoding`].exists(_.satisfiedBy(ContentCoding.br))

  private def brotliCopy(
      asset: ShellAsset,
      request: Request[IO],
      webDir: Path
  ): OptionT[IO, Response[IO]] =
    StaticFile.fromPath(webDir / asset.brotliFileName, Some(request)).map { response =>
      if response.status == Status.NotModified then response
      else
        // `ResponseCompression` adds Vary only to what it can compress.
        response
          .withContentType(contentTypeOf(asset))
          .putHeaders(`Content-Encoding`(ContentCoding.br), "Vary" -> "Accept-Encoding")
    }

  // The name of the copy ends in .br, which says nothing about its content.
  private def contentTypeOf(asset: ShellAsset): `Content-Type` =
    val extension = asset.fileName.split('.').last
    `Content-Type`(
      MediaType.forExtension(extension).getOrElse(MediaType.application.`octet-stream`)
    )
