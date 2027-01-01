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
    val original = file(webDir / asset.fileName, request)
    if acceptsBrotli(request) then brotliCopy(asset, request, webDir).orElse(original) else original

  private def file(path: Path, request: Request[IO]): OptionT[IO, Response[IO]] =
    if marcel.core.Exp.on(marcel.core.Exp.Files) then StaticBytes.response(path, request)
    else StaticFile.fromPath(path, Some(request))

  private def acceptsBrotli(request: Request[IO]): Boolean =
    request.headers.get[`Accept-Encoding`].exists(_.satisfiedBy(ContentCoding.br))

  private def brotliCopy(
      asset: ShellAsset,
      request: Request[IO],
      webDir: Path
  ): OptionT[IO, Response[IO]] =
    file(webDir / asset.brotliFileName, request).map { response =>
      if response.status == Status.NotModified then response
      else
        // `ResponseCompression` adds Vary only to what it can compress.
        response
          .withContentType(`Content-Type`(mediaTypeOf(asset)))
          .putHeaders(`Content-Encoding`(ContentCoding.br), "Vary" -> "Accept-Encoding")
    }

  private def mediaTypeOf(asset: ShellAsset): MediaType = asset match
    case ShellAsset.AppJs | ShellAsset.BootJs => MediaType.application.javascript
    case ShellAsset.AppCss | ShellAsset.ThemePresetsCss => MediaType.text.css
