package marcel.test

import marcel.runtime.db.FrameworkRows

import cats.effect.{ExitCode, IO, IOApp}
import io.circe.syntax.*

import java.nio.file.{Files, Path}

/** Updates the digests in the file that the only argument names to what [[RowSamples]] stores. */
object GenerateRowSamples extends IOApp:
  def run(arguments: List[String]): IO[ExitCode] = arguments match
    case List(file) =>
      val path = Path.of(file)
      for
        text <- IO.blocking(Files.readString(path))
        before <- IO.fromEither(FrameworkRows.digestsIn(text))
        contents <- RowSamples.contents
        samples = RowSamples.updated(before, RowSamples.digests(contents))
        _ <- IO.blocking(Files.writeString(path, samples.asJson.spaces2SortKeys + "\n"))
      yield ExitCode.Success
    case _ => IO.raiseError(IllegalArgumentException("usage: GenerateRowSamples <file>"))
