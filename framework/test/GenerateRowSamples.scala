package marcel.test

import cats.effect.{ExitCode, IO, IOApp}
import io.circe.syntax.*

import java.nio.file.{Files, Path}

/** Writes the digests of the [[RowSamples]] to the file that the only argument names. */
object GenerateRowSamples extends IOApp:
  def run(arguments: List[String]): IO[ExitCode] = arguments match
    case List(file) =>
      RowSamples.contents
        .map(RowSamples.digests(_).asJson.spaces2SortKeys + "\n")
        .flatMap(text => IO.blocking(Files.writeString(Path.of(file), text)))
        .as(ExitCode.Success)
    case _ => IO.raiseError(IllegalArgumentException("usage: GenerateRowSamples <file>"))
