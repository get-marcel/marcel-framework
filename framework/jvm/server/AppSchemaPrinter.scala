package marcel.server

import marcel.boot.*
import marcel.schema.*

import cats.effect.{ExitCode, IO, IOApp}
import io.circe.syntax.*

import java.nio.file.{Files, Path}

/** Writes the app's `GET /__marcel/schema` document with no secret bound. It reads the app's
  * declarations only: no event log, no app data.
  */
object AppSchemaPrinter extends IOApp:

  private val UsageExitCode = ExitCode(2)

  def run(args: List[String]): IO[ExitCode] =
    args match
      case List(output) =>
        for
          app <- GeneratedApp.load
          _ <- IO.blocking(Files.writeString(Path.of(output), document(app.opts).asJson.noSpaces))
        yield ExitCode.Success
      case _ =>
        IO.blocking(System.err.println("usage: AppSchemaPrinter <output file>")).as(UsageExitCode)

  /** The `GET /__marcel/schema` document of `opts` with every secret reading `present: false`. */
  def document(opts: RuntimeOptions[?, ?, ?]): SchemaDoc =
    MarcelServer.schemaDoc(opts).withSecretsUnbound
