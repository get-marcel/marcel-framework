package marcel.cli.cloud

import cats.syntax.all.*
import io.circe.Codec
import io.circe.parser.decode
import io.circe.syntax.*

import java.io.IOException
import java.nio.file.{Files, NoSuchFileException, Path}

/** The file in an app's folder that says which app of Marcel Cloud it is. People commit it. */
final class CloudAppStore(workspace: Path):
  import CloudAppStore.*

  val file: Path = workspace.resolve(FileName)

  /** None when the folder was never prepared for Marcel Cloud. */
  def read(): Either[CloudFailure, Option[CloudAppSlug]] =
    try
      decode[Content](Files.readString(file)).bimap(_ => CloudFailure.BadAppFile(file), _.app.some)
    catch
      case _: NoSuchFileException => Right(None)
      case error: IOException => Left(CloudFailure.InaccessibleAppFile(file, error.toString))

  /** Finds out whether `write` can create the file, without creating it. */
  def checkWritable(): Either[CloudFailure, Unit] =
    try Right(Files.delete(Files.createTempFile(workspace, "marcel-cloud", ".tmp")))
    catch case error: IOException => Left(CloudFailure.InaccessibleAppFile(file, error.toString))

  def write(app: CloudAppSlug): Either[CloudFailure, Unit] =
    try Right(Files.writeString(file, s"${Content(app).asJson.spaces2}\n"): Unit)
    catch case error: IOException => Left(CloudFailure.InaccessibleAppFile(file, error.toString))

object CloudAppStore:
  private val FileName = "marcel-cloud.json"

  private final case class Content(app: CloudAppSlug) derives Codec.AsObject
