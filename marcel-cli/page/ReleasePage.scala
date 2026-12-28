package marcel.cli.page

import com.aayushatharva.brotli4j.Brotli4jLoader
import com.aayushatharva.brotli4j.encoder.Encoder
import marcel.cli.workspace.WorkspaceLayout
import marcel.runtime.publication.ShellAsset

import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

/** The files in `web/` as a build publishes them. */
object ReleasePage:
  private val HighestQuality = 11

  /** Replaces `web/app.js` with `linkedScript`, and every Brotli copy with one of each shell asset
    * that `web/` holds. The server sends the copies to a browser that accepts them.
    */
  def write(workspace: WorkspaceLayout, linkedScript: Path): Either[String, Unit] =
    def web(fileName: String): Path = workspace.resolve(WorkspaceLayout.webFile(fileName))
    try
      Brotli4jLoader.ensureAvailability()
      val script = Files.readString(linkedScript)
      // An old copy would be served in place of the new script.
      ShellAsset.values.foreach(asset => Files.deleteIfExists(web(asset.brotliFileName)))
      workspace.write(WorkspaceLayout.webFile(ShellAsset.AppJs.fileName), script)
      ShellAsset.values
        .filter(asset => Files.isRegularFile(web(asset.fileName)))
        .foreach { asset =>
          val copy = compress(Files.readAllBytes(web(asset.fileName)))
          Files.write(web(asset.brotliFileName), copy)
        }
      Right(())
    catch
      case NonFatal(error) => Left(s"the page could not be written: $error")
      case error: UnsatisfiedLinkError => Left(s"Brotli does not run on this machine: $error")

  private def compress(content: Array[Byte]): Array[Byte] =
    Encoder.compress(content, Encoder.Parameters.create(HighestQuality))
