package marcel.cli.page

import com.aayushatharva.brotli4j.Brotli4jLoader
import com.aayushatharva.brotli4j.encoder.Encoder
import marcel.runtime.publication.ShellAsset

import java.nio.file.{Files, Path}

/** The Brotli copies the server sends to a browser that accepts them. */
object BrotliCopy:
  private val HighestQuality = 11

  /** Call it before an asset in `webDirectory` changes, or its old copy is served instead. */
  def deleteAll(webDirectory: Path): Unit =
    ShellAsset.values.foreach(asset =>
      Files.deleteIfExists(webDirectory.resolve(asset.brotliFileName))
    )

  /** Writes a copy beside each shell asset in `webDirectory`; an absent asset keeps none. */
  def writeAll(webDirectory: Path): Unit =
    deleteAll(webDirectory)
    Brotli4jLoader.ensureAvailability()
    for
      asset <- ShellAsset.values
      file = webDirectory.resolve(asset.fileName)
      if Files.isRegularFile(file)
    do
      val _ = Files.write(
        webDirectory.resolve(asset.brotliFileName),
        compress(Files.readAllBytes(file))
      )

  private def compress(content: Array[Byte]): Array[Byte] =
    Encoder.compress(content, Encoder.Parameters.create(HighestQuality))
