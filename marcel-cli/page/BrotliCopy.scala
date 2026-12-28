package marcel.cli.page

import com.aayushatharva.brotli4j.Brotli4jLoader
import com.aayushatharva.brotli4j.encoder.Encoder
import marcel.runtime.publication.ShellAsset

import java.nio.file.{Files, Path}

/** The Brotli copies the server sends to a browser that accepts them. */
object BrotliCopy:
  // The highest quality: a build compresses once, for every download.
  private val Quality = 11

  /** Writes a copy beside each shell asset in `webDirectory`; an absent asset keeps none. */
  def writeAll(webDirectory: Path): Unit =
    Brotli4jLoader.ensureAvailability()
    ShellAsset.values.foreach { asset =>
      val file = webDirectory.resolve(asset.fileName)
      val copy = webDirectory.resolve(asset.brotliFileName)
      if Files.isRegularFile(file) then
        val _ = Files.write(copy, compress(Files.readAllBytes(file)))
      else
        val _ = Files.deleteIfExists(copy)
    }

  private def compress(content: Array[Byte]): Array[Byte] =
    Encoder.compress(content, Encoder.Parameters.create(Quality))
