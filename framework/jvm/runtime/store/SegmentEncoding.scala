package marcel.runtime.store

import java.io.{BufferedReader, ByteArrayInputStream, ByteArrayOutputStream, InputStreamReader}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.{GZIPInputStream, GZIPOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** How a segment stores its events, one JSON line each. Its key ends in `extension`. */
enum SegmentEncoding(val extension: String):
  /** What release 0.0.1 and earlier ones store. */
  case Plain extends SegmentEncoding("ndjson")

  case Gzip extends SegmentEncoding("ndjson.gz")

  def encode(lines: Iterator[String]): Array[Byte] =
    val stored = ByteArrayOutputStream()
    val out = this match
      case Plain => stored
      case Gzip => GZIPOutputStream(stored)
    Using.resource(out)(_ =>
      lines.zipWithIndex.foreach { (line, index) =>
        if index > 0 then out.write('\n')
        out.write(line.getBytes(UTF_8))
      }
    )
    stored.toByteArray

  /** The lines of a stored segment, read as they are needed. */
  def decode(stored: Array[Byte]): Iterator[String] =
    val bytes = ByteArrayInputStream(stored)
    val in = this match
      case Plain => bytes
      case Gzip => GZIPInputStream(bytes)
    BufferedReader(InputStreamReader(in, UTF_8)).lines().iterator().asScala.filter(_.nonEmpty)
