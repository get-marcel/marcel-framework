package marcel.runtime.store

import java.io.{BufferedReader, ByteArrayInputStream, ByteArrayOutputStream, InputStreamReader}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.{GZIPInputStream, GZIPOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** How a segment stores its events, one JSON line each. Its key ends in `extension`. */
enum SegmentEncoding(val extension: String):
  /** The only encoding that release 0.0.1 reads. */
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

  def decode(stored: Array[Byte]): SegmentLines =
    val bytes = ByteArrayInputStream(stored)
    val in = this match
      case Plain => bytes
      case Gzip => GZIPInputStream(bytes)
    SegmentLines(BufferedReader(InputStreamReader(in, UTF_8)))

object SegmentEncoding:
  /** The encoding of the segments that commits store. */
  val Newest: SegmentEncoding = Gzip

/** The lines of a stored segment, read as they are needed and only until `close`. */
final class SegmentLines private[store] (reader: BufferedReader)
    extends Iterator[String],
      AutoCloseable:
  private val lines = reader.lines().iterator().asScala.filter(_.nonEmpty)
  def hasNext: Boolean = lines.hasNext
  def next(): String = lines.next()
  def close(): Unit = reader.close()
