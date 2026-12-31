package marcel.runtime.store

import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Codec, DecodingFailure, Error}
import marcel.codec.Codecs.given
import marcel.core.Event

import java.nio.charset.StandardCharsets.UTF_8

/** Consecutive events as S3 stores them, one JSON line each. */
final case class EventLines(lines: Vector[String]):
  def size: Int = lines.size
  def isEmpty: Boolean = lines.isEmpty

  /** The bytes these lines take, counting a line break for each. */
  lazy val byteCount: Long = lines.foldMap(_.getBytes(UTF_8).length + 1L)

  def ++(later: EventLines): EventLines = EventLines(lines ++ later.lines)
  def toBytes: Array[Byte] = lines.mkString("\n").getBytes(UTF_8)

object EventLines:
  val empty: EventLines = EventLines(Vector.empty)

  def of(events: List[Event]): EventLines = EventLines(events.toVector.map(_.asJson.noSpaces))

/** What HEAD stores: the log is the segments up to `segmentsEnd`, then `recent`. */
final case class HeadBody(epoch: Long, segmentsEnd: Long, recent: EventLines = EventLines.empty):
  def lastSeq: Long = segmentsEnd + recent.size

  /** A JSON line about the log, then the recent events. A release from before HEAD held events
    * reads the line alone, so it can take the app back until a commit adds one.
    */
  def toBytes: Array[Byte] =
    val header = HeadBody.Header(HeadBody.Format, epoch, lastSeq, recent.size)
    EventLines(header.asJson.noSpaces +: recent.lines).toBytes

object HeadBody:
  /** The version of the whole log's layout in S3, so a release refuses one it does not know. */
  private val Format = 2

  private final case class Header(format: Int, epoch: Long, lastSeq: Long, recentEvents: Int)
      derives Codec.AsObject

  // Logs from before HEAD had a format.
  private final case class UnversionedHead(epoch: Long, lastSeq: Long) derives Codec.AsObject

  private final case class HeadFormat(format: Option[Int]) derives Codec.AsObject

  def parse(bytes: Array[Byte]): Either[Error, HeadBody] =
    val lines = String(bytes, UTF_8).split('\n').toVector
    val recent = EventLines(lines.drop(1))
    decode[HeadFormat](lines.head).flatMap(_.format match
      case None => decode[UnversionedHead](lines.head).map(old => HeadBody(old.epoch, old.lastSeq))
      case Some(Format) =>
        decode[Header](lines.head).flatMap(header =>
          Either.cond(
            header.recentEvents == recent.size,
            HeadBody(header.epoch, header.lastSeq - recent.size, recent),
            DecodingFailure(
              s"HEAD names ${header.recentEvents} recent events and holds ${recent.size}",
              Nil
            )
          )
        )
      case Some(other) =>
        Left(DecodingFailure(s"this release reads log format $Format, and S3 has $other", Nil)))

/** HEAD as one version of its S3 object, which `etag` names. */
final case class Head(
    epoch: Long,
    lastSeq: Long,
    etag: String,
    recent: EventLines = EventLines.empty
):
  def segmentsEnd: Long = lastSeq - recent.size

object Head:
  def of(body: HeadBody, etag: String): Head = Head(body.epoch, body.lastSeq, etag, body.recent)

/** How much HEAD may hold. A commit that would take it past either stores a segment instead. */
final case class HeadCapacity(events: Int, bytes: Long):
  def fits(recent: EventLines): Boolean = recent.size <= events && recent.byteCount <= bytes

object HeadCapacity:
  // Each commit sends HEAD whole, so this bounds what a small one uploads.
  val Default: HeadCapacity = HeadCapacity(events = 32, bytes = 16L * 1024)
