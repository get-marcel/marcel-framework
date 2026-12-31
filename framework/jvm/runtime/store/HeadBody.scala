package marcel.runtime.store

import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Codec, DecodingFailure, Error, ParsingFailure}
import marcel.codec.Codecs.given
import marcel.core.Event

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.{DeflaterOutputStream, InflaterInputStream}
import scala.util.Using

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
  def parse(bytes: Array[Byte]): EventLines = EventLines(String(bytes, UTF_8).split('\n').toVector)

/** What HEAD stores: the log is the segments up to `segmentsEnd`, then `recent`. */
final case class HeadBody(epoch: Long, segmentsEnd: Long, recent: EventLines):
  def lastSeq: Long = segmentsEnd + recent.size

  def claimedBy(epoch: Long): HeadBody = copy(epoch = epoch)

  def withRecent(events: EventLines): HeadBody = copy(recent = recent ++ events)

  /** The same log, once a segment holds the recent events. */
  def inSegments: HeadBody = HeadBody.ofSegments(epoch, lastSeq)

  /** A JSON line about the log, then the recent events, if there are any, deflated. */
  lazy val toBytes: Array[Byte] =
    val header = HeadBody.Header(HeadBody.Format, epoch, lastSeq, recent.size)
    val line = header.asJson.noSpaces.getBytes(UTF_8)
    if recent.isEmpty then line
    else (line :+ HeadBody.LineBreak) ++ HeadBody.deflated(recent.toBytes)

object HeadBody:
  private val LineBreak: Byte = '\n'

  // The version of the whole log's layout in S3, not only of HEAD.
  private val Format = 2

  private final case class Header(format: Int, epoch: Long, lastSeq: Long, recentEvents: Int)
      derives Codec.AsObject

  // Logs from before HEAD had a format.
  private final case class UnversionedHead(epoch: Long, lastSeq: Long) derives Codec.AsObject

  private final case class HeadFormat(format: Option[Int]) derives Codec.AsObject

  private def deflated(bytes: Array[Byte]): Array[Byte] =
    val out = ByteArrayOutputStream()
    Using.resource(DeflaterOutputStream(out))(_.write(bytes))
    out.toByteArray

  private def inflated(bytes: Array[Byte]): Either[Error, Array[Byte]] =
    Using(InflaterInputStream(ByteArrayInputStream(bytes)))(_.readAllBytes()).toEither.left
      .map(error => ParsingFailure(s"HEAD's recent events do not inflate: $error", error))

  def ofSegments(epoch: Long, segmentsEnd: Long): HeadBody =
    HeadBody(epoch, segmentsEnd, EventLines.empty)

  def parse(bytes: Array[Byte]): Either[Error, HeadBody] =
    val (line, rest) = bytes.span(_ != LineBreak)
    val header = String(line, UTF_8)
    decode[HeadFormat](header).flatMap(_.format match
      case None => decode[UnversionedHead](header).map(old => ofSegments(old.epoch, old.lastSeq))
      case Some(Format) =>
        for
          about <- decode[Header](header)
          recent <-
            if rest.isEmpty then Right(EventLines.empty)
            else inflated(rest.tail).map(EventLines.parse)
          _ <- Either.cond(
            about.recentEvents == recent.size,
            (),
            DecodingFailure(
              s"HEAD names ${about.recentEvents} recent events and holds ${recent.size}",
              Nil
            )
          )
          _ <- Either.cond(
            about.lastSeq >= recent.size,
            (),
            DecodingFailure(
              s"HEAD ends at seq ${about.lastSeq} and holds ${recent.size} events",
              Nil
            )
          )
        yield HeadBody(about.epoch, about.lastSeq - recent.size, recent)
      case Some(other) =>
        Left(DecodingFailure(s"this release reads log format $Format, and S3 has $other", Nil)))

/** HEAD as one version of its S3 object, which `etag` names. */
final case class Head(body: HeadBody, etag: String):
  export body.{epoch, lastSeq, recent, segmentsEnd}

/** How much HEAD may hold. With zero of either, every commit stores a segment. */
final case class HeadCapacity(events: Int, bytes: Int):
  require(events >= 0, s"events ($events) must be >= 0")
  require(bytes >= 0, s"bytes ($bytes) must be >= 0")

  def fits(head: HeadBody): Boolean = head.recent.size <= events && head.toBytes.length <= bytes

object HeadCapacity:
  // Tigris answers a PUT of up to 1 KB in half the time of a larger one.
  val Default: HeadCapacity = HeadCapacity(events = 32, bytes = 1024)
