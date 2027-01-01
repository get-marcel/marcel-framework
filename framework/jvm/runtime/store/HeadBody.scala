package marcel.runtime.store

import cats.data.NonEmptyVector
import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Codec, Decoder, Json}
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

  def of(events: List[Event]): EventLines = EventLines(events.toVector.map(lineOf))
  def lineOf(event: Event): String = event.asJson.noSpaces
  def parse(bytes: Array[Byte]): EventLines = EventLines(String(bytes, UTF_8).split('\n').toVector)

/** The events one segment stores, the first of them at `firstSeq`. */
final case class SegmentBody(firstSeq: Long, lines: NonEmptyVector[String]):
  def lastSeq: Long = firstSeq + lines.length - 1
  def events: EventLines = EventLines(lines.toVector)

  /** One segment with `earlier`, which end right before `firstSeq`, and these events. */
  def startingWith(earlier: EventLines): SegmentBody =
    SegmentBody(firstSeq - earlier.size, lines.prependVector(earlier.lines))

object SegmentBody:
  def of(logged: LoggedEvents): SegmentBody =
    SegmentBody(logged.firstSeq, logged.events.toNev.map(EventLines.lineOf))

/** What HEAD stores: the log is the segments up to `segmentsEnd`, then `recent`. None of those
  * segments has a newer encoding than `segmentEncoding`, so a release that does not know it must
  * refuse the log.
  */
final case class HeadBody(
    epoch: Long,
    segmentsEnd: Long,
    recent: EventLines,
    segmentEncoding: SegmentEncoding
):
  def lastSeq: Long = segmentsEnd + recent.size

  /** Whether HEAD itself holds `logged`, as the last events of the log. */
  def endsWith(logged: LoggedEvents): Boolean =
    lastSeq == logged.lastSeq && recent.lines.endsWith(SegmentBody.of(logged).events.lines)

  def claimedBy(epoch: Long): HeadBody = copy(epoch = epoch)

  def withRecent(events: EventLines): HeadBody = copy(recent = recent ++ events)

  /** The same log, once a segment in the newest encoding holds the recent events. */
  def inSegments: HeadBody = HeadBody.ofSegments(epoch, lastSeq, SegmentEncoding.Newest)

  /** A JSON line about the log, then the recent events, if there are any, deflated. */
  lazy val toBytes: Array[Byte] =
    val line = HeadBody.headerOf(this).noSpaces.getBytes(UTF_8)
    if recent.isEmpty then line
    else (line :+ HeadBody.LineBreak) ++ HeadBody.deflated(recent.toBytes)

object HeadBody:
  private val LineBreak: Byte = '\n'

  // The versions of the whole log's layout in S3, not only of HEAD.
  private val PlainFormat = 2
  private[store] val GzipFormat = 3

  private final case class PlainHeader(format: Int, epoch: Long, lastSeq: Long, recentEvents: Int)
      derives Codec.AsObject

  // Releases that ignore `format` need a `lastSeq`, and would miss segments.
  private final case class GzipHeader(format: Int, epoch: Long, logEnd: Long, recentEvents: Int)
      derives Codec.AsObject

  private def headerOf(head: HeadBody): Json = head.segmentEncoding match
    case SegmentEncoding.Plain =>
      PlainHeader(PlainFormat, head.epoch, head.lastSeq, head.recent.size).asJson
    case SegmentEncoding.Gzip =>
      GzipHeader(GzipFormat, head.epoch, head.lastSeq, head.recent.size).asJson

  private final case class UnversionedHead(epoch: Long, lastSeq: Long) derives Codec.AsObject

  private final case class HeadFormat(format: Option[Int]) derives Codec.AsObject

  private def deflated(bytes: Array[Byte]): Array[Byte] =
    val out = ByteArrayOutputStream()
    Using.resource(DeflaterOutputStream(out))(_.write(bytes))
    out.toByteArray

  private def inflated(bytes: Array[Byte]): Either[Throwable, Array[Byte]] =
    Using(InflaterInputStream(ByteArrayInputStream(bytes)))(_.readAllBytes()).toEither

  private def decoded[A: Decoder](header: String): Either[UnusableHead, A] =
    decode[A](header).left.map(UnusableHead.Malformed(_))

  def ofSegments(epoch: Long, segmentsEnd: Long, encoding: SegmentEncoding): HeadBody =
    HeadBody(epoch, segmentsEnd, EventLines.empty, encoding)

  def parse(bytes: Array[Byte]): Either[UnusableHead, HeadBody] =
    val (line, rest) = bytes.span(_ != LineBreak)
    val header = String(line, UTF_8)
    decoded[HeadFormat](header).flatMap(_.format match
      case None =>
        decoded[UnversionedHead](header)
          .map(old => ofSegments(old.epoch, old.lastSeq, SegmentEncoding.Plain))
      case Some(PlainFormat) =>
        decoded[PlainHeader](header).flatMap(about =>
          withStoredEvents(about.epoch, about.lastSeq, about.recentEvents, SegmentEncoding.Plain)(
            rest
          )
        )
      case Some(GzipFormat) =>
        decoded[GzipHeader](header).flatMap(about =>
          withStoredEvents(about.epoch, about.logEnd, about.recentEvents, SegmentEncoding.Gzip)(
            rest
          )
        )
      case Some(unknown) => Left(UnusableHead.UnknownFormat(unknown)))

  private def withStoredEvents(
      epoch: Long,
      lastSeq: Long,
      recentEvents: Int,
      encoding: SegmentEncoding
  )(afterHeader: Array[Byte]): Either[UnusableHead, HeadBody] =
    for
      recent <-
        if afterHeader.isEmpty then Right(EventLines.empty)
        else inflated(afterHeader.tail).bimap(UnusableHead.Malformed(_), EventLines.parse)
      _ <- Either.cond(
        recentEvents == recent.size,
        (),
        UnusableHead.EventCountMismatch(recentEvents, recent.size)
      )
      _ <- Either.cond(
        lastSeq >= recent.size,
        (),
        UnusableHead.EndsBeforeItsEvents(lastSeq, recent.size)
      )
    yield HeadBody(epoch, lastSeq - recent.size, recent, encoding)

/** Why this release cannot use the HEAD that S3 has. */
enum UnusableHead:
  case UnknownFormat(format: Int)

  case EventCountMismatch(named: Int, held: Int)

  case EndsBeforeItsEvents(lastSeq: Long, held: Int)

  case Malformed(error: Throwable)

  def cause: Option[Throwable] = this match
    case Malformed(error) => Some(error)
    case UnknownFormat(_) | EventCountMismatch(_, _) | EndsBeforeItsEvents(_, _) => None

  override def toString: String = this match
    case UnknownFormat(format) =>
      s"this release reads log formats up to ${HeadBody.GzipFormat}, and S3 has $format"
    case EventCountMismatch(named, held) => s"it names $named recent events and holds $held"
    case EndsBeforeItsEvents(lastSeq, held) => s"it ends at seq $lastSeq and holds $held events"
    case Malformed(error) => s"it does not decode: $error"

final class UnusableHeadException(key: String, val reason: UnusableHead)
    extends IllegalStateException(
      s"[s3-event-log] cannot use $key: $reason",
      reason.cause.orNull
    )

/** HEAD as one version of its S3 object, which `etag` names. */
final case class Head(body: HeadBody, etag: String):
  export body.{epoch, lastSeq, recent, segmentEncoding, segmentsEnd}

/** How much HEAD may hold. With zero of either, every commit stores a segment. */
final case class HeadCapacity(events: Int, bytes: Int):
  require(events >= 0, s"events ($events) must be >= 0")
  require(bytes >= 0, s"bytes ($bytes) must be >= 0")

  def fits(head: HeadBody): Boolean = head.recent.size <= events && head.toBytes.length <= bytes

object HeadCapacity:
  val Default: HeadCapacity = HeadCapacity(events = 32, bytes = 1024)
