package marcel.test

import io.circe.{Codec, ParsingFailure}
import io.circe.parser.decode
import marcel.core.*
import marcel.runtime.store.*
import munit.FunSuite

import java.io.{ByteArrayInputStream, EOFException}
import java.time.Instant
import java.util.zip.InflaterInputStream

class HeadBodySpec extends FunSuite:
  private def event(id: String, name: String = "X"): Event = Event.CommandInvoked(
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId(id)),
    CommandName(name),
    Map.empty,
    None,
    ClientReqId("request")
  )

  private val twoEvents = EventLines.of(List(event("1"), event("2")))

  private def parse(text: String): Either[UnusableHead, HeadBody] =
    HeadBody.parse(text.getBytes("UTF-8"))

  test("HEAD is a line about the log, then the recent events, deflated"):
    val bytes = HeadBody(epoch = 3L, segmentsEnd = 40L, twoEvents).toBytes
    val line = """{"format":2,"epoch":3,"lastSeq":42,"recentEvents":2}"""
    val (stored, events) = bytes.splitAt(line.length + 1)
    assertEquals(String(stored, "UTF-8"), s"$line\n")
    val inflated = InflaterInputStream(ByteArrayInputStream(events)).readAllBytes()
    assertEquals(String(inflated, "UTF-8").linesIterator.toVector, twoEvents.lines)

  test("HEAD ends at its last recent event, or with the segments when it holds none"):
    assertEquals(HeadBody(epoch = 3L, segmentsEnd = 40L, twoEvents).lastSeq, 42L)
    assertEquals(HeadBody.ofSegments(epoch = 3L, segmentsEnd = 40L).lastSeq, 40L)

  test("parse reads back what toBytes stores, a line break and an accent in an event included"):
    val recent = EventLines.of(List(event("1", "first\nsecond"), event("2", "ação \u2028")))
    List(HeadBody.ofSegments(1L, 0L), HeadBody(3L, 40L, twoEvents), HeadBody(3L, 40L, recent))
      .foreach(body => assertEquals(HeadBody.parse(body.toBytes), Right(body)))

  test("parse reads the HEAD of a log from before HEAD had a format"):
    assertEquals(
      parse("""{"epoch":7,"lastSeq":12}"""),
      Right(HeadBody.ofSegments(7L, segmentsEnd = 12L))
    )

  test("a release from before HEAD held events reads only a HEAD without any"):
    final case class OldHeadBody(epoch: Long, lastSeq: Long) derives Codec.AsObject
    def readByOldRelease(body: HeadBody): Option[OldHeadBody] =
      decode[OldHeadBody](String(body.toBytes, "UTF-8")).toOption
    assertEquals(readByOldRelease(HeadBody.ofSegments(3L, 40L)), Some(OldHeadBody(3L, 40L)))
    assertEquals(readByOldRelease(HeadBody(3L, 40L, twoEvents)), None)

  test("parse refuses a format this release does not know, even one with the fields it knows"):
    assertEquals(
      parse("""{"format":3,"epoch":7,"lastSeq":12,"recentEvents":0}"""),
      Left(UnusableHead.UnknownFormat(3))
    )

  test("parse refuses a HEAD whose events were cut or do not match its line"):
    val stored = HeadBody(3L, 40L, twoEvents).toBytes
    HeadBody.parse(stored.dropRight(9)) match
      case Left(UnusableHead.Malformed(_: EOFException)) => ()
      case other => fail(s"a cut HEAD parsed as $other")
    assertEquals(
      HeadBody.parse(stored.takeWhile(_ != '\n')),
      Left(UnusableHead.EventCountMismatch(named = 2, held = 0))
    )
    val oneMore = String(stored, "ISO-8859-1").replace("\"recentEvents\":2", "\"recentEvents\":3")
    assertEquals(
      HeadBody.parse(oneMore.getBytes("ISO-8859-1")),
      Left(UnusableHead.EventCountMismatch(named = 3, held = 2))
    )

  test("parse refuses an empty HEAD"):
    parse("") match
      case Left(UnusableHead.Malformed(_: ParsingFailure)) => ()
      case other => fail(s"an empty HEAD parsed as $other")

  test("UnusableHead says what an operator reads, and keeps the cause of a decoding failure"):
    val cut = EOFException("cut")
    val reasons = List(
      UnusableHead.UnknownFormat(3) -> "this release reads log format 2, and S3 has 3",
      UnusableHead.EventCountMismatch(3, 2) -> "it names 3 recent events and holds 2",
      UnusableHead.EndsBeforeItsEvents(1L, 2) -> "it ends at seq 1 and holds 2 events",
      UnusableHead.Malformed(cut) -> "it does not decode: java.io.EOFException: cut"
    )
    assertEquals(reasons.map((reason, _) => reason.toString), reasons.map((_, text) => text))
    assertEquals(reasons.flatMap((reason, _) => reason.cause), List(cut))

  test("parse refuses a HEAD that holds more events than its log"):
    val stored = String(HeadBody(3L, 0L, twoEvents).toBytes, "ISO-8859-1")
    val shorter = stored.replace("\"lastSeq\":2", "\"lastSeq\":1")
    assertEquals(
      HeadBody.parse(shorter.getBytes("ISO-8859-1")),
      Left(UnusableHead.EndsBeforeItsEvents(lastSeq = 1L, held = 2))
    )

  test("a claim and a new segment keep where the log ends, and a commit moves it"):
    val body = HeadBody(3L, segmentsEnd = 40L, twoEvents)
    val added = EventLines.of(List(event("3")))
    assertEquals(body.claimedBy(4L), HeadBody(4L, 40L, twoEvents))
    assertEquals(body.inSegments, HeadBody(3L, 42L, EventLines.empty))
    assertEquals(body.withRecent(added), HeadBody(3L, 40L, twoEvents ++ added))
    assertEquals(body.withRecent(added).lastSeq, 43L)

  test("HEAD ends with a commit only while it holds all of its events, as the last ones"):
    val body = HeadBody(3L, segmentsEnd = 40L, twoEvents)
    assert(body.endsWith(logged(41L, List(event("1"), event("2")))))
    assert(body.endsWith(logged(42L, List(event("2")))))
    assert(!body.endsWith(logged(41L, List(event("1")))))
    assert(!body.endsWith(logged(41L, List(event("1"), event("3")))))
    assert(!body.endsWith(logged(40L, List(event("0"), event("1"), event("2")))))
    assert(!body.inSegments.endsWith(logged(42L, List(event("2")))))

  test("a segment ends at its last event, and takes earlier events before its own"):
    val own = SegmentBody.of(logged(43L, List(event("3"), event("4"))))
    assertEquals((own.firstSeq, own.lastSeq), (43L, 44L))
    assertEquals(own.events, EventLines.of(List(event("3"), event("4"))))
    assertEquals(
      own.startingWith(twoEvents),
      SegmentBody.of(logged(41L, List("1", "2", "3", "4").map(event(_))))
    )

  test("byteCount counts UTF-8 bytes and a line break for each line"):
    assertEquals(EventLines(Vector("ação", "b")).byteCount, 9L)
    assertEquals(EventLines.empty.byteCount, 0L)

  test("++ joins the lines in order"):
    assertEquals(EventLines(Vector("a")) ++ EventLines(Vector("b")), EventLines(Vector("a", "b")))

  test("HEAD takes events up to its capacity, in events and in stored bytes"):
    val head = HeadBody(1L, segmentsEnd = 0L, twoEvents)
    val size = head.toBytes.length
    assert(HeadCapacity(events = 2, bytes = size).fits(head))
    assert(!HeadCapacity(events = 1, bytes = size).fits(head))
    assert(!HeadCapacity(events = 2, bytes = size - 1).fits(head))
