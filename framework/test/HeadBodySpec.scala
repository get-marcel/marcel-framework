package marcel.test

import io.circe.Codec
import io.circe.parser.decode
import marcel.core.*
import marcel.runtime.store.*
import munit.FunSuite

import java.time.Instant

class HeadBodySpec extends FunSuite:
  private def event(id: String, name: String = "X"): Event = Event.CommandInvoked(
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId(id)),
    CommandName(name),
    Map.empty,
    None,
    ClientReqId("request")
  )

  private val twoEvents = EventLines.of(List(event("1"), event("2")))

  private def parse(text: String): Either[String, HeadBody] =
    HeadBody.parse(text.getBytes("UTF-8")).left.map(_.getMessage)

  test("HEAD is a line about the log, then a line for each recent event"):
    val text = String(HeadBody(epoch = 3L, segmentsEnd = 40L, twoEvents).toBytes, "UTF-8")
    assertEquals(
      text.linesIterator.toList,
      """{"format":2,"epoch":3,"lastSeq":42,"recentEvents":2}""" :: twoEvents.lines.toList
    )

  test("HEAD ends at its last recent event, or with the segments when it holds none"):
    assertEquals(HeadBody(epoch = 3L, segmentsEnd = 40L, twoEvents).lastSeq, 42L)
    assertEquals(HeadBody(epoch = 3L, segmentsEnd = 40L).lastSeq, 40L)

  test("parse reads back what toBytes stores, a line break and an accent in an event included"):
    val recent = EventLines.of(List(event("1", "first\nsecond"), event("2", "ação \u2028")))
    List(HeadBody(1L, 0L), HeadBody(3L, 40L, twoEvents), HeadBody(3L, 40L, recent)).foreach(body =>
      assertEquals(HeadBody.parse(body.toBytes), Right(body))
    )

  test("parse reads the HEAD of a log from before HEAD had a format"):
    assertEquals(parse("""{"epoch":7,"lastSeq":12}"""), Right(HeadBody(7L, segmentsEnd = 12L)))

  test("a release from before HEAD held events reads only a HEAD without any"):
    final case class OldHeadBody(epoch: Long, lastSeq: Long) derives Codec.AsObject
    def readByOldRelease(body: HeadBody): Option[OldHeadBody] =
      decode[OldHeadBody](String(body.toBytes, "UTF-8")).toOption
    assertEquals(readByOldRelease(HeadBody(3L, 40L)), Some(OldHeadBody(3L, 40L)))
    assertEquals(readByOldRelease(HeadBody(3L, 40L, twoEvents)), None)

  test("parse refuses a format this release does not know, even one with the fields it knows"):
    assertEquals(
      parse("""{"format":3,"epoch":7,"lastSeq":12,"recentEvents":0}"""),
      Left("DecodingFailure at : this release reads log format 2, and S3 has 3")
    )

  test("parse refuses a HEAD without all the events it names"):
    val cut = String(HeadBody(3L, 40L, twoEvents).toBytes, "UTF-8").linesIterator.take(2)
    assertEquals(
      parse(cut.mkString("\n")),
      Left("DecodingFailure at : HEAD names 2 recent events and holds 1")
    )

  test("parse refuses an empty HEAD"):
    assert(parse("").isLeft)

  test("Head.of keeps what the body says under its ETag"):
    val head = Head.of(HeadBody(3L, 40L, twoEvents), "etag")
    assertEquals(head, Head(3L, lastSeq = 42L, "etag", twoEvents))
    assertEquals(head.segmentsEnd, 40L)

  test("byteCount counts UTF-8 bytes and a line break for each line"):
    assertEquals(EventLines(Vector("ação", "b")).byteCount, 9L)
    assertEquals(EventLines.empty.byteCount, 0L)

  test("++ joins the lines in order"):
    assertEquals(EventLines(Vector("a")) ++ EventLines(Vector("b")), EventLines(Vector("a", "b")))

  test("a capacity takes lines up to its events and its bytes, and none past either"):
    val capacity = HeadCapacity(events = 2, bytes = 6L)
    def fits(lines: String*): Boolean = capacity.fits(EventLines(lines.toVector))
    assertEquals(
      List(fits(), fits("ab", "cd"), fits("ab", "cde"), fits("a", "b", "c")),
      List(true, true, false, false)
    )
