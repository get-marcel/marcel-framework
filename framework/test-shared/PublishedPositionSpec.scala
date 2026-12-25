package marcel.test

import io.circe.parser.decode
import io.circe.syntax.*
import marcel.sync.*
import munit.FunSuite

class PublishedPositionSpec extends FunSuite:
  test("publication order is independent of the durable cursor and scoped to one incarnation"):
    val first = decode[PublishedPosition](
      """{"incarnation":"runtime-a","revision":"9007199254740992"}"""
    ).toOption.get
    val next = first.copy(revision = first.revision.next)
    assertEquals(PublishedPosition.compare(first, next), Some(-1))
    assertEquals(PublishedPosition.compare(next, first), Some(1))
    assertEquals(PublishedPosition.compare(first, first), Some(0))
    assertEquals(PublishedPosition.compare(first, next.copy(incarnation = "runtime-b")), None)

  test("revision codecs preserve values beyond JavaScript integer precision"):
    val position = decode[PublishedPosition](
      """{"incarnation":"runtime-a","revision":"9007199254740993"}"""
    ).toOption.get
    val encoded = position.asJson
    assertEquals(encoded.hcursor.get[String]("revision"), Right("9007199254740993"))
    assertEquals(decode[PublishedPosition](encoded.noSpaces), Right(position))
    assert(decode[PublishedPosition]("""{"incarnation":"runtime-a","revision":"-1"}""").isLeft)

  test("unsigned revision scalar rejects invalid wire formats at position ingress"):
    for value <- List("-1", "+1", "", "1.5", "1e3", " 1") do
      assert(
        decode[PublishedPosition](s"""{"incarnation":"runtime-a","revision":"$value"}""").isLeft
      )
    val revision = decode[PublishedRevision]("\"9007199254740993\"").toOption.get
    assertEquals(revision.next.asJson, io.circe.Json.fromString("9007199254740994"))
    assertEquals(revision.compare(revision.next), -1)
