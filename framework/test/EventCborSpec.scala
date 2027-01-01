package marcel.test

import marcel.runtime.db.{EventCbor, EventNames}

import io.circe.Json
import io.circe.parser.parse
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import scala.collection.mutable

class EventCborSpec extends ScalaCheckSuite:

  private final class KnownNames(isFull: Boolean = false, initial: List[String] = Nil)
      extends EventNames:
    val names: mutable.ArrayBuffer[String] = mutable.ArrayBuffer.from(initial)
    def numberOf(name: String): Option[Int] =
      if isFull then None
      else
        if !names.contains(name) then names += name
        existingNumberOf(name)
    def existingNumberOf(name: String): Option[Int] =
      Option(names.indexOf(name)).filter(_ >= 0)
    def nameOf(number: Int): String = names(number)

  private def json(text: String): Json = parse(text).fold(throw _, identity)

  private def stored(event: Json, names: EventNames): Array[Byte] =
    val out = ByteArrayOutputStream()
    EventCbor(names).write(event, out)
    out.toByteArray

  private def assertRoundTrip(text: String, names: EventNames = KnownNames()): Unit =
    val event = json(text)
    val read = EventCbor(names).read(ByteBuffer.wrap(stored(event, names)))
    assertEquals(read.noSpaces, event.noSpaces)
    assertEquals(read, event)

  private val uuid = "01a1c1fe-e00a-7b02-8b2a-18b026f5b4cb"

  test("numbers keep their text"):
    List(
      "0",
      "23",
      "24",
      "255",
      "256",
      "65535",
      "65536",
      "4294967295",
      "4294967296",
      "-1",
      "-24",
      "-25",
      "-0",
      "-0.0",
      "1.0",
      "1",
      "1.50",
      "0.1",
      "1e3",
      "1E+400",
      "1.0E10",
      "9223372036854775807",
      "-9223372036854775808",
      "9223372036854775808",
      "3.141592653589793238462643383279"
    ).foreach(number => assertRoundTrip(s"""{"data":{"n":$number}}"""))

  test("text keeps its case, and only a UUID in lower case takes 16 bytes"):
    List(
      "",
      uuid,
      uuid.toUpperCase,
      uuid.replace('-', '_'),
      uuid.updated(35, 'g'),
      "0-1a1c1f-e00a-7b02-8b2a-18b026f5b4cb",
      "00000000-0000-0000-0000-000000000000",
      "ffffffff-ffff-ffff-ffff-ffffffffffff",
      "a" * 300,
      "São João 🎉",
      "\\u0000\\n\\\""
    ).foreach(text => assertRoundTrip(s"""{"ref":"$text"}"""))
    assertEquals(stored(json(s"""{"ref":"$uuid"}"""), KnownNames()).length, 21)

  test("names of code take a number, and keys and values of app data do not"):
    val names = KnownNames()
    val event =
      """{"kind":"entity.created","entity":"task","data":{"title":"task","byUser":{"ana":1}},
        |"payload":{"kind":"note"}}""".stripMargin
    assertRoundTrip(event, names)
    assertEquals(
      names.names.toList,
      List("kind", "entity.created", "entity", "task", "data", "title", "byUser", "payload")
    )

  test("an argument takes the number of a name that has one, and never a new one"):
    val names = KnownNames(initial = List("args", "title"))
    val event = json("""{"args":{"title":"a","other":{"title":"b"}}}""")
    assertRoundTrip(event.noSpaces, names)
    assertEquals(names.names.toList, List("args", "title"))
    // One byte for "args" and the first "title", and six for the second "title".
    assertEquals(stored(event, names).length, 21)

  test("half of a surrogate pair reads back as it does from a JSON file"):
    val event = Json.obj("args" -> Json.obj("a\ud800" -> Json.fromString("\udc00b")))
    val names = KnownNames()
    val read = EventCbor(names).read(ByteBuffer.wrap(stored(event, names)))
    assertEquals(read.noSpaces, """{"args":{"a?":"?b"}}""")
    assertEquals(EventCbor.storedText("a\ud800"), "a?")

  test("an event keeps its names when they get no number"):
    assertRoundTrip("""{"kind":"a","entity":"b","data":{"c":"d"},"name":1}""", KnownNames(true))

  test("an event nests up to the limit on the stack of an app, and not beyond it"):
    def events(levels: Int): List[Json] =
      List(nestedArrays(_), nestedObjects(_)).flatMap { nested =>
        nested(levels) :: List("args", "data").map(name => Json.obj(name -> nested(levels - 1)))
      }
    onAppStack(events(EventCbor.MaxLevels).foreach { event =>
      val names = KnownNames()
      val read = EventCbor(names).read(ByteBuffer.wrap(stored(event, names)))
      assertEquals(read.noSpaces, event.noSpaces)
    })
    (events(EventCbor.MaxLevels + 1) ++ events(1_000_000)).foreach(event =>
      intercept[IllegalArgumentException](stored(event, KnownNames()))
    )

  test("each event is taken whole out of a block"):
    val names = KnownNames()
    val events = List(
      s"""{"id":"$uuid","data":{"n":[1,-2,1.5,1e3,null,true],"text":"${"a" * 300}","o":{}}}""",
      "{}",
      """{"args":{"a":[[],[{"b":"c"}]]}}"""
    ).map(json)
    val block = ByteBuffer.wrap(events.map(stored(_, names)).toArray.flatten)
    val taken = events.map(_ => EventCbor.takeEvent(block))
    assertEquals(block.remaining, 0)
    assertEquals(taken.map(EventCbor(names).read(_)), events)

  test("bytes of another form are refused"):
    List(0x40, 0x1c, 0xf7, 0xc0).foreach(first =>
      intercept[IllegalStateException](
        EventCbor(KnownNames()).read(ByteBuffer.wrap(Array(first.toByte, 0.toByte)))
      )
    )

  private val leaf: Gen[Json] = Gen.oneOf(
    Gen.const(Json.Null),
    Gen.oneOf(true, false).map(Json.fromBoolean),
    Gen.long.map(Json.fromLong),
    Gen.double.map(Json.fromDoubleOrNull),
    Gen.asciiStr.map(Json.fromString),
    Gen.uuid.map(id => Json.fromString(id.toString))
  )

  private def nested(depth: Int): Gen[Json] =
    if depth == 0 then leaf
    else
      Gen.oneOf(
        leaf,
        Gen.listOfN(3, nested(depth - 1)).map(Json.fromValues),
        objectOf(Gen.alphaNumStr, depth - 1)
      )

  private def objectOf(key: Gen[String], depth: Int): Gen[Json] =
    Gen.listOfN(4, Gen.zip(key, nested(depth))).map(Json.fromFields)

  private val fields = Gen.oneOf("kind", "entity", "name", "data", "args", "ref", "payload")

  property("any JSON comes back as the same text"):
    forAll(objectOf(fields, 3))(event => assertRoundTrip(event.noSpaces))
