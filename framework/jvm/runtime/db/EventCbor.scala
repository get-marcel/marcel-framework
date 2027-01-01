package marcel.runtime.db

import marcel.codec.JsonNesting

import io.circe.parser.parse
import io.circe.{Json, JsonNumber, JsonObject}

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID
import scala.annotation.tailrec
import scala.util.Try

/** The names that stored events give by number: those of kinds, entities, fields and commands. */
private[marcel] trait EventNames:
  /** The number of a name that only code chooses. A new name gets one, which it keeps for good.
    * None when it must be written out.
    */
  def numberOf(name: String): Option[Int]

  /** The number of a name that a client can choose, None when it has none. */
  def existingNumberOf(name: String): Option[Int]
  def nameOf(number: Int): String

/** The JSON of an event as CBOR (RFC 8949), from which the same JSON text comes back. Like all text
  * in UTF-8, it holds `?` for half of a surrogate pair.
  */
private[marcel] final class EventCbor(names: EventNames):
  import EventCbor.*

  /** Raises, and may have written a part, when `event` nests deeper than `MaxLevels`. */
  def write(event: Json, out: ByteArrayOutputStream): Unit =
    event.asObject match
      case Some(fields) =>
        writeFields(out, fields, names.numberOf) { (name, value) =>
          (name, value.asObject) match
            case ("data", Some(data)) =>
              writeFields(out, data, names.numberOf)((_, field) => write(out, field, 3))
            case ("args", Some(args)) =>
              writeFields(out, args, names.existingNumberOf)((_, arg) => write(out, arg, 3))
            case _ =>
              value.asString
                .filter(_ => FieldsWithNames(name))
                .flatMap(names.numberOf)
                .fold(write(out, value, 2))(number =>
                  writeTagged(out, NameTag)(writeHead(out, Unsigned, number))
                )
        }
      case None => write(out, event, 1)

  private def writeFields(
      out: ByteArrayOutputStream,
      fields: JsonObject,
      numberOf: String => Option[Int]
  )(writeValue: (String, Json) => Unit): Unit =
    writeHead(out, Fields, fields.size)
    fields.toIterable.foreach { (name, value) =>
      numberOf(name).fold(writeText(out, name))(writeHead(out, Unsigned, _))
      writeValue(name, value)
    }

  // `level` counts the arrays and objects around `json`, and `json` itself.
  private def write(out: ByteArrayOutputStream, json: Json, level: Int): Unit =
    json.fold(
      out.write(Null),
      value => out.write(if value then True else False),
      writeNumber(out, _),
      text =>
        uuidBytes(text).fold(writeText(out, text))(bytes =>
          writeTagged(out, UuidTag)(writeBytes(out, bytes))
        ),
      values =>
        if level > MaxCborLevels then writeJson(out, json, level)
        else
          writeHead(out, Values, values.size)
          values.foreach(write(out, _, level + 1))
      ,
      fields =>
        if level > MaxCborLevels then writeJson(out, json, level)
        else writeFields(out, fields, _ => None)((_, value) => write(out, value, level + 1))
    )

  def read(stored: ByteBuffer): Json =
    val head = stored.get() & 0xff
    head >> 5 match
      case Unsigned => Json.fromLong(argument(stored, head))
      case Negative => Json.fromLong(-1L - argument(stored, head))
      case Text => Json.fromString(readText(stored, head))
      case Values => Json.fromValues(Vector.fill(argument(stored, head).toInt)(read(stored)))
      case Fields =>
        Json.fromFields(Vector.fill(argument(stored, head).toInt)(readName(stored) -> read(stored)))
      case Tag => readTagged(stored, argument(stored, head))
      case Simple => readSimple(stored, head)
      case _ => throw unreadable(head)

  private def readName(stored: ByteBuffer): String =
    val head = stored.get() & 0xff
    head >> 5 match
      case Unsigned => names.nameOf(argument(stored, head).toInt)
      case Text => readText(stored, head)
      case _ => throw unreadable(head)

  private def readTagged(stored: ByteBuffer, tag: Long): Json =
    val head = stored.get() & 0xff
    tag match
      case NameTag => Json.fromString(names.nameOf(argument(stored, head).toInt))
      case UuidTag => Json.fromString(uuidText(readBytes(stored, head)))
      case JsonTag => parse(readText(stored, head)).getOrElse(throw unreadable(head))
      case _ => throw unreadable(head)

private[marcel] object EventCbor:
  /** The most arrays and objects inside each other that an event can have, itself included. */
  val MaxLevels = 1_000

  // Reading and writing CBOR recurse, and a thread has 1 MB of stack.
  private final val MaxCborLevels = 64

  // A client must choose none of them: each new name stays in the file.
  private val FieldsWithNames =
    Set("kind", "entity", "name", "transition", "eventType", "effectType", "jobType")

  private final val Unsigned = 0
  private final val Negative = 1
  private final val Bytes = 2
  private final val Text = 3
  private final val Values = 4
  private final val Fields = 5
  private final val Tag = 6
  private final val Simple = 7

  private final val False = 0xf4
  private final val True = 0xf5
  private final val Null = 0xf6
  private final val Float64 = 0xfb

  // IANA tags, but 25 numbers a row of `event_names`, not earlier text.
  private final val NameTag = 25L
  private final val UuidTag = 37L
  private final val JsonTag = 262L

  private final val UuidLength = 36

  private def unreadable(head: Int): IllegalStateException =
    IllegalStateException(f"an event is stored in no form of this release: 0x$head%02x")

  private def writeHead(out: ByteArrayOutputStream, major: Int, argument: Long): Unit =
    val type5 = major << 5
    if argument < 24 then out.write(type5 | argument.toInt)
    else
      val (size, info) =
        if argument < 0x100L then (1, 24)
        else if argument < 0x10000L then (2, 25)
        else if argument < 0x100000000L then (4, 26)
        else (8, 27)
      out.write(type5 | info)
      writeBigEndian(out, argument, size)

  private def writeBigEndian(out: ByteArrayOutputStream, value: Long, size: Int): Unit =
    out.write(ByteBuffer.allocate(8).putLong(value).array, 8 - size, size)

  private def writeTagged(out: ByteArrayOutputStream, tag: Long)(writeValue: => Unit): Unit =
    writeHead(out, Tag, tag)
    writeValue

  private def writeText(out: ByteArrayOutputStream, text: String): Unit =
    val bytes = text.getBytes(UTF_8)
    writeHead(out, Text, bytes.length)
    out.write(bytes, 0, bytes.length)

  private def writeBytes(out: ByteArrayOutputStream, bytes: Array[Byte]): Unit =
    writeHead(out, Bytes, bytes.length)
    out.write(bytes, 0, bytes.length)

  private def writeJson(out: ByteArrayOutputStream, json: Json, level: Int): Unit =
    if !JsonNesting.isWithin(json, MaxLevels - level + 1) then
      throw IllegalArgumentException(s"an event nests deeper than $MaxLevels levels")
    writeTagged(out, JsonTag)(writeBytes(out, json.noSpaces.getBytes(UTF_8)))

  // CBOR tells 1 from 1.0 but not 1e0, so other spellings stay as text.
  private def writeNumber(out: ByteArrayOutputStream, number: JsonNumber): Unit =
    val text = number.toString
    val double = number.toDouble
    number.toLong.filter(_.toString == text) match
      case Some(long) if long >= 0 => writeHead(out, Unsigned, long)
      case Some(long) => writeHead(out, Negative, -1L - long)
      case None if double.toString == text =>
        out.write(Float64)
        writeBigEndian(out, java.lang.Double.doubleToLongBits(double), 8)
      case None => writeTagged(out, JsonTag)(writeBytes(out, text.getBytes(UTF_8)))

  private def argument(stored: ByteBuffer, head: Int): Long = head & 0x1f match
    case 24 => stored.get() & 0xffL
    case 25 => stored.getShort() & 0xffffL
    case 26 => stored.getInt() & 0xffffffffL
    case 27 => stored.getLong()
    case small if small < 24 => small.toLong
    case _ => throw unreadable(head)

  private def readBytes(stored: ByteBuffer, head: Int): Array[Byte] =
    val bytes = new Array[Byte](argument(stored, head).toInt)
    stored.get(bytes)
    bytes

  private def readText(stored: ByteBuffer, head: Int): String =
    String(readBytes(stored, head), UTF_8)

  private def readSimple(stored: ByteBuffer, head: Int): Json = head match
    case False => Json.False
    case True => Json.True
    case Null => Json.Null
    case Float64 => Json.fromDoubleOrNull(stored.getDouble())
    case _ => throw unreadable(head)

  /** Takes the bytes of the next event out of `stored`, without reading it. */
  def takeEvent(stored: ByteBuffer): ByteBuffer =
    val start = stored.position
    pass(stored, 1)
    stored.slice(start, stored.position - start)

  @tailrec
  private def pass(stored: ByteBuffer, values: Long): Unit =
    if values > 0 then
      val head = stored.get() & 0xff
      val size = argument(stored, head)
      head >> 5 match
        case Bytes | Text =>
          stored.position(stored.position + size.toInt)
          pass(stored, values - 1)
        case Values => pass(stored, values - 1 + size)
        case Fields => pass(stored, values - 1 + 2 * size)
        case Tag => pass(stored, values)
        case _ => pass(stored, values - 1)

  /** What `text` reads as once it is stored. */
  def storedText(text: String): String = String(text.getBytes(UTF_8), UTF_8)

  /** The bytes of a UUID in its usual spelling, in lower case, and None for any other text. */
  def uuidBytes(text: String): Option[Array[Byte]] =
    Option
      .when(text.length == UuidLength && text.charAt(8) == '-')(text)
      .flatMap(text => Try(UUID.fromString(text)).toOption)
      .filter(_.toString == text)
      .map(id =>
        ByteBuffer
          .allocate(16)
          .putLong(id.getMostSignificantBits)
          .putLong(id.getLeastSignificantBits)
          .array
      )

  /** The UUID that [[uuidBytes]] gave `bytes` for. */
  def uuidText(bytes: Array[Byte]): String =
    val stored = ByteBuffer.wrap(bytes)
    UUID(stored.getLong(), stored.getLong()).toString
