package marcel.runtime.db

import io.circe.{Json, JsonNumber, JsonObject}

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8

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

  def write(event: Json, out: ByteArrayOutputStream): Unit =
    event.asObject match
      case Some(fields) =>
        writeFields(out, fields, names.numberOf) { (name, value) =>
          (name, value.asObject) match
            case ("data", Some(data)) =>
              writeFields(out, data, names.numberOf)((_, field) => write(out, field))
            case ("args", Some(args)) =>
              writeFields(out, args, names.existingNumberOf)((_, arg) => write(out, arg))
            case _ =>
              value.asString
                .filter(_ => FieldsWithNames(name))
                .flatMap(names.numberOf)
                .fold(write(out, value))(number =>
                  writeTagged(out, NameTag)(writeHead(out, Unsigned, number))
                )
        }
      case None => write(out, event)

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

  private def write(out: ByteArrayOutputStream, json: Json): Unit =
    json.fold(
      out.write(Null),
      value => out.write(if value then True else False),
      writeNumber(out, _),
      text =>
        uuidBytes(text).fold(writeText(out, text))(bytes =>
          writeTagged(out, UuidTag)(writeBytes(out, bytes))
        ),
      values =>
        writeHead(out, Values, values.size)
        values.foreach(write(out, _))
      ,
      fields => writeFields(out, fields, _ => None)((_, value) => write(out, value))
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
      case JsonTag =>
        val text = String(readBytes(stored, head), UTF_8)
        Json.fromJsonNumber(JsonNumber.fromString(text).getOrElse(throw unreadable(head)))
      case _ => throw unreadable(head)

private[marcel] object EventCbor:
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

  // Tags of the IANA registry: stringref, UUID and embedded JSON.
  private final val NameTag = 25L
  private final val UuidTag = 37L
  private final val JsonTag = 262L

  private final val UuidLength = 36
  private val HexDigits = "0123456789abcdef".toCharArray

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
    var shift = 8 * (size - 1)
    while shift >= 0 do
      out.write((value >>> shift).toInt)
      shift -= 8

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

  private def isDash(index: Int): Boolean =
    index == 8 || index == 13 || index == 18 || index == 23

  /** What `text` reads as once it is stored. */
  def storedText(text: String): String = String(text.getBytes(UTF_8), UTF_8)

  /** The bytes of a UUID in its usual spelling, in lower case, and None for any other text. */
  def uuidBytes(text: String): Option[Array[Byte]] =
    if text.length != UuidLength || text.charAt(8) != '-' then None
    else
      val bytes = new Array[Byte](16)
      var index = 0
      var size = 0
      var isUuid = true
      while isUuid && index < UuidLength do
        if isDash(index) then
          isUuid = text.charAt(index) == '-'
          index += 1
        else
          val high = hexValue(text.charAt(index))
          val low = hexValue(text.charAt(index + 1))
          isUuid = high >= 0 && low >= 0
          bytes(size) = (high << 4 | low).toByte
          size += 1
          index += 2
      Option.when(isUuid)(bytes)

  private def hexValue(char: Char): Int =
    if char >= '0' && char <= '9' then char - '0'
    else if char >= 'a' && char <= 'f' then char - 'a' + 10
    else -1

  private def uuidText(bytes: Array[Byte]): String =
    val text = new StringBuilder(UuidLength)
    bytes.foreach { byte =>
      if isDash(text.length) then text.append('-'): Unit
      text.append(HexDigits(byte >> 4 & 0xf)).append(HexDigits(byte & 0xf)): Unit
    }
    text.toString
