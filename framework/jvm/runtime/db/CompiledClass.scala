package marcel.runtime.db

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import scala.annotation.tailrec

/** A class file without what an edit elsewhere in its source file changes: line numbers and what
  * only compilers and debuggers read. `code` is the rest of its bytes, `references` the internal
  * names of the classes it uses, and `texts` its strings and the names of all it uses.
  */
private[marcel] final case class CompiledClass(
    code: List[Array[Byte]],
    references: Set[String],
    texts: Set[String]
)

// Scala 3.9.0 fails on java.lang.classfile, also when it reads the TASTy.
private[marcel] object CompiledClass:
  private val Ignored = Set(
    "LineNumberTable",
    "LocalVariableTable",
    "LocalVariableTypeTable",
    "Scala",
    "ScalaInlineInfo",
    "ScalaSig",
    "SourceDebugExtension",
    "SourceFile",
    "TASTY"
  )

  private final case class Constants(texts: Map[Int, String], classNames: List[Int])

  private final case class Part(start: Int, end: Int)

  /** Reads the format of chapter 4 of the JVM specification, and throws on any other. */
  def read(bytes: Array[Byte]): CompiledClass =
    val in = ByteBuffer.wrap(bytes)
    skip(in, 8)
    val constants = readConstants(in, 1, unsignedShort(in), Constants(Map.empty, Nil))
    skip(in, 6)
    skip(in, 2 * unsignedShort(in))
    val fields = readIgnoredInMembers(in, constants.texts)
    val methods = readIgnoredInMembers(in, constants.texts)
    val ignored = fields ++ methods ++ readIgnoredAttributes(in, constants.texts)
    val starts = 0 :: ignored.map(_.end)
    val ends = ignored.map(_.start) :+ bytes.length
    CompiledClass(
      starts.zip(ends).map((start, end) => bytes.slice(start, end)),
      constants.classNames.map(constants.texts).toSet,
      constants.texts.values.toSet
    )

  @tailrec
  private def readConstants(in: ByteBuffer, index: Int, end: Int, found: Constants): Constants =
    if index >= end then found
    else
      in.get().toInt match
        case Tag.Utf8 =>
          val text = new Array[Byte](unsignedShort(in))
          in.get(text)
          val texts = found.texts.updated(index, String(text, UTF_8))
          readConstants(in, index + 1, end, found.copy(texts = texts))
        case Tag.Class =>
          val classNames = unsignedShort(in) :: found.classNames
          readConstants(in, index + 1, end, found.copy(classNames = classNames))
        case Tag.Long | Tag.Double =>
          skip(in, 8)
          readConstants(in, index + 2, end, found)
        case tag =>
          skip(in, Tag.sizeOf(tag))
          readConstants(in, index + 1, end, found)

  private def readIgnoredInMembers(in: ByteBuffer, texts: Map[Int, String]): List[Part] =
    List
      .fill(unsignedShort(in)) {
        skip(in, 6)
        readIgnoredAttributes(in, texts)
      }
      .flatten

  private def readIgnoredAttributes(in: ByteBuffer, texts: Map[Int, String]): List[Part] =
    List
      .fill(unsignedShort(in)) {
        val start = in.position()
        val name = texts(unsignedShort(in))
        val end = in.getInt() + in.position()
        val ignored =
          if Ignored(name) then List(Part(start, end))
          else if name == "Code" then
            skip(in, 4)
            skip(in, in.getInt())
            skip(in, 8 * unsignedShort(in))
            readIgnoredAttributes(in, texts)
          else Nil
        in.position(end)
        ignored
      }
      .flatten

  private def unsignedShort(in: ByteBuffer): Int = in.getShort() & 0xffff

  private def skip(in: ByteBuffer, count: Int): Unit = in.position(in.position() + count): Unit

  private object Tag:
    val Utf8 = 1
    val Long = 5
    val Double = 6
    val Class = 7

    def sizeOf(tag: Int): Int = tag match
      case 8 | 16 | 19 | 20 => 2
      case 15 => 3
      case 3 | 4 | 9 | 10 | 11 | 12 | 17 | 18 => 4
      case other => throw IllegalStateException(s"a class file has a constant of tag $other")
