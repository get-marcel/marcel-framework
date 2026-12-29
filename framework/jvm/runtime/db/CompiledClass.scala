package marcel.runtime.db

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8

/** A class file without what an edit elsewhere in its source file changes: line numbers and what
  * only compilers and debuggers read. `code` is the rest of its bytes, and `references` the
  * internal names of the classes it uses.
  */
private[marcel] final case class CompiledClass(code: List[Array[Byte]], references: Set[String])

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

  // The Scala compiler cannot load the JDK's own java.lang.classfile.
  /** Reads the format of chapter 4 of the JVM specification. */
  def read(bytes: Array[Byte]): CompiledClass =
    val reader = Reader(ByteBuffer.wrap(bytes))
    reader.readClass()
    CompiledClass(reader.kept.result(), reader.classNames.map(reader.texts).toSet)

  private final class Reader(in: ByteBuffer):
    val kept = List.newBuilder[Array[Byte]]
    val texts = collection.mutable.Map.empty[Int, String]
    val classNames = collection.mutable.ListBuffer.empty[Int]
    private var keptUntil = 0

    def readClass(): Unit =
      skip(8)
      readConstants()
      skip(6)
      skip(2 * unsignedShort())
      (1 to 2).foreach(_ => readMembers())
      readAttributes()
      keepUntil(in.limit)

    private def readConstants(): Unit =
      val count = unsignedShort()
      var index = 1
      while index < count do index += readConstant(index)

    /** Gives how many indexes the constant takes. */
    private def readConstant(index: Int): Int =
      in.get().toInt match
        case Tag.Utf8 =>
          val text = new Array[Byte](unsignedShort())
          in.get(text)
          texts(index) = String(text, UTF_8)
          1
        case Tag.Class =>
          classNames += unsignedShort()
          1
        case Tag.Long | Tag.Double =>
          skip(8)
          2
        case Tag.MethodHandle =>
          skip(3)
          1
        case Tag.String | Tag.MethodType | Tag.Module | Tag.Package =>
          skip(2)
          1
        case tag if Tag.OfFourBytes(tag) =>
          skip(4)
          1
        case other => throw IllegalStateException(s"a class file has a constant of tag $other")

    private def readMembers(): Unit =
      (1 to unsignedShort()).foreach { _ =>
        skip(6)
        readAttributes()
      }

    private def readAttributes(): Unit =
      (1 to unsignedShort()).foreach { _ =>
        val start = in.position()
        val name = texts(unsignedShort())
        val end = in.getInt() + in.position()
        if Ignored(name) then
          keepUntil(start)
          keptUntil = end
        else if name == "Code" then
          skip(4)
          skip(in.getInt())
          skip(8 * unsignedShort())
          readAttributes()
        in.position(end): Unit
      }

    private def keepUntil(end: Int): Unit =
      kept += in.array.slice(keptUntil, end)

    private def unsignedShort(): Int = in.getShort() & 0xffff

    private def skip(count: Int): Unit = in.position(in.position() + count): Unit

  private object Tag:
    val Utf8 = 1
    val Long = 5
    val Double = 6
    val Class = 7
    val String = 8
    val MethodHandle = 15
    val MethodType = 16
    val Module = 19
    val Package = 20

    /** Numbers, members, names with types and dynamic constants. */
    val OfFourBytes: Set[Int] = Set(3, 4, 9, 10, 11, 12, 17, 18)
