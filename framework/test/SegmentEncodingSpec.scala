package marcel.test

import marcel.runtime.store.SegmentEncoding
import munit.FunSuite

import java.io.{ByteArrayInputStream, EOFException, UncheckedIOException}
import java.util.zip.GZIPInputStream

class SegmentEncodingSpec extends FunSuite:
  private val lines = Vector("""{"a":"ação"}""", """{"b":"\u2028"}""", """{"c":1}""")

  test("decode reads back what encode stores"):
    SegmentEncoding.values.foreach { encoding =>
      assertEquals(encoding.decode(encoding.encode(lines.iterator)).toVector, lines)
      assertEquals(encoding.decode(encoding.encode(Iterator.empty)).toVector, Vector.empty)
    }

  test("a plain segment is JSON lines, and a gzip one the same bytes in gzip"):
    val text = lines.mkString("\n")
    assertEquals(String(SegmentEncoding.Plain.encode(lines.iterator), "UTF-8"), text)
    val stored = ByteArrayInputStream(SegmentEncoding.Gzip.encode(lines.iterator))
    assertEquals(String(GZIPInputStream(stored).readAllBytes(), "UTF-8"), text)

  test("decode skips blank lines"):
    val stored = "a\n\nb\n".getBytes("UTF-8")
    assertEquals(SegmentEncoding.Plain.decode(stored).toVector, Vector("a", "b"))

  test("a closed segment gives no more lines"):
    SegmentEncoding.values.foreach { encoding =>
      val stored = encoding.decode(encoding.encode(lines.iterator))
      assertEquals(stored.next(), lines.head)
      stored.close()
      intercept[UncheckedIOException](stored.next()): Unit
    }

  test("a cut gzip segment fails instead of ending early"):
    val cut = SegmentEncoding.Gzip.encode(lines.iterator).dropRight(9)
    val error = intercept[UncheckedIOException](SegmentEncoding.Gzip.decode(cut).toVector)
    assert(error.getCause.isInstanceOf[EOFException], error.getCause)
