package marcel.test

import marcel.runtime.LogOutput
import munit.FunSuite

import java.io.{ByteArrayOutputStream, OutputStream, PrintStream}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.duration.*

class LogOutputSpec extends FunSuite:

  private def linesOf(written: ByteArrayOutputStream): List[String] =
    written.toString.linesIterator.toList

  /** An output that takes nothing until `released`. */
  private final class StuckOutput(released: CountDownLatch) extends OutputStream:
    val hasWriter = CountDownLatch(1)
    val written = ByteArrayOutputStream()
    override def write(byte: Int): Unit =
      hasWriter.countDown()
      released.await()
      written.write(byte)

  test("lines reach their output in the order they were added"):
    val (first, second) = (ByteArrayOutputStream(), ByteArrayOutputStream())
    val (toFirst, toSecond) = (PrintStream(first), PrintStream(second))
    val output = LogOutput(capacity = 10)
    val numbers = (1 to 5_000).toList
    numbers.foreach { number =>
      output.add(if number % 3 == 0 then toSecond else toFirst, number.toString)
    }
    assert(output.flush(20.seconds))
    val (thirds, others) = numbers.partition(_ % 3 == 0)
    assertEquals(linesOf(first), others.map(_.toString))
    assertEquals(linesOf(second), thirds.map(_.toString))

  test("a stuck output holds no caller back until the lines fill, and loses none"):
    val released = CountDownLatch(1)
    val stuck = StuckOutput(released)
    val terminal = PrintStream(stuck)
    val output = LogOutput(capacity = 2)
    output.add(terminal, "writing")
    assert(stuck.hasWriter.await(20, TimeUnit.SECONDS))
    assert(output.tryAdd(terminal, "held 1"))
    assert(output.tryAdd(terminal, "held 2"))
    assert(!output.tryAdd(terminal, "refused"))
    assert(!output.flush(50.millis))
    val waiting = Thread(() => output.add(terminal, "waited"))
    waiting.start()
    released.countDown()
    waiting.join(20_000)
    assert(output.flush(20.seconds))
    assertEquals(linesOf(stuck.written), List("writing", "held 1", "held 2", "waited"))

  test("an output that throws does not stop the lines after it"):
    val written = ByteArrayOutputStream()
    val failing = new PrintStream(ByteArrayOutputStream()):
      override def print(text: String): Unit = throw IllegalStateException("closed")
    val output = LogOutput(capacity = 10)
    output.add(failing, "lost")
    output.add(PrintStream(written), "kept")
    assert(output.flush(20.seconds))
    assertEquals(linesOf(written), List("kept"))
