package marcel.runtime

import java.io.PrintStream
import java.util.ArrayList
import java.util.concurrent.{ArrayBlockingQueue, CountDownLatch, TimeUnit}
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Writes lines to their output in the order they are added, on one thread of its own.
  *
  * It holds up to `capacity` lines. Past that, [[add]] waits for the output, and no line is lost.
  */
private[marcel] final class LogOutput(capacity: Int):
  import LogOutput.*

  private val waiting = ArrayBlockingQueue[Entry](capacity)

  private val writer = Thread(() => while true do writeNext(), "marcel-log")
  // Daemon, because the writer never ends.
  writer.setDaemon(true)
  writer.start()

  /** Adds a line without waiting; false when there is no room for it. */
  def tryAdd(output: PrintStream, text: String): Boolean = waiting.offer(Entry.Line(output, text))

  /** Adds a line, blocking the thread while there is no room for it. */
  def add(output: PrintStream, text: String): Unit = waiting.put(Entry.Line(output, text))

  /** Blocks until the lines added so far are written, for at most `limit`; whether they were. */
  def flush(limit: FiniteDuration): Boolean =
    val written = CountDownLatch(1)
    val deadline = limit.fromNow
    waiting.offer(Entry.Marker(written), limit.toNanos, TimeUnit.NANOSECONDS) &&
    written.await(deadline.timeLeft.toNanos, TimeUnit.NANOSECONDS)

  private def writeNext(): Unit =
    val batch = ArrayList[Entry]()
    batch.add(waiting.take()): Unit
    // Waking this thread for each line costs more than writing the line.
    Thread.sleep(GatherMillis)
    waiting.drainTo(batch, MaxBatch - 1): Unit
    writeAll(batch.asScala.toList)

  private def writeAll(entries: List[Entry]): Unit = entries match
    case Nil => ()
    case Entry.Marker(written) :: rest =>
      written.countDown()
      writeAll(rest)
    case Entry.Line(output, _) :: _ =>
      val (texts, rest) = linesTo(output, entries)
      // A failing output must not end the writer.
      try
        output.print(texts.mkString("", LineEnd, LineEnd))
        output.flush()
      catch case NonFatal(_) => ()
      writeAll(rest)

private[marcel] object LogOutput:
  private val MaxBatch = 1_000
  private val GatherMillis = 5L
  private val LineEnd = System.lineSeparator

  private enum Entry:
    case Line(output: PrintStream, text: String)
    case Marker(written: CountDownLatch)

  /** The leading lines that go to `output`, and the entries after them. */
  private def linesTo(output: PrintStream, entries: List[Entry]): (List[String], List[Entry]) =
    val texts = List.newBuilder[String]
    @annotation.tailrec
    def collect(remaining: List[Entry]): List[Entry] = remaining match
      case Entry.Line(`output`, text) :: rest =>
        texts += text
        collect(rest)
      case rest => rest
    val rest = collect(entries)
    (texts.result(), rest)
