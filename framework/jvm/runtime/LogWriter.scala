package marcel.runtime

import java.io.PrintStream
import java.lang.Runtime as JavaRuntime
import java.util.ArrayList
import java.util.concurrent.{ArrayBlockingQueue, CountDownLatch, TimeUnit}
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Writes lines to their output in the order they are added, on one thread of its own.
  *
  * It holds up to `capacity` lines. Past that, [[add]] waits for room instead of dropping a line.
  * Only lines whose output throws are dropped.
  */
private[marcel] final class LogWriter(capacity: Int):
  import LogWriter.*

  private val waitingEntries = ArrayBlockingQueue[Entry](capacity)

  private val thread = Thread(() => while true do writeNext(), "marcel-log")
  // Daemon, because the thread never ends.
  thread.setDaemon(true)
  // Without this thread, a live process would block once the queue is full.
  thread.setUncaughtExceptionHandler { (_, failure) =>
    try failure.printStackTrace()
    finally JavaRuntime.getRuntime.halt(1)
  }
  thread.start()

  /** Adds a line without waiting; false when there is no room for it. */
  def tryAdd(output: PrintStream, text: String): Boolean =
    waitingEntries.offer(Entry.Line(output, text))

  /** Adds a line, blocking the thread while there is no room for it. */
  def add(output: PrintStream, text: String): Unit = waitingEntries.put(Entry.Line(output, text))

  /** Blocks until the lines added so far are written, for at most `limit`; whether they were. */
  def flush(limit: FiniteDuration): Boolean =
    val written = CountDownLatch(1)
    val deadline = limit.fromNow
    waitingEntries.offer(Entry.Marker(written), limit.toNanos, TimeUnit.NANOSECONDS) &&
    written.await(deadline.timeLeft.toNanos, TimeUnit.NANOSECONDS)

  private def writeNext(): Unit =
    val batch = ArrayList[Entry]()
    batch.add(waitingEntries.take()): Unit
    // Waking this thread for each line costs more than writing the line.
    Thread.sleep(GatherMillis)
    waitingEntries.drainTo(batch, MaxBatch - 1): Unit
    writeAll(batch.asScala.toList)

  private def writeAll(entries: List[Entry]): Unit = entries match
    case Nil => ()
    case Entry.Marker(written) :: rest =>
      written.countDown()
      writeAll(rest)
    case Entry.Line(output, _) :: _ =>
      val (sameOutput, rest) = entries.span {
        case Entry.Line(`output`, _) => true
        case _ => false
      }
      val texts = sameOutput.collect { case Entry.Line(_, text) => text }
      // A failing output must not stop the lines after it.
      try
        output.print(texts.mkString("", LineEnd, LineEnd))
        output.flush()
      catch case NonFatal(_) => ()
      writeAll(rest)

private[marcel] object LogWriter:
  private val MaxBatch = 1_000
  private val GatherMillis = 5L
  private val LineEnd = System.lineSeparator

  private enum Entry:
    case Line(output: PrintStream, text: String)
    case Marker(written: CountDownLatch)
