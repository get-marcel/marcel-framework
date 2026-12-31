package marcel.runtime

import cats.effect.IO

import java.util.concurrent.{Executor, Executors, LinkedBlockingQueue, ThreadFactory}
import scala.concurrent.ExecutionContext

/** PROTOTYPE: picks the thread of app code and of log lines by system property. */
private[marcel] object HandlerThreads:
  private def prop(name: String, default: String) = sys.props.getOrElse(name, default)

  val handler: String = prop("perf.handler", "current")
  val log: String = prop("perf.log", "current")
  val scope: String = prop("perf.scope", "handler")
  private val poolSize = prop("perf.pool", "16").toInt

  private def platform(prefix: String): ThreadFactory =
    Thread.ofPlatform().daemon().name(prefix, 0L).factory()

  lazy val executor: Executor = handler match
    case "vt" =>
      Executors.newThreadPerTaskExecutor(Thread.ofVirtual().name("handler-vt-", 0L).factory())
    case "fixed" => Executors.newFixedThreadPool(poolSize, platform("handler-fixed-"))
    case "cached" => Executors.newCachedThreadPool(platform("handler-cached-"))

  lazy val ec: ExecutionContext = ExecutionContext.fromExecutor(executor)

  def run[A](body: => A): IO[A] = handler match
    case "current" => IO.blocking(body)
    case "inline" => IO.delay(body)
    // The whole request already runs on these threads.
    case _ if scope == "request" => IO.delay(body)
    case _ => IO.delay(body).evalOn(ec)

  def request[A](io: IO[A]): IO[A] =
    if scope == "request" then io.evalOn(ec) else io

  private lazy val lines =
    val queue = LinkedBlockingQueue[String](65536)
    val writer = Thread
      .ofPlatform()
      .daemon()
      .name("marcel-log")
      .unstarted: () =>
        val batch = java.util.ArrayList[String]()
        while true do
          batch.add(queue.take())
          queue.drainTo(batch, 1023)
          val text = java.lang.StringBuilder()
          batch.forEach(line => text.append(line).append('\n'): Unit)
          val bytes = text.toString.getBytes(java.nio.charset.StandardCharsets.UTF_8)
          System.out.write(bytes, 0, bytes.length)
          System.out.flush()
          batch.clear()
    writer.start()
    queue

  def println(line: String): IO[Unit] = log match
    case "current" => IO.println(line)
    case "queue" => IO(lines.put(line))
    case "inline" => IO(scala.Predef.println(line))
    case "off" => IO.unit
