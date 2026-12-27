package marcel.cli.dev

import java.io.{BufferedReader, File, IOException, InputStreamReader}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import java.util.concurrent.{ConcurrentLinkedDeque, TimeUnit, TimeoutException}
import java.util.concurrent.atomic.AtomicBoolean
import scala.jdk.CollectionConverters.*

final case class AppLaunch(
    classpath: List[Path],
    environment: Map[String, String],
    removedVariables: Set[String],
    log: Path
)

/** The running app. Its output goes to the log and, once it is ready, to the terminal. */
final class AppProcess private (process: Process, log: Path):
  private val isEchoing = AtomicBoolean(false)
  private val recentOutput = ConcurrentLinkedDeque[String]()

  private val reader = Thread
    .ofVirtual()
    .start { () =>
      val lines =
        BufferedReader(InputStreamReader(process.getInputStream, StandardCharsets.UTF_8))
      val writer =
        Files.newBufferedWriter(log, StandardOpenOption.CREATE, StandardOpenOption.APPEND)
      try
        Iterator
          .continually(lines.readLine())
          .takeWhile(_ != null)
          .filterNot(AppProcess.isOwnRequest)
          .foreach { line =>
            writer.write(line)
            writer.newLine()
            writer.flush()
            recentOutput.addLast(line)
            if recentOutput.size > AppProcess.KeptLines then
              val _ = recentOutput.pollFirst()
            if isEchoing.get then println(line)
          }
      catch case _: IOException => ()
      finally writer.close()
    }

  def isAlive: Boolean = process.isAlive

  def echoOutput(): Unit = isEchoing.set(true)

  /** The last lines of a stopped app. */
  def finalOutput: String =
    reader.join(TimeUnit.SECONDS.toMillis(2))
    recentOutput.asScala.mkString("\n")

  def stop(): Unit = AppProcess.stop(process.toHandle)

  def handle: ProcessHandle = process.toHandle

object AppProcess:
  private val KeptLines = 60
  // Open pages keep connections that a clean stop waits for.
  private val StopMillis = 1000L
  private val KillMillis = 2000L
  private val MainClass = "marcel.server.AppRunner"

  // The open page asks for the state every second.
  private def isOwnRequest(line: String): Boolean = line.contains(ReloadScript.StatePath)

  /** Asks the app to stop and soon kills it; its log on disk survives both. */
  def stop(app: ProcessHandle): Unit =
    val _ = app.destroy()
    if !hasExited(app, StopMillis) then
      val _ = app.destroyForcibly()
      // Without an init process, a container keeps a killed app listed.
      val _ = hasExited(app, KillMillis)

  private def hasExited(app: ProcessHandle, limitMillis: Long): Boolean =
    try
      val _ = app.onExit().get(limitMillis, TimeUnit.MILLISECONDS)
      true
    catch case _: TimeoutException => false

  def start(launch: AppLaunch): AppProcess =
    val builder = ProcessBuilder(
      "java",
      "-XX:TieredStopAtLevel=1",
      "--enable-native-access=ALL-UNNAMED",
      // Java 24 and newer warn about the Scala library otherwise.
      "--sun-misc-unsafe-memory-access=allow",
      "-cp",
      launch.classpath.mkString(File.pathSeparator),
      MainClass
    ).redirectErrorStream(true)
    val environment = builder.environment()
    launch.removedVariables.foreach(environment.remove)
    environment.putAll(launch.environment.asJava)
    AppProcess(builder.start(), launch.log)
