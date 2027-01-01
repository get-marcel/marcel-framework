package marcel.test

import marcel.test.LoggingProcess.{Ending, Lines, Ready}
import munit.FunSuite

import java.io.{BufferedReader, InputStreamReader}
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.*

class MarcelLogSpec extends FunSuite:
  override val munitTimeout: Duration = 60.seconds

  private final case class Ended(output: List[String], exitCode: Int)

  private def endOf(ending: Ending, cpuCount: Int = 2): Ended =
    val process = ProcessBuilder(
      Path.of(System.getProperty("java.home"), "bin", "java").toString,
      s"-XX:ActiveProcessorCount=$cpuCount",
      "-cp",
      sys.env.getOrElse("MARCEL_TEST_CLASSPATH", fail("MARCEL_TEST_CLASSPATH unset: run via sbt")),
      "marcel.test.LoggingProcess",
      ending.toString
    ).redirectError(ProcessBuilder.Redirect.INHERIT).start()
    // Unlike the process, its handle leaves the output open when it ends the process.
    val handle = process.toHandle
    handle.onExit
      .orTimeout(40, TimeUnit.SECONDS)
      .whenComplete((_, _) => handle.destroyForcibly(): Unit): Unit
    val reader = BufferedReader(InputStreamReader(process.getInputStream))
    val output = Iterator
      .continually(reader.readLine())
      .takeWhile(_ != null)
      .tapEach(line => if line == Ready then handle.destroy(): Unit)
      .toList
    Ended(output, process.waitFor())

  test("a process that returns writes the lines that wait"):
    assertEquals(endOf(Ending.Return), Ended(Lines, exitCode = 0))

  List(1, 2).foreach: cpuCount =>
    test(s"a fatal error ends the process after the lines that wait, with cpuCount=$cpuCount"):
      assertEquals(endOf(Ending.FatalError, cpuCount), Ended(Lines, exitCode = 1))

  test("a terminated server writes what its release logs, even as the first lines of all"):
    assertEquals(endOf(Ending.Termination), Ended(Ready :: Lines, exitCode = 143))

  test("a fatal error of the output ends the process"):
    assertEquals(endOf(Ending.FatalOutput), Ended(Nil, exitCode = 1))
