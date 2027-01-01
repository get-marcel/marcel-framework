package marcel.test

import marcel.codec.Codecs.given
import marcel.core.*
import marcel.runtime.store.EventStore
import marcel.server.EventLogPrinter

import cats.effect.IO
import io.circe.Json
import io.circe.parser.decode
import munit.CatsEffectSuite

import java.io.{ByteArrayOutputStream, IOException, OutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

class EventLogPrinterSpec extends CatsEffectSuite:

  private val events =
    Files
      .readString(Path.of("framework/test/resources/entity-history-85.0.2.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .map(decode[Event](_).fold(throw _, identity))
      .toList

  private def printed(path: Path): (Either[EventLogPrinter.Failure, Unit], List[String]) =
    val out = ByteArrayOutputStream()
    val result = EventLogPrinter.print(path, out)
    (result, out.toString(UTF_8).linesIterator.toList)

  test("the events of an open store come out as one line of JSON each"):
    for
      path <- IO(Files.createTempFile("event-log-printer-", ".db"))
      (result, lines) <- EventStore
        .open(path)
        .use(store => store.append(events) *> IO.blocking(printed(path)))
    yield
      assertEquals(result, Right(()))
      assertEquals(lines.map(decode[Event](_)), events.map(Right(_)))

  test("a missing file is named and not created"):
    val path = Files.createTempDirectory("event-log-printer-").resolve("app.db")
    assertEquals(printed(path), (Left(EventLogPrinter.Failure.NoFile(path)), Nil))
    assert(!Files.exists(path))

  test("a file that is no database is a failure"):
    val path = Files.writeString(Files.createTempFile("event-log-printer-", ".db"), "text " * 1_000)
    assert(printed(path)._1.left.exists(_.toString.contains(path.toString)))

  test("a failed write is a failure that gives its reason"):
    val full = new OutputStream:
      def write(byte: Int): Unit = throw IOException("No space left on device")
    for
      path <- IO(Files.createTempFile("event-log-printer-", ".db"))
      _ <- EventStore.appendTo(path)(events)
      result <- IO.blocking(EventLogPrinter.print(path, full))
    yield assertEquals(
      result.left.map(_.toString),
      Left("Not all events were written: No space left on device")
    )

  test("the program writes UTF-8 whatever the encoding of its output"):
    val title = Map("title" -> Json.fromString("São João"))
    val created = Event.EntityCreated(
      events.head.envelope,
      EntityName("task"),
      Ref("r"),
      title,
      Version(1)
    )
    for
      path <- IO(Files.createTempFile("event-log-printer-", ".db"))
      _ <- EventStore.appendTo(path)(List(created))
      printed <- IO.blocking(runProgram(path))
    yield assertEquals(decode[Event](printed), Right(created))

  private def runProgram(path: Path): String =
    val java = Path.of(System.getProperty("java.home"), "bin", "java").toString
    val classPath =
      sys.env.getOrElse("MARCEL_TEST_CLASSPATH", fail("MARCEL_TEST_CLASSPATH unset: run via sbt"))
    val output = Files.createTempFile("event-log-printer-", ".ndjson")
    val process = ProcessBuilder(
      java,
      "-Dstdout.encoding=US-ASCII",
      "-cp",
      classPath,
      "marcel.server.EventLogPrinter",
      path.toString
    ).redirectOutput(output.toFile).redirectError(ProcessBuilder.Redirect.INHERIT).start()
    try
      assert(process.waitFor(30, TimeUnit.SECONDS), "the printer did not end")
      assertEquals(process.exitValue, 0)
      Files.readString(output, UTF_8)
    finally process.destroyForcibly(): Unit
