package marcel.test

import marcel.codec.Codecs.given
import marcel.core.*
import marcel.runtime.store.EventStore
import marcel.server.EventLogPrinter

import cats.effect.IO
import io.circe.parser.decode
import munit.CatsEffectSuite

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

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
    val result = EventLogPrinter.print(path, PrintStream(out, true, UTF_8))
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
