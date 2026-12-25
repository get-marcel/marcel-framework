package marcel.test

import cats.effect.IO
import io.circe.Json
import io.circe.parser.decode
import marcel.core.{ClientReqId, CommandName, EventId, TxnId}
import marcel.effects.{
  EffectTraceCall,
  EffectTraceLine,
  EffectTraceLog,
  EffectTraceRecord,
  EffectTraceTailLimit
}
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files as JFiles, Path}
import java.time.Instant

class EffectTraceLogSpec extends CatsEffectSuite:

  private def traceFile(text: String): IO[Path] =
    IO.blocking {
      val path = JFiles.createTempDirectory("effect-trace-log-").resolve("effect-traces.jsonl")
      JFiles.write(path, text.getBytes(UTF_8))
      path
    }

  private def numbered(count: Int): String =
    (1 to count).map(number => s"""{"n":$number}""").mkString("", "\n", "\n")

  private def tail(
      path: Path,
      requestedLimit: Int,
      maxTailBytes: Long = 8L * 1024 * 1024
  ): IO[List[EffectTraceLine]] =
    EffectTraceLog
      .open(path, maxTailBytes)
      .use(_.tail(EffectTraceTailLimit.of(Some(requestedLimit))))

  private def numberOf(traceLine: EffectTraceLine): Int =
    traceLine.text.stripPrefix("""{"n":""").stripSuffix("}").toInt

  private def invoked(command: String): EffectTraceRecord =
    EffectTraceRecord.Invoked(
      formatVersion = 1,
      commandEventId = EventId(s"evt-$command"),
      command = CommandName(command),
      clientReqId = ClientReqId(s"req-$command"),
      transaction = TxnId(s"txn-$command"),
      actor = None,
      at = Instant.ofEpochMilli(1754042400000L),
      effects = List(
        EffectTraceCall.Ok(0, "email", "send", Some("Receipt"), 12L, Json.obj(), Json.Null)
      )
    )

  test("a tail limit reads 50 when absent or below one and never more than 500") {
    assertEquals(
      List(None, Some(0), Some(-3), Some(1), Some(500), Some(501))
        .map(EffectTraceTailLimit.of(_).lines),
      List(50, 50, 50, 1, 500, 500)
    )
  }

  test("appended records come back newest first at the byte offset each line starts") {
    for
      path <- IO.blocking(
        JFiles.createTempDirectory("effect-trace-log-").resolve("effect-traces.jsonl")
      )
      traceLines <- EffectTraceLog.open(path).use { traceLog =>
        traceLog.append(invoked("First")) *> traceLog.append(invoked("Second")) *>
          traceLog.tail(EffectTraceTailLimit.of(None))
      }
      fileText <- IO.blocking(JFiles.readString(path))
    yield
      assertEquals(
        traceLines.map(traceLine => decode[EffectTraceRecord](traceLine.text)),
        List(Right(invoked("Second")), Right(invoked("First")))
      )
      assertEquals(traceLines.map(_.offset), List(fileText.indexOf('\n') + 1L, 0L))
  }

  test("only the newest `limit` lines are read") {
    for
      path <- traceFile(numbered(200))
      traceLines <- tail(path, 50)
    yield assertEquals(traceLines.map(numberOf), (200 to 151 by -1).toList)
  }

  test("a read spanning several chunks returns the newest lines at their offsets") {
    val padding = "x" * 200
    val lineText = (number: Int) => f"""{"n":$number%05d,"pad":"$padding"}"""
    val lineBytes = lineText(1).length + 1L
    for
      path <- traceFile((1 to 20000).map(lineText).mkString("", "\n", "\n"))
      traceLines <- tail(path, 500)
      newestTen <- tail(path, 10)
    yield
      assertEquals(
        traceLines,
        (20000 to 19501 by -1).toList
          .map(number => EffectTraceLine((number - 1) * lineBytes, lineText(number)))
      )
      assertEquals(traceLines.take(10), newestTen)
  }

  test("an unreadable line comes back as written, for its reader to report") {
    for
      path <- traceFile("""{"n":1}""" + "\n{not-json\n" + """{"n":2}""" + "\n")
      traceLines <- tail(path, 10)
    yield assertEquals(
      traceLines,
      List(
        EffectTraceLine(18L, """{"n":2}"""),
        EffectTraceLine(8L, "{not-json"),
        EffectTraceLine(0L, """{"n":1}""")
      )
    )
  }

  test("a line still being written is left out until its newline lands") {
    for
      path <- traceFile(numbered(2) + """{"n":3""")
      traceLines <- tail(path, 10)
    yield assertEquals(traceLines.map(numberOf), List(2, 1))
  }

  test("a byte ceiling that lands on a line boundary keeps the line after it") {
    for
      path <- traceFile(numbered(2))
      traceLines <- tail(path, 10, maxTailBytes = 8)
    yield assertEquals(traceLines, List(EffectTraceLine(8L, """{"n":2}""")))
  }

  test("the byte ceiling stops the read and drops the line it cut, keeping every offset") {
    for
      path <- traceFile(numbered(30))
      fullRead <- tail(path, 100)
      ceilingRead <- tail(path, 100, maxTailBytes = 50)
    yield
      assertEquals(ceilingRead.map(numberOf), List(30, 29, 28, 27, 26))
      assertEquals(ceilingRead, fullRead.take(5))
  }
