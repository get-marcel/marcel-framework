package marcel.cli.i18n

import munit.FunSuite

import java.nio.file.{Files, Path}
import scala.concurrent.duration.DurationInt

/** Covers timeouts and malformed output from the isolated printer process. */
class AppCopyReaderSpec extends FunSuite:

  private val jar: Path =
    val file = Files.createTempFile("marcel-copy-reader", ".jar")
    file.toFile.deleteOnExit()
    file

  private def shell(script: String): String => List[String] =
    _ => List("/bin/sh", "-c", script)

  private def read(
      script: String,
      timeout: scala.concurrent.duration.Duration = 30.seconds,
      drainGrace: scala.concurrent.duration.Duration = 5.seconds
  ) =
    AppCopyReader.readJar(jar, timeout, shell(script), drainGrace)

  private val document =
    """{"locales":["en","pt-BR"],"copy":{"protocolVersion":1,"definitions":[
      |{"id":"signIn","kind":"text","key":"Sign in","source":"Sign in","placeholders":[]},
      |{"id":"openAction","kind":"text","key":"verb|Open","source":"Open","context":"verb","placeholders":[]},
      |{"id":"bookingCount","kind":"plural","key":"{n} booking","one":"{n} booking","other":"{n} bookings","placeholders":[]},
      |{"id":"status","kind":"enum","key":"enums.Status","enumName":"Status","cases":[{"case":"Open","label":"Open"}]}
      |]}}""".stripMargin.replace("\n", "")

  test("the real printer command requests UTF-8 from packaged printers"):
    assert(AppCopyReader.printerCommand("app.jar").contains("-Dstdout.encoding=UTF-8"))

  test("a printed manifest decodes into the definitions the app declares"):
    val copy =
      read(s"cat <<'JSON'\n$document\nJSON").fold(failure => fail(failure.render), identity)
    val catalog = copy.definitions
    assertEquals(copy.translatedLocales, List(marcel.i18n.Locale.PtBr))
    assertEquals(catalog.entries.map(_.id), List("signIn", "openAction", "bookingCount", "status"))
    assertEquals(catalog.byId("openAction").map(_.key), Some("verb|Open"))
    assertEquals(catalog.enumLabel(marcel.core.EnumName("Status"), "Open"), Some("Open"))

  test("a jar that is not there is named, and nothing is spawned"):
    val missing = Path.of("/definitely/not/here.jar")
    assertEquals(
      AppCopyReader.readJar(missing, 30.seconds, shell("echo nope")),
      Left(I18nFailure.AppArtifactUnreadable(missing.toString, "is not a file"))
    )

  test("output that is not JSON is a shape failure, not a crash"):
    assert(read("echo 'not json at all'").swap.exists {
      case I18nFailure.UnexpectedShape(_, detail) => detail.contains("not JSON")
      case other => fail(s"expected a shape failure, got $other")
    })

  test("a protocol version this tool does not speak is refused rather than guessed at"):
    val future = """{"locales":["en"],"copy":{"protocolVersion":99,"definitions":[]}}"""
    assert(read(s"echo '$future'").swap.exists {
      case I18nFailure.UnexpectedShape(_, detail) => detail.contains("protocol version 99")
      case other => fail(s"expected a shape failure, got $other")
    })

  /** Printer failures surface stderr and a non-zero exit. */
  test("a non-zero exit reports what the child said on stderr"):
    assertEquals(
      read("echo '`app.Copy` failed to initialize: java.lang.RuntimeException: boom' >&2; exit 3"),
      Left(
        I18nFailure.AppArtifactUnreadable(
          jar.toString,
          "`app.Copy` failed to initialize: java.lang.RuntimeException: boom"
        )
      )
    )

  test("a silent non-zero exit still names the exit code"):
    assertEquals(
      read("exit 3"),
      Left(I18nFailure.AppArtifactUnreadable(jar.toString, "exited with 3"))
    )

  /** A stuck initializer must not block the timeout. */
  test("a child that never answers times out, and quickly"):
    val startedAt = System.nanoTime()
    val failure = read("sleep 120", 1.second, drainGrace = 100.millis)
    val elapsed = (System.nanoTime() - startedAt) / 1000000L
    assertEquals(failure, Left(I18nFailure.AppArtifactTimedOut(jar.toString, 1L)))
    assert(elapsed < 30000L, s"the timeout took ${elapsed}ms")

  /** Drain both pipes concurrently to avoid child-process deadlock. */
  test("a child that floods stderr and hangs is timed out, not deadlocked"):
    val startedAt = System.nanoTime()
    val failure = read(
      "head -c 200000 /dev/zero | tr '\\0' 'x' >&2; sleep 120",
      2.seconds,
      drainGrace = 100.millis
    )
    val elapsed = (System.nanoTime() - startedAt) / 1000000L
    assertEquals(failure, Left(I18nFailure.AppArtifactTimedOut(jar.toString, 2L)))
    assert(elapsed < 30000L, s"the timeout took ${elapsed}ms")

  test("a manifest printed alongside a flood of stderr is still read"):
    val copy =
      read(s"head -c 200000 /dev/zero | tr '\\0' 'x' >&2; cat <<'JSON'\n$document\nJSON")
        .fold(failure => fail(failure.render), identity)
    assertEquals(copy.definitions.entries.map(_.id).head, "signIn")
