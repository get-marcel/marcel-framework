package marcel.test

import marcel.core.EnumName
import marcel.i18n.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

class CopyManifestSpec extends FunSuite:

  private val manifest: CopyCatalog = app.Copy.definitions

  test("every definition is registered under its field name, in declaration order"):
    assertEquals(
      manifest.entries.map(_.id).take(5),
      List("signIn", "greeting", "bookingCount", "openAction", "openStatus")
    )
    // Order is the object's own, all the way to the enums the fixture ends with.
    assertEquals(manifest.entries.map(_.id).takeRight(2), List("fixtureStatus", "fixtureCurrency"))
    assertEquals(manifest.entries.map(_.id).distinct.size, manifest.entries.size)

  test("a text definition carries its source and its placeholder names in order"):
    assertEquals(
      manifest.byId("greeting"),
      Some(CopyEntry.Text("greeting", "Hello, {name}!", None, List("name")))
    )
    assertEquals(manifest.byId("signIn"), Some(CopyEntry.Text("signIn", "Sign in", None, Nil)))

  test("a plural keeps BOTH English forms, and {n} is not one of its arguments"):
    assertEquals(
      manifest.byId("bookingCount"),
      Some(CopyEntry.Plural("bookingCount", "{n} booking", "{n} bookings", None, Nil))
    )

  test("context is kept apart from the source, and only the KEY joins them"):
    assertEquals(
      manifest.byId("openAction"),
      Some(CopyEntry.Text("openAction", "Open", Some("verb"), Nil))
    )
    assertEquals(manifest.byId("openAction").map(_.key), Some("verb|Open"))
    assertEquals(manifest.byId("openStatus").map(_.key), Some("status|Open"))

  test("an enum registers every case in declaration order, humanised"):
    assertEquals(
      manifest.byId("fixtureStatus"),
      Some(
        CopyEntry.Enum(
          "fixtureStatus",
          EnumName("FixtureStatus"),
          List(
            EnumCaseCopy("Pending", "Pending"),
            EnumCaseCopy("AwaitingPayment", "Awaiting payment"),
            EnumCaseCopy("Confirmed", "Confirmed")
          )
        )
      )
    )

  test("withLabels reaches the manifest exactly as written, and the others keep their default"):
    assertEquals(
      manifest.byId("fixtureCurrency"),
      Some(
        CopyEntry.Enum(
          "fixtureCurrency",
          EnumName("FixtureCurrency"),
          List(EnumCaseCopy("BRL", "Brazilian real"), EnumCaseCopy("USD", "USD"))
        )
      )
    )

  test("an enum's English label is what schema-driven rendering falls back to"):
    val messages = Messages.of(Locale.PtBr, Catalog.empty(Locale.PtBr), manifest)
    assertEquals(messages.enumLabel(EnumName("FixtureCurrency"), "BRL"), "Brazilian real")
    // An enum no manifest knows still degrades to the humanised case name.
    assertEquals(messages.enumLabel(EnumName("Unknown"), "NoShow"), "No show")

  test("an enum section is one key, and a case is one key inside it"):
    assertEquals(manifest.byId("fixtureStatus").map(_.key), Some("enums.FixtureStatus"))
    assertEquals(
      CopyKey.enumCase(EnumName("FixtureStatus"), "Pending"),
      "enums.FixtureStatus.Pending"
    )

  test("the smart constructor rejects two definitions that claim one catalog entry"):
    val problems = CopyCatalog
      .of(
        List(
          CopyEntry.Text("openAction", "Open", None, Nil),
          CopyEntry.Text("openStatus", "Open", None, Nil)
        )
      )
      .swap
      .toOption
      .getOrElse(fail("expected a duplicate-key rejection"))
    assertEquals(
      problems,
      List(CopyCatalogProblem.DuplicateKey("Open", List("openAction", "openStatus")))
    )

  test("the smart constructor rejects the same field id twice"):
    val problems = CopyCatalog
      .of(
        List(
          CopyEntry.Text("signIn", "Sign in", None, Nil),
          CopyEntry.Text("signIn", "Log in", None, Nil)
        )
      )
      .swap
      .toOption
      .getOrElse(fail("expected a duplicate-id rejection"))
    assertEquals(problems, List(CopyCatalogProblem.DuplicateId("signIn")))

  test("an empty manifest is valid — a brand-new app says nothing yet"):
    assert(CopyCatalog.empty.isEmpty)
    assertEquals(CopyCatalog.of(Nil).map(_.entries), Right(Nil))

  test("the printer protocol round-trips every definition kind"):
    assertEquals(
      CopyCatalog.decode(CopyCatalog.encode(manifest)).map(_.entries),
      Right(manifest.entries)
    )

  test("the printer document declares its protocol version"):
    assertEquals(
      CopyCatalog.encode(manifest).hcursor.get[Int]("protocolVersion"),
      Right(CopyCatalog.ProtocolVersion)
    )

  test("a document from a future protocol version is refused, not guessed at"):
    val future = io.circe.Json.obj(
      "protocolVersion" -> io.circe.Json.fromInt(99),
      "definitions" -> io.circe.Json.fromString("a future document shape")
    )
    assertEquals(
      CopyCatalog.decode(future),
      Left(CopyCatalogUndecodable.UnsupportedProtocolVersion(99, CopyCatalog.ProtocolVersion))
    )

  test("CopyCatalogPrinter reads the app's copy and the languages it declares"):
    assertEquals(CopyCatalogPrinter.catalogOf().map(_.entries), Right(manifest.entries))
    assertEquals(
      CopyCatalogPrinter.localesOf().map(_.supported),
      Right(app.AppMain.locales.supported)
    )

  test("a scope enum's EnumCopy, found by derives through Copy.given, is what the printer reads"):
    assertEquals(
      CopyCatalogPrinter.catalogOf().map(_.byId("fixtureScope")),
      Right(
        Some(
          CopyEntry.Enum(
            "fixtureScope",
            EnumName("FixtureScope"),
            List(
              EnumCaseCopy("ManageBookings", "Manage bookings"),
              EnumCaseCopy("Reviewer", "Reviewer")
            )
          )
        )
      )
    )

  test("CopyCatalogPrinter emits only UTF-8 JSON, also when the app prints as it loads"):
    val printer = runPrinter("-Dstdout.encoding=US-ASCII")
    assertEquals(printer.exitCode, 0, printer.stderr)
    val printed = io.circe.parser
      .parse(printer.stdout)
      .left
      .map(_.message)
      .flatMap(AppCopy.decode(_).left.map(_.render))
      .fold(failure => fail(failure), identity)
    assertEquals(printed.definitions.entries, manifest.entries)
    assertEquals(printed.locales, app.AppMain.locales.supported)
    assert(printer.stderr.contains(app.AppMain.LoadingLine), printer.stderr)

  test("CopyCatalogPrinter names what the app threw when it was asked its languages"):
    val printer = runPrinter(s"-D${app.AppMain.BrokenLocalesProperty}=true")
    assertEquals((printer.exitCode, printer.stdout), (3, ""))
    assertEquals(
      printer.stderr.linesIterator.toList.lastOption,
      Some("`app.AppMain` failed to initialize: java.lang.IllegalStateException: no languages")
    )

  private final case class PrinterRun(exitCode: Int, stdout: String, stderr: String)

  private def runPrinter(jvmOption: String): PrinterRun =
    val javaExecutable = Path.of(System.getProperty("java.home"), "bin", "java").toString
    val stdoutPath = Files.createTempFile("copy-catalog-printer", ".stdout")
    val stderrPath = Files.createTempFile("copy-catalog-printer", ".stderr")
    val process =
      ProcessBuilder(
        javaExecutable,
        jvmOption,
        "-cp",
        sys.env.getOrElse(
          "MARCEL_TEST_CLASSPATH",
          fail("MARCEL_TEST_CLASSPATH unset: run via sbt")
        ),
        "marcel.i18n.CopyCatalogPrinter"
      )
        .redirectOutput(stdoutPath.toFile)
        .redirectError(stderrPath.toFile)
        .start()
    try
      assert(process.waitFor(30, TimeUnit.SECONDS), "printer subprocess timed out")
      PrinterRun(
        process.exitValue(),
        Files.readString(stdoutPath, StandardCharsets.UTF_8),
        Files.readString(stderrPath, StandardCharsets.UTF_8)
      )
    finally
      if process.isAlive then process.destroyForcibly(): Unit
      Files.deleteIfExists(stdoutPath): Unit
      Files.deleteIfExists(stderrPath): Unit
