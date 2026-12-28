package marcel.cli.i18n

import io.circe.parser
import marcel.cli.env.CliEnv
import marcel.i18n.CopyCatalog

import java.io.InputStream
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, TimeUnit}
import scala.concurrent.duration.{Duration, DurationInt}
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Isolates app initialization and classpaths in a printer subprocess. */
object AppCopyCatalogReader:

  /** Bounds printer startup, module initialization, and output. */
  val Timeout: Duration = 60.seconds

  /** Bounds drainers if a child leaves a grandchild holding the pipes. */
  private val DrainGrace: Duration = 5.seconds

  val PrinterMainClass = "marcel.i18n.CopyCatalogPrinter"

  /** Reuse this CLI's Java runtime for the printer process. */
  private def javaExecutable: Path =
    Path.of(System.getProperty("java.home"), "bin", "java")

  /** Injectable command lets tests simulate printer failures. */
  def printerCommand(appJar: Path): List[String] =
    List(
      javaExecutable.toString,
      // Older printers may write their manifest to stdout.
      "-Dstdout.encoding=UTF-8",
      "-cp",
      appJar.toString,
      PrinterMainClass
    )

  def read(
      appJar: Path,
      timeout: Duration = Timeout,
      command: Path => List[String] = printerCommand,
      drainGrace: Duration = DrainGrace
  ): Either[I18nFailure, CopyCatalog] =
    val source = appJar.toString
    if !Files.isRegularFile(appJar) then
      Left(I18nFailure.AppArtifactUnreadable(source, "is not a file"))
    else run(appJar, timeout, command, drainGrace).flatMap(decode(source, _))

  private def run(
      appJar: Path,
      timeout: Duration,
      command: Path => List[String],
      drainGrace: Duration
  ): Either[I18nFailure, String] =
    val source = appJar.toString
    try
      val builder = ProcessBuilder(command(appJar).asJava)
      // App code must not read the person's Marcel Cloud account.
      builder.environment().remove(CliEnv.CloudTokenVariable): Unit
      val process = builder.start()
      process.getOutputStream.close()
      // Drain both pipes concurrently so neither can block the child.
      val printed = drain(process.getInputStream)
      val diagnostics = drain(process.getErrorStream)
      if !process.waitFor(timeout.toSeconds, TimeUnit.SECONDS) then
        process.destroyForcibly()
        // Kill the child to close pipes; grandchildren may inherit them.
        collect(printed, drainGrace)
        collect(diagnostics, drainGrace)
        Left(I18nFailure.AppArtifactTimedOut(source, timeout.toSeconds))
      else
        val stdout = collect(printed, drainGrace)
        val stderr = collect(diagnostics, drainGrace)
        if process.exitValue != 0 then
          val detail = if stderr.isBlank then s"exited with ${process.exitValue}" else stderr.trim
          Left(I18nFailure.AppArtifactUnreadable(source, detail))
        else Right(stdout)
    catch
      case NonFatal(error) =>
        Left(I18nFailure.AppArtifactUnreadable(source, describe(error)))

  /** Drainer failures yield empty output; process status owns diagnostics. */
  private def drain(stream: InputStream): CompletableFuture[String] =
    val collected = CompletableFuture[String]()
    Thread
      .ofVirtual()
      .start(() =>
        try collected.complete(String(stream.readAllBytes(), StandardCharsets.UTF_8))
        catch case NonFatal(_) => collected.complete("")
        finally
          try stream.close()
          catch case NonFatal(_) => ()
      )
    collected

  private def collect(drained: CompletableFuture[String], drainGrace: Duration): String =
    try drained.get(drainGrace.toMillis, TimeUnit.MILLISECONDS)
    catch case NonFatal(_) => ""

  private def decode(source: String, stdout: String): Either[I18nFailure, CopyCatalog] =
    parser.parse(stdout) match
      case Left(failure) =>
        Left(I18nFailure.UnexpectedShape(source, s"printed output is not JSON: ${failure.message}"))
      case Right(json) =>
        CopyCatalog
          .decode(json)
          .left
          .map(failure => I18nFailure.UnexpectedShape(source, failure.render))

  private def describe(error: Throwable): String =
    Option(error.getMessage).getOrElse(error.getClass.getName)
