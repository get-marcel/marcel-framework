package marcel.test

import dotty.tools.dotc.Main
import dotty.tools.dotc.reporting.ConsoleReporter

import java.io.{BufferedReader, PrintWriter, StringReader, StringWriter}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object ScalaProbeCompiler:

  final case class Result(hasErrors: Boolean, output: String, hasClassFiles: Boolean)

  def compile(source: String): Result =
    val directory = Files.createTempDirectory("scala-probe-")
    try
      val probe = directory.resolve("Probe.scala")
      Files.writeString(probe, source, StandardCharsets.UTF_8): Unit
      val output = StringWriter()
      val reporter = ConsoleReporter(
        BufferedReader(StringReader("")),
        PrintWriter(output),
        PrintWriter(output)
      )
      val arguments = environment("MARCEL_STRICT_SCALAC_OPTIONS").linesIterator.toList ++ List(
        "-color:never",
        "-classpath",
        environment("MARCEL_TEST_CLASSPATH"),
        "-d",
        directory.toString,
        probe.toString
      )
      Main.process(arguments.toArray, reporter): Unit
      Result(
        reporter.hasErrors,
        output.toString,
        directory.toFile.list.exists(_.endsWith(".class"))
      )
    finally deleteTree(directory)

  private def environment(name: String): String =
    sys.env.getOrElse(name, throw IllegalStateException(s"$name unset: run via sbt"))

  private def deleteTree(path: Path): Unit =
    if Files.isDirectory(path) then
      val children = Files.list(path)
      try children.forEach(child => deleteTree(child))
      finally children.close()
    Files.deleteIfExists(path): Unit
