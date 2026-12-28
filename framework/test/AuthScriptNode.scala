package marcel.test

import io.circe.{Json, parser}
import marcel.auth.{AuthPageText, PageTextContext}
import marcel.i18n.Messages

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*

private[test] object AuthScriptNode extends munit.Assertions:
  def resource(name: String): String =
    val stream = getClass.getClassLoader.getResourceAsStream(s"marcel-auth/$name")
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
    finally stream.close()

  def script(name: String, signedInPath: String = "/"): String = AuthPageText
    .substitute(
      resource(name),
      Messages.source,
      PageTextContext.JavaScript,
      signedInPath = signedInPath
    )
    .fold(failure => throw AssertionError(failure.render), identity)

  private val landingLoader = """
const vm = require('node:vm');
const landingUrl = 'http://app.test/apps/example/__marcel/auth/landing.js';
const loadLanding = async () => {
  const landing = new vm.SourceTextModule(fs.readFileSync(process.argv[2], 'utf8'), {
    identifier: landingUrl,
    initializeImportMeta: (meta) => { meta.url = landingUrl; }
  });
  await landing.link(() => { throw new Error('landing.js imports nothing'); });
  await landing.evaluate();
  return landing;
};
"""

  // argv[2] is landing.js; the harness reads inputs from argv[3..].
  def run(harness: String, inputs: String*): Json = runAt("/", harness, inputs*)

  def runAt(signedInPath: String, harness: String, inputs: String*): Json =
    val directory = Files.createTempDirectory("auth-script-test")
    try
      val harnessFile = directory.resolve("harness.cjs")
      val landingFile = directory.resolve("landing.js")
      val outputFile = directory.resolve("output")
      Files.writeString(harnessFile, "const fs = require('node:fs');" + landingLoader + harness)
      Files.writeString(landingFile, script("landing.js", signedInPath))
      val inputFiles = inputs.zipWithIndex.map((content, index) =>
        Files.writeString(directory.resolve(s"input-$index"), content).toString
      )
      val command = List(
        "node",
        "--experimental-vm-modules",
        "--no-warnings",
        harnessFile.toString,
        landingFile.toString
      ) ++ inputFiles
      val process = new ProcessBuilder(command*)
        .redirectErrorStream(true)
        .redirectOutput(outputFile.toFile)
        .start()
      val hasExited = process.waitFor(15, TimeUnit.SECONDS)
      if !hasExited then
        val _ = process.destroyForcibly().waitFor()
      val output = Files.readString(outputFile)
      assert(hasExited, s"auth script timed out: $output")
      assertEquals(process.exitValue(), 0, output)
      parser.parse(output).fold(throw _, identity)
    finally
      val entries = Files.list(directory)
      try
        entries
          .iterator()
          .asScala
          .foreach(path =>
            val _ = Files.deleteIfExists(path)
          )
      finally entries.close()
      val _ = Files.deleteIfExists(directory)
