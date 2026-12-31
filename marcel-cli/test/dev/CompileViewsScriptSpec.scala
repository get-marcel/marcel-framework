package marcel.cli.dev

import marcel.cli.scaffold.FrameworkJars
import munit.FunSuite

import java.nio.file.{Files, Path}

class CompileViewsScriptSpec extends FunSuite:
  private val script = Path.of("infra/compile-views.sh").toAbsolutePath

  private val root = FunFixture[Path](
    _ => Files.createTempDirectory("compile-views-script-spec"),
    FrameworkJars.deleteTree
  )

  root.test("the views compile under the inline limit of the app") { root =>
    val workspace = root.resolve("workspace")
    val (status, message) =
      FrameworkJars.runVersionTool("render", "--release", workspace.toString)
    assertEquals(status, 0, message)
    val project = workspace.resolve("project.scala")
    val _ = Files.writeString(
      project,
      Files.readString(project).replaceAll("-Xmax-inlines:\\d+", "-Xmax-inlines:77")
    )
    val tools = Files.createDirectory(root.resolve("tools"))
    val compiler = Files.writeString(tools.resolve("scala-cli"), "#!/bin/sh\necho /views\n")
    assert(compiler.toFile.setExecutable(true))
    val sources = root.resolve("sources")

    val (exitCode, output) = FrameworkJars.runScript(
      script,
      Map("PATH" -> s"$tools:${sys.env("PATH")}"),
      workspace.toString,
      "server.jar",
      sources.toString,
      root.resolve("classes").toString
    )

    assertEquals((exitCode, output), (0, "/views"))
    val options = Files
      .readString(sources.resolve("project.scala"))
      .linesIterator
      .filter(_.startsWith("//> using options "))
      .toList
    assertEquals(
      options,
      List(
        "//> using options \"-java-output-version:25\" \"-Xmax-inlines:77\" " +
          "\"-Yimports:java.lang,scala,scala.Predef,marcel.views.BrowserImports\" \"-nowarn\""
      )
    )
  }
