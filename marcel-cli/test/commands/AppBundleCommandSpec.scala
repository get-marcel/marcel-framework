package marcel.cli.commands

import com.aayushatharva.brotli4j.Brotli4jLoader
import com.aayushatharva.brotli4j.decoder.Decoder
import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.report.*
import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.{Files, Path}
import scala.concurrent.duration.*

class AppBundleCommandSpec extends FunSuite:

  override val munitTimeout: Duration = 5.minutes

  private val jsProject =
    Files
      .readString(Path.of("framework/app-project/js/project.scala.template"))
      .linesIterator
      .filterNot(_.startsWith("//> using dep "))
      .mkString("", "\n", "\n")

  private val workspace = FunFixture[WorkspaceLayout](
    setup = _ =>
      val app = WorkspaceLayout(Files.createTempDirectory("app-bundle-spec-"))
      app.write("project.scala", "//> using scala 3.9.0\n")
      app.write("shared/Greeting.scala", "object Greeting:\n  val text = \"Hello\"\n")
      app.write("js/project.scala", jsProject)
      app.write("web/app.js", "the previous build")
      app.write("web/app.js.br", "its copy")
      app.write("web/app.css.br", "a copy without its file")
      app
    ,
    teardown = app => ScalaCliCompiler.cleanupBestEffort(app.root)
  )

  workspace.test("the script starts with the compile hint and the license, and has a copy") { app =>
    app.write(
      "js/App.scala",
      """import scala.scalajs.js.annotation.JSExportTopLevel
        |object App:
        |  @JSExportTopLevel("greeting")
        |  def greeting(): String = Greeting.text
        |""".stripMargin
    )

    val report = AppBundleCommand.run(app)

    assertEquals(report, ContractReport(status = ReportStatus.Clean))
    val script = Files.readString(app.resolve("web/app.js"))
    assert(script.startsWith("//# allFunctionsCalledOnLoad\n/* Includes Marcel."), script.take(200))
    assert(script.contains("Permission is hereby granted"))
    assert(script.contains("Hello"))
    Brotli4jLoader.ensureAvailability()
    val copy = Files.readAllBytes(app.resolve("web/app.js.br"))
    assertEquals(String(Decoder.decompress(copy).getDecompressedData), script)
    assertEquals(app.read("web/app.css.br"), None)
  }

  workspace.test("the script holds nothing that only makes it bigger") { app =>
    app.write(
      "js/App.scala",
      """import scala.scalajs.js
        |import scala.scalajs.js.annotation.JSExportTopLevel
        |object App:
        |  @JSExportTopLevel("readTwice")
        |  def readTwice(read: js.Function1[String, String]): js.Array[String] =
        |    val first = read("first")
        |    val second = read("second")
        |    js.Array(first, second)
        |""".stripMargin
    )
    assertEquals(AppBundleCommand.run(app).status, ReportStatus.Clean)
    val script = Files.readString(app.resolve("web/app.js"))
    assert("class \\w+\\{".r.findFirstIn(script).isDefined, "classes became functions")
    assert(!script.contains("ClassCastException"), "casts are checked")
    assert(!script.contains("$c_"), "names are not shortened")
    assert(
      """\[\w\("first"\),\w\("second"\)\]""".r.findFirstIn(script).isDefined,
      "a value used once has a variable"
    )
  }

  workspace.test("an app that does not compile keeps the script it had") { app =>
    app.write("js/App.scala", "object App:\n  val broken: Int = \"text\"\n")
    val report = AppBundleCommand.run(app)
    assertEquals(report.status, ReportStatus.CompileError)
    assertEquals(report.issues.map(_.code), List(InspectionCode.PageCompileFailed))
    assert(report.compilerOutput.exists(_.contains("js/App.scala")), report.toString)
    assertEquals(app.read("web/app.js"), Some("the previous build"))
    assertEquals(app.read("web/app.js.br"), Some("its copy"))
  }

  workspace.test("a page that exports nothing is the app's error and keeps the script it had") {
    app =>
      app.write("js/App.scala", "object App:\n  val greeting = Greeting.text\n")
      val report = AppBundleCommand.run(app)
      assertEquals(report.status, ReportStatus.CompileError)
      assertEquals(report.issues.map(_.code), List(InspectionCode.PageCompileFailed))
      assertEquals(
        report.compilerOutput,
        Some("The page exports nothing. js/App.scala needs an object with @JSExportTopLevel.")
      )
      assertEquals(app.read("web/app.js"), Some("the previous build"))
  }

  workspace.test("a page without the license header is refused before it compiles") { app =>
    app.write("js/project.scala", "//> using target.platform scala-js\n")
    assertEquals(
      AppBundleCommand.run(app),
      ContractReport.toolError("js/project.scala has no jsHeader")
    )
  }

  workspace.test("a header that is not a comment is refused before the app compiles") { app =>
    app.write("js/project.scala", "//> using jsHeader \"alert(1)\\n\"\n")
    val report = AppBundleCommand.run(app)
    assertEquals(report.status, ReportStatus.ToolError)
    val message = report.issues.map(_.message).mkString
    assert(message.startsWith("js/project.scala has a bad jsHeader: "), message)
  }

  workspace.test("a folder that is not an app is named") { app =>
    Files.delete(app.resolve("js/project.scala"))
    assertEquals(
      AppBundleCommand.run(app),
      ContractReport.toolError(s"${app.root} is not a Marcel app: it has no js/project.scala")
    )
  }
