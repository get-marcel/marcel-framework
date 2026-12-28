package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.{Files, Path}
import javax.tools.ToolProvider

class DevViewsBuildSpec extends FunSuite:

  private final class Fixture:
    private val root = Files.createTempDirectory("dev-views-build-spec")
    private val questions = root.resolve("questions")
    private val compileScript = root.resolve("compile-views.sh")
    private val build =
      DevViewsBuild(WorkspaceLayout(root), root.resolve("scratch"), compileScript)

    /** Server classes whose answer to "does the app describe pages?" is what `answer` does. */
    def server(sources: String, answer: String): BuiltPart[List[Path]] =
      val classes = Files.createTempDirectory(root, "server-")
      val source = classes.resolve("DescribedPagesPrinter.java")
      val _ = Files.writeString(
        source,
        s"""package marcel.server;
           |import java.nio.file.*;
           |public class DescribedPagesPrinter {
           |  public static void main(String[] args) throws Exception {
           |    Files.writeString(Path.of("$questions"), "asked;",
           |        StandardOpenOption.CREATE, StandardOpenOption.APPEND);
           |    $answer
           |  }
           |}""".stripMargin
      )
      val exitCode = ToolProvider.getSystemJavaCompiler
        .run(null, null, null, "-d", classes.toString, source.toString)
      assertEquals(exitCode, 0)
      BuiltPart(Fingerprint.of(List(SourceFile(sources, 0L, 0L))), List(classes))

    def compilingWith(script: String): Unit =
      val _ = Files.writeString(compileScript, script)

    def jarOf(server: BuiltPart[List[Path]]): Either[String, Option[Path]] =
      val none = Fingerprint.of(Nil)
      build.jarOf(
        BuiltApp(
          server,
          BuiltPart(none, Path.of("app.js")),
          BuiltPart(none, Path.of("app.css"))
        )
      )

    def asked: String = Files.readString(questions)

  test("an app that describes no page is asked once for each version of its server") {
    val app = Fixture()
    val describesNone = """System.out.println("false");"""
    val first = app.server("first", describesNone)
    assertEquals(app.jarOf(first), Right(None))
    assertEquals(app.jarOf(first), Right(None))
    assertEquals(app.asked, "asked;")
    assertEquals(app.jarOf(app.server("second", describesNone)), Right(None))
    assertEquals(app.asked, "asked;asked;")
  }

  test("a server that fails to answer is reported, and asked again") {
    val app = Fixture()
    val failing = app.server("same", """throw new RuntimeException("no route for /about");""")
    val report = app.jarOf(failing).left.getOrElse("")
    assert(report.contains("no route for /about"), report)
    val repaired = app.server("same", """System.out.println("false");""")
    assertEquals(app.jarOf(repaired), Right(None))
  }

  test("an answer that is neither true nor false is reported") {
    val app = Fixture()
    val report = app.jarOf(app.server("a", """System.out.println("maybe");""")).left.getOrElse("")
    assert(report.contains("maybe"), report)
  }

  test("views that do not compile are reported with the compiler's findings") {
    val app = Fixture()
    app.compilingWith("""echo "[error] js/Home.scala:3: not found" >&2; exit 3""")
    val describing = app.server("a", """System.out.println("true");""")
    assertEquals(app.jarOf(describing), Left("[error] js/Home.scala:3: not found"))
  }
