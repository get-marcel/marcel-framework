package marcel.cli.dev

import marcel.cli.workspace.WorkspaceLayout
import munit.FunSuite

import java.nio.file.{Files, Path}
import java.util.zip.ZipFile
import javax.tools.ToolProvider
import scala.jdk.CollectionConverters.*
import scala.util.Using

class DevViewsBuildSpec extends FunSuite:

  private final class Fixture(removedVariables: Set[String] = Set.empty):
    private val root = Files.createTempDirectory("dev-views-build-spec")
    private val questions = root.resolve("questions")
    private val compileScript = root.resolve("compile-views.sh")
    private val build =
      DevViewsBuild(
        WorkspaceLayout(root),
        root.resolve("scratch"),
        compileScript,
        removedVariables
      )

    // `answer`: the Java statements that say whether the app describes pages.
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

    def jarOf(server: BuiltPart[List[Path]]): Either[ViewsFailure, Option[Path]] =
      val none = Fingerprint.of(Nil)
      build.jarOf(
        BuiltApp(
          server,
          BuiltPart(none, Path.of("app.js")),
          BuiltPart(none, Path.of("app.css"))
        )
      )

    def used: List[Path] =
      Files.readAllLines(root.resolve("used")).asScala.toList.map(Path.of(_))

    def asked: String = Files.readString(questions)

  private val describesPages = """System.out.println("true");"""

  private def unavailable(built: Either[ViewsFailure, Option[Path]]): String = built match
    case Left(ViewsFailure.BuildUnavailable(reason)) => reason
    case other => fail(s"expected an unavailable build, got $other")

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
    val report = unavailable(app.jarOf(failing))
    assert(report.contains("no route for /about"), report)
    val repaired = app.server("same", """System.out.println("false");""")
    assertEquals(app.jarOf(repaired), Right(None))
  }

  test("an answer that is neither true nor false is reported") {
    val app = Fixture()
    val report = unavailable(app.jarOf(app.server("a", """System.out.println("maybe");""")))
    assert(report.contains("maybe"), report)
  }

  test("views that do not compile are reported with the compiler's findings") {
    val app = Fixture()
    app.compilingWith("""echo "[error] js/Home.scala:3: not found" >&2; exit 3""")
    assertEquals(
      app.jarOf(app.server("a", describesPages)),
      Left(ViewsFailure.Rejected("[error] js/Home.scala:3: not found"))
    )
  }

  test("a build that fails for another reason does not blame the views") {
    val app = Fixture()
    val server = app.server("a", describesPages)
    app.compilingWith("""echo "[error] project.scala:5:15: not found: library" >&2; exit 3""")
    assertEquals(unavailable(app.jarOf(server)), "[error] project.scala:5:15: not found: library")
    app.compilingWith("""echo "scala-cli: command not found" >&2; exit 127""")
    assertEquals(unavailable(app.jarOf(server)), "scala-cli: command not found")
  }

  test("each build compiles into a directory of its own") {
    val app = Fixture()
    val server = app.server("a", describesPages)
    app.compilingWith(
      """mkdir -p "$4"; echo "$4" >> "$1/used"; echo view > "$4/$(wc -l < "$1/used").class"
        |echo /absent.jar""".stripMargin
    )
    def entries(): List[String] =
      val jar = app.jarOf(server).toOption.flatten.getOrElse(fail("no views were built"))
      Using.resource(ZipFile(jar.toFile))(_.entries.asScala.map(_.getName).toList)
    assertEquals(entries(), List("marcel-views/1.class"))
    assertEquals(entries(), List("marcel-views/2.class"))
    val used = app.used
    assertEquals(used.distinct.size, 2)
    assertEquals(used.filter(Files.exists(_)), Nil)
  }

  test("the app's classes do not see the removed variables") {
    val app = Fixture(removedVariables = Set("PATH"))
    val server = app.server("a", """System.out.println(System.getenv("PATH") != null);""")
    assertEquals(app.jarOf(server), Right(None))
  }
